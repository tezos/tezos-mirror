// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! [`RuntimeKeyspaces`]: the storage handle threaded through kernel execution.
//!
//! It borrows the host and holds the keyspaces the execution reads and
//! writes, and lends them out one at a time. [`RuntimeKeyspaces::init`]
//! builds it over the live host.
//!
//! The keyspaces are `/evm/eth_accounts` and `/tez/tez_accounts`, the account
//! state of the two runtimes, and `/evm/world_state` and `/tez/world_state`,
//! their chain-level state. `/common_world_state` holds the chain-level state
//! that the runtimes share, such as the gas backlog, the current block
//! header, the sequencer state, the sequencer pool address and the ticketer.
//!
//! `trace` and `__http_trace` are reserved children of `/common_world_state`:
//! they hold the node-local output of `debug_trace*` and `http_trace*`, and
//! only exist on the throwaway states of a replay or a simulation.
//!
//! [`RuntimeKeyspaces::start_safe`] gives a safe copy of a handle: a handle
//! of its own, over copies of the keyspaces under `/tmp` and the prefix of
//! the handle, whose raw accesses go under that same prefix (see
//! [`RawHost`]). It is closed by [`RuntimeKeyspaces::into_keyspaces`] and
//! [`RuntimeKeyspaces::promote_from`] on the handle it copies, which keep
//! its writes, or by [`RuntimeKeyspaces::revert_safe`], which drops them.
//! Safe copies nest: a copy of a copy is under `/tmp/tmp`.
//!
//! Each big map has a keyspace of its own, `/tez/big_maps/{id}`, loaded on
//! first access through [`RuntimeKeyspaces::big_map`] or
//! [`RuntimeKeyspaces::big_map_mut`]. A safe copy sees the maps of the
//! handle it copies; its writes to them are kept or dropped with the rest
//! of the copy.
//!
//! `/tmp` is reserved under every handle: a raw access to a path under `/tmp`
//! lands under the prefix of the next safe copy, which deletes it when it
//! starts or closes. `/__savepoint` is reserved too: it holds the backups of
//! the savepoints of the handle.
//!
//! [`BlueprintKeyspaces`] is the handle of the stages before block production:
//! it holds `/base`, `/tez/world_state`, `/evm/world_state`,
//! `/common_world_state` and `/kernel`, loaded on the live host, and
//! [`BlueprintKeyspaces::into_base`] keeps only `/base` once the execution
//! loads a [`RuntimeKeyspaces`].

use std::collections::btree_map::Entry;
use std::collections::BTreeMap;
use std::fmt;

use tezos_smart_rollup_host::path::{concat, OwnedPath, RefPath};
use tezos_smart_rollup_host::runtime::RuntimeError;
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_keyspace::{
    Key, KeySpace, KeySpaceError, KeySpaceLoader, KeySpaceLoaderError, Name,
};

use crate::raw_host::{prefixed_name, RawHost};
use crate::runtime::MockKernelHost;
use crate::snapshot::{Snapshot, SnapshotError};

/// The prefix a safe copy adds to the prefix of the handle it copies.
pub(crate) const TMP: &str = "/tmp";

/// [`TMP`] as a path.
pub const TMP_PATH: RefPath = RefPath::assert_from(TMP.as_bytes());

/// Name of the `/base` keyspace, holding kernel configuration and
/// node-interaction values that do not belong to any world state.
pub const BASE_KEYSPACE_NAME: Name = Name::from_static("/base");

/// Name of the `/kernel` keyspace, which holds the kernel that the rollup
/// boots. The reboot flag that the host writes at `/kernel/env/reboot` lies
/// under it too.
const KERNEL_KEYSPACE_NAME: Name = Name::from_static("/kernel");

/// Durable root of the `/evm/eth_accounts` keyspace.
const ETH_ACCOUNTS_ROOT: &str = "/evm/eth_accounts";

/// Name of the `/evm/eth_accounts` keyspace, holding the EVM runtime's
/// account state.
pub const ETH_ACCOUNTS_KEYSPACE_NAME: Name = Name::from_static(ETH_ACCOUNTS_ROOT);

/// Durable root of the `/tez/tez_accounts` keyspace.
const TEZ_ACCOUNTS_ROOT: &str = "/tez/tez_accounts";

/// Name of the `/tez/tez_accounts` keyspace, which holds the account state of
/// the Michelson runtime.
pub const TEZ_ACCOUNTS_KEYSPACE_NAME: Name = Name::from_static(TEZ_ACCOUNTS_ROOT);

/// The durable path of [`TEZ_ACCOUNTS_KEYSPACE_NAME`].
pub const TEZ_ACCOUNTS_ROOT_PATH: RefPath =
    RefPath::assert_from(TEZ_ACCOUNTS_ROOT.as_bytes());

/// Durable root of the `/evm/world_state` keyspace.
const EVM_WORLD_STATE_ROOT: &str = "/evm/world_state";

/// Name of the `/evm/world_state` keyspace, which holds the chain-level state
/// of the EVM runtime.
pub const EVM_WORLD_STATE_KEYSPACE_NAME: Name = Name::from_static(EVM_WORLD_STATE_ROOT);

/// Durable root of the `/tez/world_state` keyspace.
const TEZ_WORLD_STATE_ROOT: &str = "/tez/world_state";

/// Name of the `/tez/world_state` keyspace, which holds the chain-level state
/// of the Michelson runtime.
pub const TEZ_WORLD_STATE_KEYSPACE_NAME: Name = Name::from_static(TEZ_WORLD_STATE_ROOT);

/// Durable root of the `/common_world_state` keyspace.
const COMMON_WORLD_STATE_ROOT: &str = "/common_world_state";

/// Name of the `/common_world_state` keyspace, which holds the chain-level
/// state that the runtimes share.
pub const COMMON_WORLD_STATE_KEYSPACE_NAME: Name =
    Name::from_static(COMMON_WORLD_STATE_ROOT);

/// Durable root of the big-map keyspaces, one per map: `/tez/big_maps/{id}`.
const BIG_MAPS_ROOT: &str = "/tez/big_maps";

/// The durable path of `/tez/big_maps`, under which each big map has its keyspace.
pub const BIG_MAPS_ROOT_PATH: RefPath = RefPath::assert_from(BIG_MAPS_ROOT.as_bytes());

/// The id of a big map, which names its keyspace `/tez/big_maps/{id}`, in
/// decimal: negative for a temporary map.
///
/// Why an `i64`, when a Michelson big-map id is an unbounded integer:
///
/// - Every id the kernel allocates fits. Permanent ids count up from 0 and
///   temporary ids count down from -1, by one per new map. They will never
///   reach the bounds of an `i64`.
/// - An id outside the `i64` range, e.g. written by a user as an `int`
///   literal, cannot be the id of an existing map. Rejecting it is correct:
///   the caller reports the map as not found.
/// - The decimal form of an `i64` is only digits, after an optional `-`, so
///   the keyspace name always stays under `/tez/big_maps`.
/// - An `i64` is `Copy`, and needs no heap allocation.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct BigMapKeyspaceId(pub i64);

impl fmt::Display for BigMapKeyspaceId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// The name of the keyspace of big map `id`, `/tez/big_maps/{id}`. A handle
/// loads it through its [`RawHost`], which puts the prefix of the handle in
/// front.
///
/// Errors with [`KeySpaceLoaderError::InvalidName`] if it exceeds the name
/// size limit.
fn big_map_name(id: &BigMapKeyspaceId) -> Result<Name, KeySpaceLoaderError> {
    Ok(Name::try_from(format!("{BIG_MAPS_ROOT}/{id}"))?)
}

/// Loads the keyspace of big map `id` through `host`.
///
/// Errors with [`BigMapError::Loader`]: a name the loader cannot accept, or
/// a map already held elsewhere.
fn load_big_map<Host: KeySpaceLoader>(
    host: &mut RawHost<&mut Host>,
    id: &BigMapKeyspaceId,
) -> Result<Host::KeySpace, BigMapError> {
    Ok(host.load_or_create(big_map_name(id)?)?)
}

/// The key, in the `/tez/world_state` of a safe copy, of the record of the
/// big maps stored under its prefix: their ids one after the other, each on
/// 8 bytes, little-endian.
///
/// A copy appends a map on first access, as the map then stays stored under
/// its prefix until the copy is closed. [`RuntimeKeyspaces::start_safe`]
/// deletes the record the copy inherits with `/tez/world_state`,
/// [`RuntimeKeyspaces::promote_from`] rewrites it with the maps the handle
/// holds, and [`RuntimeKeyspaces::resume_safe`] reloads the maps it names. A
/// handle with no prefix has no record. The Michelson savepoints back up
/// only `/tez/tez_accounts`, not the record.
const BIG_MAPS_STORED: Key = Key::from_static(b"/big_maps_stored");

/// The size of an id in the record of the big maps stored.
const RECORD_ID_SIZE: usize = std::mem::size_of::<i64>();

/// The ids in the record of the big maps stored, in `tez_world_state`: none
/// if there is no record.
///
/// Errors with [`SafeCopyError::MalformedRecord`] if the last id is cut
/// short.
fn read_record(
    tez_world_state: &impl KeySpace,
) -> Result<Vec<BigMapKeyspaceId>, SafeCopyError> {
    let bytes = tez_world_state.get(&BIG_MAPS_STORED).unwrap_or_default();
    let (ids, []) = bytes.as_chunks::<RECORD_ID_SIZE>() else {
        return Err(SafeCopyError::MalformedRecord);
    };
    Ok(ids
        .iter()
        .map(|id| BigMapKeyspaceId(i64::from_le_bytes(*id)))
        .collect())
}

/// Appends `id` to the record of the big maps stored, in `tez_world_state`.
///
/// Errors with [`BigMapError::Record`] if it cannot be written.
fn append_to_record(
    tez_world_state: &mut impl KeySpace,
    id: &BigMapKeyspaceId,
) -> Result<(), BigMapError> {
    let end = tez_world_state.value_length(&BIG_MAPS_STORED).unwrap_or(0);
    tez_world_state.write(&BIG_MAPS_STORED, end, id.0.to_le_bytes())?;
    Ok(())
}

/// Replaces the record of the big maps stored, in `tez_world_state`, with
/// `ids`, deleting it if there is none.
///
/// Errors with [`BigMapError::Record`] if it cannot be written.
fn write_record<'a>(
    tez_world_state: &mut impl KeySpace,
    ids: impl IntoIterator<Item = &'a BigMapKeyspaceId>,
) -> Result<(), BigMapError> {
    let bytes: Vec<u8> = ids.into_iter().flat_map(|id| id.0.to_le_bytes()).collect();
    if bytes.is_empty() {
        tez_world_state.delete(&BIG_MAPS_STORED);
        return Ok(());
    }
    tez_world_state.set(&BIG_MAPS_STORED, bytes)?;
    Ok(())
}

/// Big maps by id.
type LoadedMaps<KS> = BTreeMap<BigMapKeyspaceId, KS>;

/// The big maps a handle loaded, and, for a safe copy, those of the handle
/// it copies.
///
/// A handle loads a map on first access and keeps it until it is closed. A
/// safe copy fills a map it loads with what the handle it copies holds for
/// it, see [`Self::fill`], and records it in its `/tez/world_state`, at
/// [`BIG_MAPS_STORED`]: the map is then stored under its prefix. A handle
/// with no prefix loads the unprefixed map itself.
struct BigMaps<'a, Host: KeySpaceLoader> {
    /// The maps the handle loaded.
    loaded: LoadedMaps<Host::KeySpace>,
    /// The big maps of the handle this one copies, if it is a safe copy.
    parent: Option<&'a BigMaps<'a, Host>>,
}

impl<'a, Host: KeySpaceLoader> BigMaps<'a, Host> {
    /// The big maps of a handle with no parent, which loaded none.
    fn new() -> Self {
        Self {
            loaded: BTreeMap::new(),
            parent: None,
        }
    }

    /// The big maps of a safe copy of the handle with `parent`, which loaded
    /// none.
    fn with_parent(parent: &'a BigMaps<'a, Host>) -> Self {
        Self {
            loaded: BTreeMap::new(),
            parent: Some(parent),
        }
    }

    /// Copies into `big_map` what the handle holds for big map `id`: its map
    /// if it loaded it, or else what its parent holds, or else, with no
    /// parent, the unprefixed map, loaded through `host` and dropped once
    /// copied.
    ///
    /// Errors with the loader's error, copying nothing.
    fn fill(
        &self,
        host: &mut Host,
        id: &BigMapKeyspaceId,
        big_map: &mut Host::KeySpace,
    ) -> Result<(), KeySpaceLoaderError> {
        match (self.loaded.get(id), self.parent) {
            (Some(held), _) => big_map.copy_from(held),
            (None, Some(parent)) => parent.fill(host, id, big_map)?,
            (None, None) => big_map.copy_from(&host.load_or_create(big_map_name(id)?)?),
        }
        Ok(())
    }

    /// Big map `id`, loaded through `host`, the host of the handle, on first
    /// access.
    ///
    /// In a safe copy, it is filled with what the parent holds for it, see
    /// [`Self::fill`], and appended to the record of the copy, in
    /// `tez_world_state`.
    ///
    /// Errors with [`BigMapError::Loader`], or with [`BigMapError::Record`]
    /// if the record cannot be written: nothing is loaded then.
    fn get_or_load(
        &mut self,
        host: &mut RawHost<&mut Host>,
        tez_world_state: &mut Host::KeySpace,
        id: &BigMapKeyspaceId,
    ) -> Result<&mut Host::KeySpace, BigMapError> {
        match self.loaded.entry(*id) {
            Entry::Occupied(entry) => Ok(entry.into_mut()),
            Entry::Vacant(entry) => {
                let mut big_map = load_big_map(host, id)?;
                if let Some(parent) = self.parent {
                    parent.fill(&mut *host.host, id, &mut big_map)?;
                    append_to_record(tez_world_state, id)?;
                }
                Ok(entry.insert(big_map))
            }
        }
    }

    /// Moves each map in `copy`, the maps a safe copy of the handle loaded,
    /// into the handle's map with the same id. The maps the handle does not
    /// hold yet are loaded through `host` first, all of them before any map
    /// is moved. The handle keeps the maps loaded.
    ///
    /// Then rewrites the record in `copy_world_state`, which is about to be
    /// moved over the handle's `/tez/world_state`, to name every map the
    /// handle holds, or deletes it if the handle has no prefix.
    ///
    /// Errors with [`SafeCopyError::BigMap`] if a map cannot be loaded
    /// (nothing is moved, the handle loads no map) or if the record cannot be
    /// written (all maps are moved).
    fn promote(
        &mut self,
        mut copy: LoadedMaps<Host::KeySpace>,
        host: &mut RawHost<&mut Host>,
        copy_world_state: &mut Host::KeySpace,
    ) -> Result<(), SafeCopyError> {
        // The copy's map overwrites the handle's, so a map the handle does
        // not hold is loaded and not filled. A failed load leaves the handle
        // and the copy as they were.
        let mut missing = LoadedMaps::new();
        for id in copy.keys() {
            if !self.loaded.contains_key(id) {
                missing.insert(*id, load_big_map(host, id)?);
            }
        }
        self.loaded.append(&mut missing);
        for (id, big_map) in self.loaded.iter_mut() {
            if let Some(mut copied) = copy.remove(id) {
                big_map.move_from(&mut copied);
            }
        }
        match host.prefix {
            Some(_) => write_record(copy_world_state, self.loaded.keys())?,
            None => {
                copy_world_state.delete(&BIG_MAPS_STORED);
            }
        }
        Ok(())
    }

    /// Resumes the big maps of a safe copy: loads each map the record in
    /// `tez_world_state`, the copy's, names, through `host`, the host of the
    /// copy, as stored under its prefix, not filled from the parent again.
    ///
    /// Errors with [`SafeCopyError::MalformedRecord`] if the record is
    /// malformed, or with [`SafeCopyError::BigMap`] if a map cannot be
    /// loaded.
    fn resume(
        &mut self,
        host: &mut RawHost<&mut Host>,
        tez_world_state: &Host::KeySpace,
    ) -> Result<(), SafeCopyError> {
        for id in read_record(tez_world_state)? {
            let big_map = load_big_map(host, &id)?;
            self.loaded.insert(id, big_map);
        }
        Ok(())
    }

    /// Clears the maps the handle loaded.
    fn clear(mut self) {
        self.loaded.values_mut().for_each(|map| map.clear());
    }

    /// The maps the handle loaded.
    fn into_loaded(self) -> LoadedMaps<Host::KeySpace> {
        self.loaded
    }
}

/// Storage handle threaded through kernel execution.
///
/// The host is borrowed for `'host`: its owner keeps it, and gets it back
/// once the handle is gone. A handle built by [`Self::init`] has no prefix;
/// a safe copy has `/tmp` and the prefix of the handle it copies.
pub struct RuntimeKeyspaces<'host, Host: KeySpaceLoader> {
    host: RawHost<&'host mut Host>,
    keyspaces: Keyspaces<Host::KeySpace>,
    big_maps: BigMaps<'host, Host>,
    /// The snapshot of `/tez/tez_accounts`, on which the Michelson journal
    /// opens, releases and rolls back the savepoints of its checkpoints.
    tez_accounts_snapshot: Snapshot<Host::KeySpace>,
}

impl<'host, Host: KeySpaceLoader> RuntimeKeyspaces<'host, Host> {
    /// The `/evm/eth_accounts` keyspace.
    pub fn eth_accounts(&self) -> &Host::KeySpace {
        &self.keyspaces.eth_accounts
    }

    /// The `/evm/eth_accounts` keyspace, for the writers.
    pub fn eth_accounts_mut(&mut self) -> &mut Host::KeySpace {
        &mut self.keyspaces.eth_accounts
    }

    /// Returns the `/tez/tez_accounts` keyspace.
    pub fn tez_accounts(&self) -> &Host::KeySpace {
        &self.keyspaces.tez_accounts
    }

    /// Returns the `/tez/tez_accounts` keyspace for writing.
    pub fn tez_accounts_mut(&mut self) -> &mut Host::KeySpace {
        &mut self.keyspaces.tez_accounts
    }

    /// The keyspace of big map `id`, `/tez/big_maps/{id}`, loaded on first
    /// access. In a safe copy, it starts with what the handle it copies sees
    /// for that map.
    ///
    /// Errors with [`BigMapError::Loader`]: a name the loader cannot accept,
    /// or a map already held elsewhere. Errors with [`BigMapError::Record`]
    /// if the record of a safe copy cannot be written. Nothing is loaded
    /// then.
    pub fn big_map(
        &mut self,
        id: &BigMapKeyspaceId,
    ) -> Result<&Host::KeySpace, BigMapError> {
        self.big_map_mut(id).map(|keyspace| &*keyspace)
    }

    /// The keyspace of big map `id`, for the writers. See [`Self::big_map`].
    pub fn big_map_mut(
        &mut self,
        id: &BigMapKeyspaceId,
    ) -> Result<&mut Host::KeySpace, BigMapError> {
        self.big_maps
            .get_or_load(&mut self.host, &mut self.keyspaces.tez_world_state, id)
    }

    /// Releases every savepoint of `/tez/tez_accounts`: deletes the backups
    /// its snapshot still holds, keeping the live writes. The next savepoint
    /// starts the stack again at index 0.
    ///
    /// Reserved for the Michelson journal, as [`Self::tez_accounts_savepoint`].
    pub fn tez_accounts_release_all(&mut self) {
        self.tez_accounts_snapshot.commit()
    }

    /// The snapshot of `/tez/tez_accounts`.
    pub fn tez_accounts_snapshot(&self) -> &Snapshot<Host::KeySpace> {
        &self.tez_accounts_snapshot
    }

    /// Opens a savepoint of `/tez/tez_accounts` on its snapshot, loading its
    /// backup under the prefix of the handle: the backup of a safe copy is
    /// deleted with the copy.
    ///
    /// Fails with [`SnapshotError::Loader`], and opens no savepoint, when the
    /// host cannot load the backup keyspace, e.g. when its name exceeds the
    /// keyspace name size limit.
    ///
    /// Reserved for the Michelson journal, like the other functions that open,
    /// release or roll back the savepoints of this snapshot: the journal
    /// counts the savepoints open across the snapshots it drives, and derives
    /// its checkpoint indices and frame watermarks from that count. A
    /// savepoint opened, released or rolled back here by anything else
    /// leaves the count wrong.
    // TODO: L2-2253
    // Keep the count with the snapshot, so that nothing has to be in sync.
    pub fn tez_accounts_savepoint(&mut self) -> Result<(), SnapshotError> {
        self.tez_accounts_snapshot
            .savepoint(&mut self.host, &self.keyspaces.tez_accounts)
    }

    /// Releases the savepoints of `/tez/tez_accounts` above the `height`
    /// oldest of its snapshot, keeping the live writes.
    ///
    /// Fails with [`SnapshotError::ReleaseAboveHeight`], and releases
    /// nothing, when fewer than `height` savepoints are open.
    ///
    /// Reserved for the Michelson journal, as [`Self::tez_accounts_savepoint`].
    pub fn tez_accounts_release_to(
        &mut self,
        height: usize,
    ) -> Result<(), SnapshotError> {
        self.tez_accounts_snapshot.release_to(height)
    }

    /// Restores `/tez/tez_accounts` from the top savepoint of its snapshot,
    /// and releases it.
    ///
    /// Fails with [`SnapshotError::NoSavepoint`], and leaves
    /// `/tez/tez_accounts` unchanged, when no savepoint is open.
    ///
    /// Reserved for the Michelson journal, as [`Self::tez_accounts_savepoint`].
    pub fn tez_accounts_rollback(&mut self) -> Result<(), SnapshotError> {
        self.tez_accounts_snapshot
            .rollback(&mut self.keyspaces.tez_accounts)
    }

    /// Restores `/tez/tez_accounts` from the top savepoint of its snapshot,
    /// keeping it for a later restore.
    ///
    /// Fails with [`SnapshotError::NoSavepoint`], and leaves
    /// `/tez/tez_accounts` unchanged, when no savepoint is open.
    ///
    /// Reserved for the Michelson journal, as [`Self::tez_accounts_savepoint`].
    pub fn tez_accounts_restore_top(&mut self) -> Result<(), SnapshotError> {
        self.tez_accounts_snapshot
            .restore_top(&mut self.keyspaces.tez_accounts)
    }

    /// Returns the `/evm/world_state` keyspace.
    pub fn evm_world_state(&self) -> &Host::KeySpace {
        &self.keyspaces.evm_world_state
    }

    /// Returns the `/evm/world_state` keyspace for writing.
    pub fn evm_world_state_mut(&mut self) -> &mut Host::KeySpace {
        &mut self.keyspaces.evm_world_state
    }

    /// Returns the `/tez/world_state` keyspace.
    pub fn tez_world_state(&self) -> &Host::KeySpace {
        &self.keyspaces.tez_world_state
    }

    /// Returns the `/tez/world_state` keyspace for writing.
    pub fn tez_world_state_mut(&mut self) -> &mut Host::KeySpace {
        &mut self.keyspaces.tez_world_state
    }

    /// Returns the `/common_world_state` keyspace.
    pub fn common_world_state(&self) -> &Host::KeySpace {
        &self.keyspaces.common_world_state
    }

    /// Returns the `/common_world_state` keyspace for writing.
    pub fn common_world_state_mut(&mut self) -> &mut Host::KeySpace {
        &mut self.keyspaces.common_world_state
    }

    /// The host, for the durable accesses that have no keyspace yet.
    pub fn host(&self) -> &RawHost<&'host mut Host> {
        &self.host
    }

    /// The host, for the durable accesses that have no keyspace yet.
    pub fn host_mut(&mut self) -> &mut RawHost<&'host mut Host> {
        &mut self.host
    }

    /// Drops the handle and gives the host back.
    pub fn into_host(self) -> &'host mut Host {
        self.host.host
    }

    /// Loads the keyspaces from `host`.
    ///
    /// Errors with the loader's error: a keyspace already held elsewhere, or
    /// a name the loader cannot accept.
    pub fn init(host: &'host mut Host) -> Result<Self, KeySpaceLoaderError> {
        let keyspaces = Keyspaces::load(|name| host.load_or_create(name))?;
        Ok(Self {
            host: RawHost { host, prefix: None },
            keyspaces,
            big_maps: BigMaps::new(),
            tez_accounts_snapshot: Snapshot::new(),
        })
    }

    /// The prefix of a safe copy of `self`: `/tmp` and `self`'s prefix.
    ///
    /// Errors with [`RuntimeError::PathNotFound`] if it exceeds the path size
    /// limit.
    fn copy_prefix(&self) -> Result<OwnedPath, RuntimeError> {
        copy_prefix_of(self.host.prefix.as_ref())
    }

    /// Loads the keyspaces of a safe copy of `self`, named after
    /// [`Self::copy_prefix`], with that prefix.
    fn load_copy(
        &mut self,
    ) -> Result<(Keyspaces<Host::KeySpace>, OwnedPath), SafeCopyError> {
        let prefix = self.copy_prefix()?;
        let host = &mut *self.host.host;
        let keyspaces =
            Keyspaces::load(|name| host.load_or_create(prefixed_name(&prefix, &name)?))?;
        Ok((keyspaces, prefix))
    }

    /// The safe copy of `self` over `keyspaces`, under `prefix`. It has
    /// loaded no big map, and fills them with what `self` holds.
    fn copy_over(
        &mut self,
        keyspaces: Keyspaces<Host::KeySpace>,
        prefix: OwnedPath,
    ) -> RuntimeKeyspaces<'_, Host> {
        RuntimeKeyspaces {
            host: RawHost {
                host: &mut *self.host.host,
                prefix: Some(prefix),
            },
            keyspaces,
            big_maps: BigMaps::with_parent(&self.big_maps),
            tez_accounts_snapshot: Snapshot::new(),
        }
    }

    /// Errors with [`SafeCopyError::SavepointsOpen`] if a savepoint of
    /// `/tez/tez_accounts` is open.
    fn check_no_savepoint(&self) -> Result<(), SafeCopyError> {
        match self.tez_accounts_snapshot.len() {
            0 => Ok(()),
            open => Err(SafeCopyError::SavepointsOpen(open)),
        }
    }

    /// The keyspaces of a safe copy and the big maps it loaded, ending its
    /// borrow of the handle it copies, for [`Self::promote_from`].
    ///
    /// Errors with [`SafeCopyError::SavepointsOpen`] if a savepoint of
    /// `/tez/tez_accounts` is open: the copy is dropped with its savepoints.
    pub fn into_keyspaces(self) -> Result<CopyKeyspaces<Host::KeySpace>, SafeCopyError> {
        self.check_no_savepoint()?;
        Ok(CopyKeyspaces {
            keyspaces: self.keyspaces,
            big_maps: self.big_maps.into_loaded(),
        })
    }
}

impl<Host: KeySpaceLoader + StorageV1> RuntimeKeyspaces<'_, Host> {
    /// A safe copy of `self`, with no side effect on what it holds: loads the
    /// keyspaces under `/tmp` and `self`'s prefix, deletes what an earlier
    /// copy left there, then copies `self`'s keyspaces into them. The copy's
    /// snapshot of `/tez/tez_accounts` holds no savepoint, and `self`'s
    /// cannot be reached until the copy is gone.
    ///
    /// No big map is copied up front, and `self` keeps the maps it loaded:
    /// the copy loads a map on first access, starting with what `self` sees
    /// for it.
    ///
    /// The copy must be closed by [`Self::into_keyspaces`] and
    /// [`Self::promote_from`], once its savepoints are released through the
    /// journal, or by [`Self::revert_safe`].
    ///
    /// Errors with [`SafeCopyError::Loader`], writing nothing, or with
    /// [`SafeCopyError::Storage`] if the deletion fails.
    pub fn start_safe(&mut self) -> Result<RuntimeKeyspaces<'_, Host>, SafeCopyError> {
        let (mut keyspaces, prefix) = self.load_copy()?;
        delete_if_present(self.host.host, &prefix)?;
        keyspaces.zip_mut(&mut self.keyspaces, |copy, keyspace| {
            copy.copy_from(keyspace)
        });
        keyspaces.tez_world_state.delete(&BIG_MAPS_STORED);
        Ok(self.copy_over(keyspaces, prefix))
    }

    /// The safe copy of `self` that a dropped handle left, e.g. on a kernel
    /// reboot, without deleting or copying anything: its keyspaces are kept
    /// as stored, and the big maps its record names are loaded as stored
    /// under its prefix. The copy fills the other maps as for
    /// [`Self::start_safe`]. Closed as the copy of [`Self::start_safe`] is.
    ///
    /// Errors with [`SafeCopyError::NoCopy`] if nothing is under the prefix
    /// of a safe copy of `self`, e.g. no copy was started or it was closed:
    /// promoting empty keyspaces would clear `self`'s. A copy that holds no
    /// key cannot be told apart from no copy: the caller must have written
    /// to the copy it resumes, e.g. the block in progress. Errors with
    /// [`SafeCopyError::MalformedRecord`] if the record is malformed, with
    /// [`SafeCopyError::BigMap`] if a map it names cannot be loaded, or with
    /// [`SafeCopyError::Loader`] or [`SafeCopyError::Storage`].
    pub fn resume_safe(&mut self) -> Result<RuntimeKeyspaces<'_, Host>, SafeCopyError> {
        let prefix = self.copy_prefix()?;
        if self.host.host.store_has(&prefix)?.is_none() {
            return Err(SafeCopyError::NoCopy);
        }
        let (keyspaces, prefix) = self.load_copy()?;
        let mut copy = self.copy_over(keyspaces, prefix);
        copy.big_maps
            .resume(&mut copy.host, &copy.keyspaces.tez_world_state)?;
        Ok(copy)
    }

    /// Promotes a safe copy of `self`: moves the copy's keyspaces over
    /// `self`'s, moves each big map of the copy into `self`'s map with the
    /// same id, then deletes what the copy wrote under its prefix outside its
    /// keyspaces.
    ///
    /// Errors with [`SafeCopyError::BigMap`] if a map of `self` cannot be
    /// loaded (nothing is moved) or if the record cannot be written (all maps
    /// are moved, the keyspaces are not). Errors with
    /// [`SafeCopyError::Storage`] if the final deletion fails (everything is
    /// moved).
    pub fn promote_from(
        &mut self,
        keyspaces: CopyKeyspaces<Host::KeySpace>,
    ) -> Result<(), SafeCopyError> {
        let prefix = self.copy_prefix()?;

        let CopyKeyspaces {
            mut keyspaces,
            big_maps,
        } = keyspaces;
        // `keyspaces` are the copy's: the record in its `/tez/world_state`
        // is set for `self` before the move below puts it over `self`'s.
        self.big_maps.promote(
            big_maps,
            &mut self.host,
            &mut keyspaces.tez_world_state,
        )?;
        self.keyspaces
            .zip_mut(&mut keyspaces, |keyspace, copy| keyspace.move_from(copy));
        drop(keyspaces);
        delete_if_present(self.host.host, &prefix)?;
        Ok(())
    }

    /// Releases the savepoints of `/tez/tez_accounts` still open, clears the
    /// keyspaces of a safe copy and the big maps it loaded, and deletes what
    /// is left under its prefix.
    ///
    /// The release bypasses the Michelson journal: the caller must drop or
    /// reset the journal that counts these savepoints.
    ///
    /// Errors with [`SafeCopyError::NotACopy`] if `self` has no prefix: the
    /// handle is dropped and nothing is released, cleared or deleted. Errors
    /// with [`SafeCopyError::Storage`] if the deletion fails.
    pub fn revert_safe(mut self) -> Result<(), SafeCopyError> {
        let Some(prefix) = self.host.prefix.take() else {
            return Err(SafeCopyError::NotACopy);
        };
        self.tez_accounts_snapshot.commit();
        self.keyspaces.for_each_mut(|copy| copy.clear());
        self.big_maps.clear();
        drop(self.keyspaces);
        delete_if_present(self.host.host, &prefix)?;
        Ok(())
    }
}

/// Why a big map cannot be loaded.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum BigMapError {
    #[error("big map keyspace loader error: {0}")]
    Loader(#[from] KeySpaceLoaderError),
    #[error("cannot record the big maps stored: {0}")]
    Record(#[from] KeySpaceError),
}

/// Why a safe copy cannot be started, resumed, promoted or reverted.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum SafeCopyError {
    #[error("safe copy keyspace loader error: {0}")]
    Loader(#[from] KeySpaceLoaderError),
    #[error("safe copy big map error: {0}")]
    BigMap(#[from] BigMapError),
    #[error("the record of the big maps stored ends with an id cut short")]
    MalformedRecord,
    #[error("safe copy storage error: {0}")]
    Storage(#[from] RuntimeError),
    #[error("safe copy promoted with {0} savepoints open")]
    SavepointsOpen(usize),
    #[error("reverted handle is not a safe copy")]
    NotACopy,
    #[error("no safe copy to resume")]
    NoCopy,
}

/// Deletes `path` from `host`, if present.
fn delete_if_present(
    host: &mut impl StorageV1,
    path: &OwnedPath,
) -> Result<(), RuntimeError> {
    if host.store_has(path)?.is_none() {
        return Ok(());
    }
    host.store_delete(path)
}

/// The prefix of a safe copy of a handle with `prefix`: `/tmp` and `prefix`.
///
/// Errors with [`RuntimeError::PathNotFound`] if it exceeds the path size
/// limit.
fn copy_prefix_of(prefix: Option<&OwnedPath>) -> Result<OwnedPath, RuntimeError> {
    match prefix {
        None => Ok(OwnedPath::from(TMP_PATH)),
        Some(prefix) => concat(&TMP_PATH, prefix).map_err(|_| RuntimeError::PathNotFound),
    }
}

/// Loads the copy of the keyspace `name` that a safe copy of a handle built
/// by [`RuntimeKeyspaces::init`] on `host` holds, e.g. to read what a dropped
/// copy left on a kernel reboot. The keyspace is empty when no copy holds it.
///
/// Errors with [`SafeCopyError::Loader`] with the loader's error: a keyspace
/// already held elsewhere, or a name the loader cannot accept.
pub fn load_in_safe_copy<Host: KeySpaceLoader>(
    host: &mut Host,
    name: Name,
) -> Result<Host::KeySpace, SafeCopyError> {
    let prefix = copy_prefix_of(None)?;
    Ok(host.load_or_create(prefixed_name(&prefix, &name)?)?)
}

/// The keyspaces of a safe copy and its big maps, by id, for
/// [`RuntimeKeyspaces::promote_from`].
pub struct CopyKeyspaces<KS> {
    keyspaces: Keyspaces<KS>,
    big_maps: LoadedMaps<KS>,
}

/// The runtime keyspaces.
struct Keyspaces<KS> {
    eth_accounts: KS,
    tez_accounts: KS,
    evm_world_state: KS,
    tez_world_state: KS,
    common_world_state: KS,
}

impl<KS> Keyspaces<KS> {
    /// Loads each keyspace with `load`, by its name.
    fn load<E>(mut load: impl FnMut(Name) -> Result<KS, E>) -> Result<Self, E> {
        Ok(Self {
            eth_accounts: load(ETH_ACCOUNTS_KEYSPACE_NAME)?,
            tez_accounts: load(TEZ_ACCOUNTS_KEYSPACE_NAME)?,
            evm_world_state: load(EVM_WORLD_STATE_KEYSPACE_NAME)?,
            tez_world_state: load(TEZ_WORLD_STATE_KEYSPACE_NAME)?,
            common_world_state: load(COMMON_WORLD_STATE_KEYSPACE_NAME)?,
        })
    }

    /// Gives each keyspace to `f`.
    fn for_each_mut(&mut self, mut f: impl FnMut(&mut KS)) {
        f(&mut self.eth_accounts);
        f(&mut self.tez_accounts);
        f(&mut self.evm_world_state);
        f(&mut self.tez_world_state);
        f(&mut self.common_world_state);
    }

    /// Gives each keyspace to `f` with the same keyspace of `other`.
    fn zip_mut(&mut self, other: &mut Self, mut f: impl FnMut(&mut KS, &mut KS)) {
        f(&mut self.eth_accounts, &mut other.eth_accounts);
        f(&mut self.tez_accounts, &mut other.tez_accounts);
        f(&mut self.evm_world_state, &mut other.evm_world_state);
        f(&mut self.tez_world_state, &mut other.tez_world_state);
        f(&mut self.common_world_state, &mut other.common_world_state);
    }
}

/// The handle over a borrowed [`MockKernelHost`], for the tests.
pub type MockRuntimeKeyspaces<'host> = RuntimeKeyspaces<'host, MockKernelHost>;

/// The keyspaces the kernel holds from the inbox to the blueprint, before
/// block production: `/base`, `/tez/world_state`, `/evm/world_state`,
/// `/common_world_state` and `/kernel`.
///
/// The handles address the durable roots, not the safe copy of a block.
/// The kernel does not write through the world states while a safe copy is
/// open, and calls [`Self::into_base`] before it loads a
/// [`RuntimeKeyspaces`] on the same host, which holds the world states again.
pub struct BlueprintKeyspaces<KS> {
    base: KS,
    tez_world_state: KS,
    evm_world_state: KS,
    common_world_state: KS,
    kernel: KS,
}

impl<KS: KeySpace> BlueprintKeyspaces<KS> {
    /// Loads `/base`, `/tez/world_state`, `/evm/world_state`,
    /// `/common_world_state` then `/kernel` from `host`.
    ///
    /// Errors with the loader's error: a keyspace already held elsewhere, or
    /// a name the loader cannot accept.
    pub fn load<Host: KeySpaceLoader<KeySpace = KS>>(
        host: &mut Host,
    ) -> Result<Self, KeySpaceLoaderError> {
        let base = host.load_or_create(BASE_KEYSPACE_NAME)?;
        let tez_world_state = host.load_or_create(TEZ_WORLD_STATE_KEYSPACE_NAME)?;
        let evm_world_state = host.load_or_create(EVM_WORLD_STATE_KEYSPACE_NAME)?;
        let common_world_state = host.load_or_create(COMMON_WORLD_STATE_KEYSPACE_NAME)?;
        let kernel = host.load_or_create(KERNEL_KEYSPACE_NAME)?;
        Ok(Self {
            base,
            tez_world_state,
            evm_world_state,
            common_world_state,
            kernel,
        })
    }

    /// The `/base` keyspace.
    pub fn base(&self) -> &KS {
        &self.base
    }

    /// The `/base` keyspace, for the writers.
    pub fn base_mut(&mut self) -> &mut KS {
        &mut self.base
    }

    /// The `/tez/world_state` keyspace.
    pub fn tez_world_state(&self) -> &KS {
        &self.tez_world_state
    }

    /// The `/tez/world_state` keyspace, for the writers.
    pub fn tez_world_state_mut(&mut self) -> &mut KS {
        &mut self.tez_world_state
    }

    /// The `/evm/world_state` keyspace.
    pub fn evm_world_state(&self) -> &KS {
        &self.evm_world_state
    }

    /// The `/evm/world_state` keyspace, for the writers.
    pub fn evm_world_state_mut(&mut self) -> &mut KS {
        &mut self.evm_world_state
    }

    /// The `/common_world_state` keyspace.
    pub fn common_world_state(&self) -> &KS {
        &self.common_world_state
    }

    /// The `/common_world_state` keyspace, for the writers.
    pub fn common_world_state_mut(&mut self) -> &mut KS {
        &mut self.common_world_state
    }

    /// The `/base` and `/kernel` keyspaces, for a writer that needs both at
    /// once.
    pub fn base_and_kernel_mut(&mut self) -> (&mut KS, &mut KS) {
        (&mut self.base, &mut self.kernel)
    }

    /// The `/base` and `/common_world_state` keyspaces, for a writer that
    /// needs both at once.
    pub fn base_and_common_world_state_mut(&mut self) -> (&mut KS, &mut KS) {
        (&mut self.base, &mut self.common_world_state)
    }

    /// The `/evm/world_state` and `/common_world_state` keyspaces, for a
    /// writer that needs both at once.
    pub fn evm_and_common_world_state_mut(&mut self) -> (&mut KS, &mut KS) {
        (&mut self.evm_world_state, &mut self.common_world_state)
    }

    /// Keeps `/base` and drops the other keyspaces, so that a
    /// [`RuntimeKeyspaces::init`] on the same host can load the world states
    /// again.
    pub fn into_base(self) -> KS {
        self.base
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_smart_rollup_keyspace::Key;

    const PROBE: Key = Key::from_static(b"/probe");

    #[test]
    fn load_holds_the_live_roots_until_into_base() {
        let mut host = MockKernelHost::default();
        let mut bk = BlueprintKeyspaces::load(&mut host).unwrap();
        assert_eq!(bk.base().name().to_string(), "/base");
        assert_eq!(bk.tez_world_state().name().to_string(), "/tez/world_state");
        assert_eq!(bk.evm_world_state().name().to_string(), "/evm/world_state");
        assert_eq!(
            bk.common_world_state().name().to_string(),
            "/common_world_state"
        );
        assert_eq!(bk.base_and_kernel_mut().1.name().to_string(), "/kernel");
        bk.tez_world_state_mut().set(&PROBE, b"live").unwrap();
        assert_eq!(
            host.store_read_all(&RefPath::assert_from(b"/tez/world_state/probe"))
                .unwrap(),
            b"live"
        );
        bk.evm_world_state_mut().set(&PROBE, b"live").unwrap();
        assert_eq!(
            host.store_read_all(&RefPath::assert_from(b"/evm/world_state/probe"))
                .unwrap(),
            b"live"
        );
        bk.common_world_state_mut().set(&PROBE, b"live").unwrap();
        assert_eq!(
            host.store_read_all(&RefPath::assert_from(b"/common_world_state/probe"))
                .unwrap(),
            b"live"
        );
        // The world states and `/kernel` are still held: they cannot be
        // loaded again.
        for name in [
            TEZ_WORLD_STATE_KEYSPACE_NAME,
            EVM_WORLD_STATE_KEYSPACE_NAME,
            COMMON_WORLD_STATE_KEYSPACE_NAME,
            KERNEL_KEYSPACE_NAME,
        ] {
            assert!(matches!(
                host.load_or_create(name),
                Err(KeySpaceLoaderError::AlreadyLoaded)
            ));
        }
        let base = bk.into_base();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            rk.tez_world_state().get(&PROBE).as_deref(),
            Some(&b"live"[..])
        );
        assert_eq!(
            rk.evm_world_state().get(&PROBE).as_deref(),
            Some(&b"live"[..])
        );
        assert_eq!(
            rk.common_world_state().get(&PROBE).as_deref(),
            Some(&b"live"[..])
        );
        assert_eq!(base.name().to_string(), "/base");
    }

    #[test]
    fn tez_accounts_snapshot_starts_empty() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(rk.tez_accounts_snapshot().len(), 0);
        assert_eq!(rk.tez_accounts_release_to(0), Ok(()));
        assert_eq!(
            rk.tez_accounts_release_to(1),
            Err(SnapshotError::ReleaseAboveHeight { height: 1, len: 0 })
        );
        assert_eq!(rk.tez_accounts_rollback(), Err(SnapshotError::NoSavepoint));
        assert_eq!(
            rk.tez_accounts_restore_top(),
            Err(SnapshotError::NoSavepoint)
        );
    }

    #[test]
    fn tez_accounts_snapshot_restores_and_commit_keeps_the_writes() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"v0").unwrap();
        rk.tez_accounts_savepoint().unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"v1").unwrap();
        rk.tez_accounts_restore_top().unwrap();
        assert_eq!(rk.tez_accounts().get(&PROBE).as_deref(), Some(&b"v0"[..]));

        rk.tez_accounts_mut().set(&PROBE, b"v2").unwrap();
        rk.tez_accounts_savepoint().unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"v3").unwrap();
        rk.tez_accounts_rollback().unwrap();
        assert_eq!(rk.tez_accounts().get(&PROBE).as_deref(), Some(&b"v2"[..]));
        assert_eq!(rk.tez_accounts_snapshot().len(), 1);

        rk.tez_accounts_mut().set(&PROBE, b"v4").unwrap();
        rk.tez_accounts_release_all();
        assert_eq!(rk.tez_accounts().get(&PROBE).as_deref(), Some(&b"v4"[..]));
        assert_eq!(rk.tez_accounts_snapshot().len(), 0);
        // Releasing every savepoint dropped the backup still held.
        let backup = RefPath::assert_from(b"/__savepoint/0/tez/tez_accounts/probe");
        assert!(rk.host().store_has(&backup).unwrap().is_none());
        // And the stack starts again at index 0.
        rk.tez_accounts_savepoint().unwrap();
        assert_eq!(rk.host().store_read_all(&backup).unwrap(), b"v4");
    }

    // The safe-copy tests read keyspaces only through keyspace handles: under
    // the NDS backend, a keyspace is not at the durable path of its name.

    /// The number of runtime keyspaces.
    const KEYSPACES: usize = 5;

    const LIVE_NAMES: [&str; KEYSPACES] = [
        "/evm/eth_accounts",
        "/tez/tez_accounts",
        "/evm/world_state",
        "/tez/world_state",
        "/common_world_state",
    ];

    const TMP_NAMES: [&str; KEYSPACES] = [
        "/tmp/evm/eth_accounts",
        "/tmp/tez/tez_accounts",
        "/tmp/evm/world_state",
        "/tmp/tez/world_state",
        "/tmp/common_world_state",
    ];

    const TMP_TMP_NAMES: [&str; KEYSPACES] = [
        "/tmp/tmp/evm/eth_accounts",
        "/tmp/tmp/tez/tez_accounts",
        "/tmp/tmp/evm/world_state",
        "/tmp/tmp/tez/world_state",
        "/tmp/tmp/common_world_state",
    ];

    const NONE: [Option<Vec<u8>>; KEYSPACES] = [const { None }; KEYSPACES];

    /// The value at the probe of each keyspace of `names`, loaded on `loader`.
    fn probes_in(
        loader: &mut impl KeySpaceLoader,
        names: [&str; KEYSPACES],
    ) -> [Option<Vec<u8>>; KEYSPACES] {
        names.map(|name| {
            let keyspace = loader
                .load_or_create(Name::try_from(name.to_string()).unwrap())
                .unwrap();
            keyspace.get(&PROBE).map(|value| value.to_vec())
        })
    }

    /// A host whose keyspaces hold `before` at the probe.
    fn seeded_host() -> MockKernelHost {
        let mut host = MockKernelHost::default();
        set_probes(&mut RuntimeKeyspaces::init(&mut host).unwrap(), b"before");
        host
    }

    /// The name of each keyspace of `rk`.
    fn names<Host: KeySpaceLoader>(
        rk: &RuntimeKeyspaces<'_, Host>,
    ) -> [String; KEYSPACES] {
        [
            rk.eth_accounts().name().to_string(),
            rk.tez_accounts().name().to_string(),
            rk.evm_world_state().name().to_string(),
            rk.tez_world_state().name().to_string(),
            rk.common_world_state().name().to_string(),
        ]
    }

    /// Writes `value` at the probe of each keyspace of `rk`.
    fn set_probes<Host: KeySpaceLoader>(
        rk: &mut RuntimeKeyspaces<'_, Host>,
        value: &[u8],
    ) {
        rk.eth_accounts_mut().set(&PROBE, value).unwrap();
        rk.tez_accounts_mut().set(&PROBE, value).unwrap();
        rk.evm_world_state_mut().set(&PROBE, value).unwrap();
        rk.tez_world_state_mut().set(&PROBE, value).unwrap();
        rk.common_world_state_mut().set(&PROBE, value).unwrap();
    }

    /// The value at the probe of each keyspace of `rk`.
    fn get_probes<Host: KeySpaceLoader>(
        rk: &RuntimeKeyspaces<'_, Host>,
    ) -> [Option<Vec<u8>>; KEYSPACES] {
        [
            rk.eth_accounts().get(&PROBE),
            rk.tez_accounts().get(&PROBE),
            rk.evm_world_state().get(&PROBE),
            rk.tez_world_state().get(&PROBE),
            rk.common_world_state().get(&PROBE),
        ]
        .map(|value| value.map(|value| value.to_vec()))
    }

    fn all(value: &[u8]) -> [Option<Vec<u8>>; KEYSPACES] {
        [(); KEYSPACES].map(|()| Some(value.to_vec()))
    }

    #[test]
    fn start_safe_copies_every_keyspace_under_tmp() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            assert_eq!(names(&copy), TMP_NAMES);
            assert_eq!(get_probes(&copy), all(b"before"));
            set_probes(&mut copy, b"after");
            let inner = copy.start_safe().unwrap();
            assert_eq!(names(&inner), TMP_TMP_NAMES);
            assert_eq!(get_probes(&inner), all(b"after"));
        }
        // Dropped unclosed: the writes stay in the copy.
        assert_eq!(probes_in(&mut host, LIVE_NAMES), all(b"before"));
        assert_eq!(probes_in(&mut host, TMP_NAMES), all(b"after"));
        assert_eq!(probes_in(&mut host, TMP_TMP_NAMES), all(b"after"));
    }

    #[test]
    fn promote_from_moves_the_writes_to_the_parent() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            set_probes(&mut copy, b"after");
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
            assert_eq!(get_probes(&rk), all(b"after"));
        }
        assert_eq!(probes_in(&mut host, LIVE_NAMES), all(b"after"));
        assert_eq!(probes_in(&mut host, TMP_NAMES), NONE);
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn revert_safe_leaves_the_parent_untouched() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            set_probes(&mut copy, b"after");
            copy.revert_safe().unwrap();
            assert_eq!(get_probes(&rk), all(b"before"));
        }
        assert_eq!(probes_in(&mut host, LIVE_NAMES), all(b"before"));
        assert_eq!(probes_in(&mut host, TMP_NAMES), NONE);
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn revert_safe_refuses_a_handle_that_is_not_a_copy() {
        let mut host = seeded_host();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(rk.revert_safe(), Err(SafeCopyError::NotACopy));
        assert_eq!(probes_in(&mut host, LIVE_NAMES), all(b"before"));
    }

    #[test]
    fn a_reverted_inner_copy_leaves_the_outer_writes() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut outer = rk.start_safe().unwrap();
            set_probes(&mut outer, b"outer");
            let mut inner = outer.start_safe().unwrap();
            assert_eq!(get_probes(&inner), all(b"outer"));
            set_probes(&mut inner, b"inner");
            inner.revert_safe().unwrap();
            assert_eq!(get_probes(&outer), all(b"outer"));
            let keyspaces = outer.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(probes_in(&mut host, LIVE_NAMES), all(b"outer"));
        assert_eq!(probes_in(&mut host, TMP_TMP_NAMES), NONE);
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn a_promoted_inner_copy_reaches_live_only_with_the_outer_one() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut outer = rk.start_safe().unwrap();
            let mut inner = outer.start_safe().unwrap();
            set_probes(&mut inner, b"after");
            let keyspaces = inner.into_keyspaces().unwrap();
            outer.promote_from(keyspaces).unwrap();
            assert_eq!(names(&outer), TMP_NAMES);
            assert_eq!(get_probes(&outer), all(b"after"));
        }
        // The outer copy, dropped unclosed, holds the writes; live does not.
        assert_eq!(probes_in(&mut host, LIVE_NAMES), all(b"before"));
        assert_eq!(probes_in(&mut host, TMP_TMP_NAMES), NONE);
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let outer = rk.resume_safe().unwrap();
            let keyspaces = outer.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(probes_in(&mut host, LIVE_NAMES), all(b"after"));
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn the_keyspaces_of_a_grandchild_promote_into_the_root() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut outer = rk.start_safe().unwrap();
            set_probes(&mut outer, b"outer");
            let mut inner = outer.start_safe().unwrap();
            set_probes(&mut inner, b"inner");
            let keyspaces = inner.into_keyspaces().unwrap();
            drop(outer);
            rk.promote_from(keyspaces).unwrap();
            assert_eq!(get_probes(&rk), all(b"inner"));
        }
        assert_eq!(probes_in(&mut host, LIVE_NAMES), all(b"inner"));
        assert_eq!(probes_in(&mut host, TMP_TMP_NAMES), NONE);
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn resume_safe_fails_without_a_copy() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(rk.resume_safe().err(), Some(SafeCopyError::NoCopy));

        let mut copy = rk.start_safe().unwrap();
        set_probes(&mut copy, b"after");
        let keyspaces = copy.into_keyspaces().unwrap();
        rk.promote_from(keyspaces).unwrap();
        assert_eq!(rk.resume_safe().err(), Some(SafeCopyError::NoCopy));

        rk.start_safe().unwrap().revert_safe().unwrap();
        assert_eq!(rk.resume_safe().err(), Some(SafeCopyError::NoCopy));
        assert_eq!(get_probes(&rk), all(b"after"));
    }

    #[test]
    fn resume_safe_reopens_the_copy_of_a_dropped_handle() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            set_probes(&mut copy, b"after");
        }
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(get_probes(&rk), all(b"before"));
        let copy = rk.resume_safe().unwrap();
        assert_eq!(names(&copy), TMP_NAMES);
        assert_eq!(get_probes(&copy), all(b"after"));
        let keyspaces = copy.into_keyspaces().unwrap();
        rk.promote_from(keyspaces).unwrap();
        assert_eq!(get_probes(&rk), all(b"after"));
        assert_eq!(rk.host().store_has(&TMP_PATH).unwrap(), None);
    }

    /// A raw path outside the keyspaces.
    const RAW: RefPath = RefPath::assert_from(b"/raw");

    /// A key that only a copy holds, e.g. a trace of an interrupted block.
    const STALE: Key = Key::from_static(b"/trace/call_trace/0");

    #[test]
    fn start_safe_deletes_what_a_dropped_copy_left_and_resume_safe_keeps_it() {
        let tmp_raw = RefPath::assert_from(b"/tmp/raw");
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.host_mut().store_write_all(&RAW, b"left").unwrap();
            set_probes(&mut copy, b"left");
            copy.common_world_state_mut().set(&STALE, b"left").unwrap();
        }
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let copy = rk.resume_safe().unwrap();
            assert_eq!(copy.host().store_read_all(&RAW).unwrap(), b"left");
            assert_eq!(get_probes(&copy), all(b"left"));
        }
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let copy = rk.start_safe().unwrap();
        assert_eq!(copy.host().host.store_has(&tmp_raw).unwrap(), None);
        assert_eq!(get_probes(&copy), all(b"before"));
        assert_eq!(copy.common_world_state().get(&STALE), None);
    }

    #[test]
    fn start_safe_failing_partway_writes_nothing() {
        let leftover = RefPath::assert_from(b"/tmp/raw");
        let mut host = seeded_host();
        host.store_write_all(&leftover, b"left").unwrap();
        // Held, so loading the copy of `/tez/world_state` fails.
        let held = host
            .load_or_create(Name::from_static("/tmp/tez/world_state"))
            .unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            assert_eq!(
                rk.start_safe().err(),
                Some(SafeCopyError::Loader(KeySpaceLoaderError::AlreadyLoaded))
            );
            assert_eq!(rk.host().store_read_all(&leftover).unwrap(), b"left");
        }
        assert_eq!(held.get(&PROBE), None);
        drop(held);
        assert_eq!(probes_in(&mut host, TMP_NAMES), NONE);
    }

    /// The raw accesses of a copy go under its prefix, and are dropped when it
    /// closes: only its keyspaces are promoted.
    #[test]
    fn raw_accesses_follow_the_copy_and_are_not_promoted() {
        let tmp_raw = RefPath::assert_from(b"/tmp/raw");
        let tmp_tmp_raw = RefPath::assert_from(b"/tmp/tmp/raw");
        let mut host = seeded_host();
        host.store_write_all(&RAW, b"live").unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut outer = rk.start_safe().unwrap();
            // Only the keyspaces are copied.
            assert_eq!(outer.host().store_has(&RAW).unwrap(), None);
            outer.host_mut().store_write_all(&RAW, b"outer").unwrap();
            set_probes(&mut outer, b"outer");
            assert_eq!(
                outer.host().host.store_read_all(&tmp_raw).unwrap(),
                b"outer"
            );
            assert_eq!(outer.host().host.store_read_all(&RAW).unwrap(), b"live");
            let mut inner = outer.start_safe().unwrap();
            assert_eq!(inner.host().store_has(&RAW).unwrap(), None);
            inner.host_mut().store_write_all(&RAW, b"inner").unwrap();
            assert_eq!(
                inner.host().host.store_read_all(&tmp_tmp_raw).unwrap(),
                b"inner"
            );
            inner.revert_safe().unwrap();
            assert_eq!(outer.host().store_read_all(&RAW).unwrap(), b"outer");
            let keyspaces = outer.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
            assert_eq!(get_probes(&rk), all(b"outer"));
        }
        assert_eq!(host.store_read_all(&RAW).unwrap(), b"live");
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn revert_safe_deletes_the_raw_writes_outside_the_keyspaces() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        copy.host_mut().store_write_all(&RAW, b"inside").unwrap();
        copy.revert_safe().unwrap();
        assert_eq!(rk.host().store_has(&RAW).unwrap(), None);
        assert_eq!(rk.host().store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn a_savepoint_of_the_parent_is_usable_again_after_promote() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.tez_accounts_savepoint().unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"outer").unwrap();
        let mut copy = rk.start_safe().unwrap();
        assert_eq!(copy.tez_accounts_snapshot().len(), 0);
        assert_eq!(
            copy.tez_accounts_rollback(),
            Err(SnapshotError::NoSavepoint)
        );
        assert_eq!(
            copy.tez_accounts_release_to(1),
            Err(SnapshotError::ReleaseAboveHeight { height: 1, len: 0 })
        );
        copy.tez_accounts_mut().set(&PROBE, b"inner").unwrap();
        let keyspaces = copy.into_keyspaces().unwrap();
        rk.promote_from(keyspaces).unwrap();

        assert_eq!(rk.tez_accounts_snapshot().len(), 1);
        rk.tez_accounts_rollback().unwrap();
        assert_eq!(
            rk.tez_accounts().get(&PROBE).as_deref(),
            Some(&b"before"[..])
        );
    }

    #[test]
    fn the_savepoints_of_a_copy_are_under_tmp() {
        let backup =
            RefPath::assert_from(b"/tmp/__savepoint/0/tmp/tez/tez_accounts/probe");
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        copy.tez_accounts_savepoint().unwrap();
        assert_eq!(copy.host().host.store_read_all(&backup).unwrap(), b"before");
        assert_eq!(
            copy.host()
                .host
                .store_has(&RefPath::assert_from(b"/__savepoint"))
                .unwrap(),
            None
        );
        copy.tez_accounts_mut().set(&PROBE, b"after").unwrap();
        copy.tez_accounts_release_to(0).unwrap();
        let keyspaces = copy.into_keyspaces().unwrap();
        rk.promote_from(keyspaces).unwrap();
        assert_eq!(rk.host().store_has(&backup).unwrap(), None);
        assert_eq!(
            rk.tez_accounts().get(&PROBE).as_deref(),
            Some(&b"after"[..])
        );
    }

    #[test]
    fn the_savepoints_of_a_copy_of_a_copy_are_under_its_prefix() {
        let backup = RefPath::assert_from(
            b"/tmp/tmp/__savepoint/0/tmp/tmp/tez/tez_accounts/probe",
        );
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        let mut nested = copy.start_safe().unwrap();
        nested.tez_accounts_savepoint().unwrap();
        assert_eq!(
            nested.host().host.store_read_all(&backup).unwrap(),
            b"before"
        );
        nested.tez_accounts_release_to(0).unwrap();
        assert_eq!(nested.host().host.store_has(&backup).unwrap(), None);
    }

    #[test]
    fn load_in_safe_copy_reads_what_a_dropped_copy_left() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.common_world_state_mut().set(&PROBE, b"left").unwrap();
        }
        let left = load_in_safe_copy(&mut host, COMMON_WORLD_STATE_KEYSPACE_NAME)
            .unwrap()
            .get(&PROBE);
        assert_eq!(left.as_deref(), Some(&b"left"[..]));
    }

    #[test]
    fn promoting_a_copy_with_a_savepoint_open_fails() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        copy.tez_accounts_savepoint().unwrap();
        assert_eq!(
            copy.into_keyspaces().err(),
            Some(SafeCopyError::SavepointsOpen(1))
        );
    }

    #[test]
    fn revert_safe_releases_the_savepoints_left_open() {
        let backups = RefPath::assert_from(b"/tmp/__savepoint");
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.tez_accounts_savepoint().unwrap();
            copy.tez_accounts_mut().set(&PROBE, b"inside").unwrap();
            copy.tez_accounts_savepoint().unwrap();
            assert_eq!(copy.tez_accounts_snapshot().len(), 2);
            assert!(copy.host().host.store_has(&backups).unwrap().is_some());
            copy.revert_safe().unwrap();
            assert_eq!(
                rk.tez_accounts().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
        }
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    fn map(id: i64) -> BigMapKeyspaceId {
        BigMapKeyspaceId(id)
    }

    /// The value at the probe of big map `id`, on `loader`, under `prefix`.
    fn map_probe_in(
        loader: &mut impl KeySpaceLoader,
        prefix: &str,
        id: i64,
    ) -> Option<Vec<u8>> {
        let name = Name::try_from(format!("{prefix}/tez/big_maps/{id}")).unwrap();
        loader.load_or_create(name).unwrap().get(&PROBE)
    }

    /// A host whose big map 0 holds `before` at the probe.
    fn host_with_map() -> MockKernelHost {
        let mut host = seeded_host();
        RuntimeKeyspaces::init(&mut host)
            .unwrap()
            .big_map_mut(&map(0))
            .unwrap()
            .set(&PROBE, b"before")
            .unwrap();
        host
    }

    #[test]
    fn big_map_ids_display_in_decimal() {
        assert_eq!(map(42).to_string(), "42");
        assert_eq!(map(-3).to_string(), "-3");
        assert_eq!(map(i64::MIN).to_string(), "-9223372036854775808");
    }

    #[test]
    fn a_negative_big_map_id_loads_its_own_keyspace() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            assert_eq!(
                rk.big_map(&map(-1)).unwrap().name().to_string(),
                "/tez/big_maps/-1"
            );
            rk.big_map_mut(&map(-1))
                .unwrap()
                .set(&PROBE, b"before")
                .unwrap();
        }
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            assert_eq!(
                copy.big_map(&map(-1)).unwrap().name().to_string(),
                "/tmp/tez/big_maps/-1"
            );
            assert_eq!(
                copy.big_map(&map(-1)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            copy.big_map_mut(&map(-1))
                .unwrap()
                .set(&PROBE, b"after")
                .unwrap();
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(map_probe_in(&mut host, "", -1), Some(b"after".to_vec()));
        // Map -1 does not alias map 1.
        assert_eq!(map_probe_in(&mut host, "", 1), None);
    }

    #[test]
    fn a_big_map_is_loaded_on_first_access_only() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            assert_eq!(
                rk.big_map(&map(0)).unwrap().name().to_string(),
                "/tez/big_maps/0"
            );
            assert_eq!(
                rk.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            // Loaded once, then held.
            rk.big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"after")
                .unwrap();
            assert_eq!(
                rk.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"after"[..])
            );
            // A map never accessed is not loaded: it can still be loaded elsewhere.
            assert!(rk
                .host_mut()
                .host
                .load_or_create(Name::from_static("/tez/big_maps/1"))
                .is_ok());
        }
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"after".to_vec()));
    }

    #[test]
    fn a_copy_fills_a_big_map_from_the_live_state_and_promotes_it() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            assert_eq!(
                copy.big_map(&map(0)).unwrap().name().to_string(),
                "/tmp/tez/big_maps/0"
            );
            assert_eq!(
                copy.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            copy.big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"after")
                .unwrap();
            let keyspaces = copy.into_keyspaces().unwrap();
            assert_eq!(
                rk.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            rk.promote_from(keyspaces).unwrap();
            assert_eq!(
                rk.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"after"[..])
            );
        }
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"after".to_vec()));
        assert_eq!(map_probe_in(&mut host, "/tmp", 0), None);
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn start_safe_keeps_the_big_maps_of_the_handle() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.big_map_mut(&map(0))
            .unwrap()
            .set(&PROBE, b"handle")
            .unwrap();
        {
            let mut copy = rk.start_safe().unwrap();
            // Not copied when the copy starts, but filled on first access
            // from the map `rk` holds.
            assert!(copy.big_maps.loaded.is_empty());
            assert_eq!(
                copy.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"handle"[..])
            );
        }
        assert_eq!(
            rk.big_maps.loaded[&map(0)].get(&PROBE).as_deref(),
            Some(&b"handle"[..])
        );
        // A handle with no prefix records no map: the unprefixed one is the
        // map.
        assert_eq!(rk.tez_world_state().get(&BIG_MAPS_STORED), None);
    }

    /// In a block, the next operation sees the big maps the operation before
    /// it wrote.
    #[test]
    fn the_next_copy_sees_the_big_maps_a_promoted_copy_wrote() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut block = rk.start_safe().unwrap();
        write_map_and_promote(&mut block, b"operation");
        let mut next = block.start_safe().unwrap();
        assert!(next.big_maps.loaded.is_empty());
        assert_eq!(
            next.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
            Some(&b"operation"[..])
        );
    }

    /// Writes `value` at the probe of map 0 in a safe copy of `handle`, and
    /// promotes the copy into `handle`.
    fn write_map_and_promote<Host: KeySpaceLoader + StorageV1>(
        handle: &mut RuntimeKeyspaces<'_, Host>,
        value: &[u8],
    ) {
        let mut copy = handle.start_safe().unwrap();
        copy.big_map_mut(&map(0))
            .unwrap()
            .set(&PROBE, value)
            .unwrap();
        let keyspaces = copy.into_keyspaces().unwrap();
        handle.promote_from(keyspaces).unwrap();
    }

    /// The ids in the record of the big maps stored, in `tez_world_state`.
    fn recorded(tez_world_state: &impl KeySpace) -> Vec<BigMapKeyspaceId> {
        read_record(tez_world_state).unwrap()
    }

    #[test]
    fn promote_from_keeps_the_big_maps_loaded() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut block = rk.start_safe().unwrap();
        write_map_and_promote(&mut block, b"operation");
        let promoted = &block.big_maps.loaded[&map(0)];
        assert_eq!(promoted.name().to_string(), "/tmp/tez/big_maps/0");
        assert_eq!(promoted.get(&PROBE).as_deref(), Some(&b"operation"[..]));
        // The block records the map it now stores.
        assert_eq!(recorded(block.tez_world_state()), vec![map(0)]);
    }

    #[test]
    fn a_copy_records_the_big_maps_it_stores() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut block = rk.start_safe().unwrap();
        block.big_map(&map(1)).unwrap();
        block.big_map(&map(0)).unwrap();
        // Each map once, on first access.
        block.big_map(&map(1)).unwrap();
        assert_eq!(recorded(block.tez_world_state()), vec![map(1), map(0)]);
        let mut operation = block.start_safe().unwrap();
        // The record inherited with `/tez/world_state` is the block's.
        assert_eq!(recorded(operation.tez_world_state()), vec![]);
        operation.big_map(&map(2)).unwrap();
        assert_eq!(recorded(operation.tez_world_state()), vec![map(2)]);
        let keyspaces = operation.into_keyspaces().unwrap();
        block.promote_from(keyspaces).unwrap();
        assert_eq!(
            recorded(block.tez_world_state()),
            vec![map(0), map(1), map(2)]
        );
    }

    #[test]
    fn promoting_into_a_handle_with_no_prefix_leaves_no_record() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut block = rk.start_safe().unwrap();
            write_map_and_promote(&mut block, b"operation");
            let keyspaces = block.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
            assert_eq!(rk.tez_world_state().get(&BIG_MAPS_STORED), None);
        }
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"operation".to_vec()));
    }

    #[test]
    fn a_copy_fills_a_big_map_from_the_nearest_handle_that_stores_it() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut block = rk.start_safe().unwrap();
            write_map_and_promote(&mut block, b"block");
            let mut operation = block.start_safe().unwrap();
            {
                // Stored by the block only.
                let mut inner = operation.start_safe().unwrap();
                assert_eq!(
                    inner.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                    Some(&b"block"[..])
                );
                inner.revert_safe().unwrap();
            }
            write_map_and_promote(&mut operation, b"operation");
            {
                // Stored by the operation and by the block: the operation is
                // the nearest.
                let mut inner = operation.start_safe().unwrap();
                assert_eq!(
                    inner.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                    Some(&b"operation"[..])
                );
                inner.revert_safe().unwrap();
            }
            // The map the operation holds is promoted.
            let keyspaces = operation.into_keyspaces().unwrap();
            block.promote_from(keyspaces).unwrap();
            let keyspaces = block.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"operation".to_vec()));
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn revert_safe_clears_the_big_maps_a_promoted_copy_moved_in() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut block = rk.start_safe().unwrap();
            write_map_and_promote(&mut block, b"operation");
            block.revert_safe().unwrap();
        }
        assert_eq!(map_probe_in(&mut host, "/tmp", 0), None);
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"before".to_vec()));
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn revert_safe_clears_the_big_maps_of_the_copy() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"after")
                .unwrap();
            copy.big_map_mut(&map(1))
                .unwrap()
                .set(&PROBE, b"new")
                .unwrap();
            copy.revert_safe().unwrap();
            assert_eq!(
                rk.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            assert_eq!(rk.big_map(&map(1)).unwrap().get(&PROBE), None);
        }
        assert_eq!(map_probe_in(&mut host, "/tmp", 0), None);
        assert_eq!(map_probe_in(&mut host, "/tmp", 1), None);
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn a_big_map_cleared_in_a_copy_is_cleared_by_promote() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.big_map_mut(&map(0)).unwrap().clear();
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(map_probe_in(&mut host, "", 0), None);
        assert_eq!(
            host.store_has(&RefPath::assert_from(b"/tez/big_maps/0"))
                .unwrap(),
            None
        );
    }

    #[test]
    fn an_inner_copy_fills_a_big_map_no_handle_loaded_from_the_live_state() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut outer = rk.start_safe().unwrap();
            let mut inner = outer.start_safe().unwrap();
            // Neither `rk` nor `outer` loaded map 0: `inner` fills it from the
            // live state, and they still have not loaded it.
            assert_eq!(
                inner.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            inner
                .big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"inner")
                .unwrap();
            let keyspaces = inner.into_keyspaces().unwrap();
            assert!(!outer.big_maps.loaded.contains_key(&map(0)));
            assert_eq!(recorded(outer.tez_world_state()), vec![]);
            assert_eq!(
                outer.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            outer.promote_from(keyspaces).unwrap();
            assert_eq!(
                outer.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"inner"[..])
            );
            // Map 1 was never written.
            assert_eq!(outer.big_map(&map(1)).unwrap().get(&PROBE), None);
            let keyspaces = outer.into_keyspaces().unwrap();
            assert_eq!(
                rk.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"inner".to_vec()));
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn an_inner_copy_sees_the_writes_of_the_outer_one() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut outer = rk.start_safe().unwrap();
        outer
            .big_map_mut(&map(0))
            .unwrap()
            .set(&PROBE, b"outer")
            .unwrap();
        let mut inner = outer.start_safe().unwrap();
        assert_eq!(
            inner.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
            Some(&b"outer"[..])
        );
        inner.revert_safe().unwrap();
        assert_eq!(
            outer.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
            Some(&b"outer"[..])
        );
    }

    #[test]
    fn promote_from_failing_to_load_a_big_map_moves_nothing() {
        let mut host = host_with_map();
        // Map 1 of `outer` is held: `outer` cannot load it.
        let held = host
            .load_or_create(Name::from_static("/tmp/tez/big_maps/1"))
            .unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut outer = rk.start_safe().unwrap();
            let mut inner = outer.start_safe().unwrap();
            set_probes(&mut inner, b"after");
            inner
                .big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"after")
                .unwrap();
            // Filled with what `outer` holds for it: `outer` loads nothing.
            inner.big_map_mut(&map(1)).unwrap();
            let keyspaces = inner.into_keyspaces().unwrap();
            assert_eq!(
                outer.promote_from(keyspaces),
                Err(SafeCopyError::BigMap(BigMapError::Loader(
                    KeySpaceLoaderError::AlreadyLoaded
                )))
            );
            // Map 0, which loads, is not moved either: `outer` holds no map,
            // and sees map 0 as the live state does.
            assert_eq!(get_probes(&outer), all(b"before"));
            assert!(outer.big_maps.loaded.is_empty());
            assert_eq!(
                outer.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
        }
        drop(held);
        // The copy keeps its write to map 0.
        assert_eq!(
            map_probe_in(&mut host, "/tmp/tmp", 0),
            Some(b"after".to_vec())
        );
    }

    #[test]
    fn resume_safe_reloads_the_big_maps_the_copy_stores() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"after")
                .unwrap();
            copy.big_map(&map(1)).unwrap();
        }
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.resume_safe().unwrap();
            // Loaded as stored under the prefix of the copy, not filled from
            // the live state again.
            assert_eq!(
                copy.big_maps.loaded.keys().collect::<Vec<_>>(),
                vec![&map(0), &map(1)]
            );
            assert_eq!(
                copy.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"after"[..])
            );
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"after".to_vec()));
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn resume_safe_fails_on_a_malformed_record() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.big_map(&map(0)).unwrap();
            // An id cut short.
            copy.tez_world_state_mut()
                .set(&BIG_MAPS_STORED, [0; 7])
                .unwrap();
        }
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(rk.resume_safe().err(), Some(SafeCopyError::MalformedRecord));
    }

    /// Far beyond any realistic nesting of cross-runtime calls: the names of
    /// the backups still fit the keyspace name size limit.
    #[test]
    fn a_copy_of_a_copy_fits_a_thousand_savepoints() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        let mut nested = copy.start_safe().unwrap();
        for _ in 0..1000 {
            nested.tez_accounts_savepoint().unwrap();
        }
        assert_eq!(nested.tez_accounts_snapshot().len(), 1000);
        nested.tez_accounts_release_all();
        nested.revert_safe().unwrap();
    }
}
