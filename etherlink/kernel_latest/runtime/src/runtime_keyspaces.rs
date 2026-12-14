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
//! `__safe_copy` is reserved too: it marks the `/common_world_state` of an
//! open safe copy.
//!
//! [`RuntimeKeyspaces::start_safe`] gives a safe copy of a handle: a handle
//! of its own, over copies of the keyspaces under `/tmp` and the prefix of
//! the handle, whose raw accesses go under that same prefix (see
//! [`RawHost`]). It is closed by [`RuntimeKeyspaces::into_keyspaces`] and
//! [`RuntimeKeyspaces::promote_from`] on the handle it copies, which keep
//! its writes, or by [`RuntimeKeyspaces::revert_safe`], which drops them.
//! Closing a copy acts on its keyspaces and its big maps only: its other raw
//! writes stay under its prefix.
//! Safe copies nest: a copy of a copy is under `/tmp/tmp`.
//!
//! Each big map has a keyspace of its own, `/tez/big_maps/{id}`, loaded on
//! first access through [`RuntimeKeyspaces::big_map`] or
//! [`RuntimeKeyspaces::big_map_mut`]. With the `irmin-compat` feature, a safe
//! copy starts with a copy of the whole tree `/tez/big_maps` of the handle it
//! copies, under its own prefix, promoting it moves that tree back over the
//! handle's, and reverting it deletes that tree; its writes to the maps are
//! kept or dropped with the rest of the copy. Without it, a safe copy holds
//! no big map, and refuses every access to one. The Michelson savepoints of
//! a handle back up its `/tez/tez_accounts` when they open, and each map it
//! loaded on the first write to it under each of them.
//!
//! `/tmp` is reserved under every handle: a raw access to a path under `/tmp`
//! lands under the prefix of the next safe copy. `/__savepoint` is reserved
//! too: it holds the backups of the savepoints of the handle.
//!
//! [`BlueprintKeyspaces`] is the handle of the stages before block production:
//! it holds `/base`, `/tez/world_state`, `/evm/world_state`,
//! `/common_world_state` and `/kernel`, loaded on the live host, and
//! [`BlueprintKeyspaces::into_base`] keeps only `/base` once the execution
//! loads a [`RuntimeKeyspaces`].

use std::collections::btree_map::Entry;
use std::collections::BTreeMap;
use std::fmt;

use tezos_smart_rollup_host::path::{concat, OwnedPath, PathError, RefPath};
use tezos_smart_rollup_host::runtime::RuntimeError;
#[cfg(feature = "irmin-compat")]
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_keyspace::{
    Key, KeySpace, KeySpaceError, KeySpaceLoader, KeySpaceLoaderError, Name,
};

use crate::raw_host::{prefixed_name, RawHost};
use crate::runtime::MockKernelHost;
use crate::snapshot::{LazySnapshot, Snapshot, SnapshotError};

/// The prefix a safe copy adds to the prefix of the handle it copies.
pub(crate) const TMP: &str = "/tmp";

/// [`TMP`] as a path.
pub const TMP_PATH: RefPath = RefPath::assert_from(TMP.as_bytes());

/// Key of the `/common_world_state` keyspace that marks an open safe copy:
/// [`RuntimeKeyspaces::start_safe`] writes it in the copy, and
/// [`RuntimeKeyspaces::promote_from`] drops it when it promotes the copy into
/// a handle that is not a copy.
const SAFE_COPY_KEY: Key = Key::from_static(b"/__safe_copy");

/// Marks the safe copy whose `/common_world_state` keyspace is
/// `common_world_state` as open. Errors when the write fails.
fn mark_open_copy(common_world_state: &mut impl KeySpace) -> Result<(), KeySpaceError> {
    common_world_state.set(&SAFE_COPY_KEY, b"")
}

/// Drops the mark of an open safe copy from `common_world_state`, if any.
fn unmark_open_copy(common_world_state: &mut impl KeySpace) {
    common_world_state.delete(&SAFE_COPY_KEY);
}

/// Whether `common_world_state` holds the mark of an open safe copy.
fn is_open_copy(common_world_state: &impl KeySpace) -> bool {
    common_world_state.contains(&SAFE_COPY_KEY)
}

/// Closes the safe copy that a dropped handle without prefix left open, such
/// as the copy of an aborted kernel run.
///
/// Drops the mark from the `/common_world_state` of the copy, which it loads
/// from `host`, and loads no other keyspace. The copy keeps its writes:
/// [`RuntimeKeyspaces::resume_safe`] then finds no copy, and the next
/// [`RuntimeKeyspaces::start_safe`] copies over them. A copy of that copy
/// keeps its own mark.
///
/// Errors with the loader's error, e.g. if that keyspace is already loaded.
pub fn close_left_copy<Host: KeySpaceLoader>(
    host: &mut Host,
) -> Result<(), KeySpaceLoaderError> {
    let name = prefixed_name(&TMP_PATH, &COMMON_WORLD_STATE_KEYSPACE_NAME)?;
    unmark_open_copy(&mut host.load_or_create(name)?);
    Ok(())
}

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

/// Loads big map `id` through `host`, from its keyspace as stored under the
/// prefix of `host`. It has no backup.
///
/// Errors with [`BigMapError::Loader`]: a name the loader cannot accept, or
/// a map already held elsewhere.
fn load_big_map<Host: KeySpaceLoader>(
    host: &mut RawHost<&mut Host>,
    id: &BigMapKeyspaceId,
) -> Result<BigMap<Host::KeySpace>, BigMapError> {
    Ok(BigMap::new(host.load_or_create(big_map_name(id)?)?))
}

/// Big maps by id.
type LoadedMaps<KS> = BTreeMap<BigMapKeyspaceId, KS>;

/// A big map a handle loaded, and the backups the Michelson savepoints of
/// the handle took of it: one per savepoint under which it was written.
struct BigMap<KS: KeySpace> {
    keyspace: KS,
    snapshot: LazySnapshot<KS>,
}

impl<KS: KeySpace> BigMap<KS> {
    /// `keyspace`, with no backup.
    fn new(keyspace: KS) -> Self {
        Self {
            keyspace,
            snapshot: LazySnapshot::new(),
        }
    }

    /// The keyspace, about to be written while `height` Michelson
    /// savepoints are open: backed up through `host`, the prefixed host of
    /// the handle, for the top one first, unless it was written under it
    /// already, see [`LazySnapshot::before_write`].
    ///
    /// Errors with the loader's error: nothing is backed up then.
    fn for_write(
        &mut self,
        host: &mut impl KeySpaceLoader<KeySpace = KS>,
        height: usize,
    ) -> Result<&mut KS, KeySpaceLoaderError> {
        self.snapshot.before_write(host, &self.keyspace, height)?;
        Ok(&mut self.keyspace)
    }
}

/// The big maps a handle loaded, by id.
///
/// A handle loads a map on first access, from the keyspace stored under its
/// prefix, and holds it until it is closed.
///
/// The maps a handle loaded play no part in a safe copy of it:
/// [`Self::copy_to`] copies every map stored under the prefix of the handle,
/// loaded or not, and the copy starts with no map loaded.
///
/// The Michelson savepoints of the handle back up each map it writes, see
/// [`BigMap`].
struct BigMaps<Host: KeySpaceLoader> {
    /// The maps the handle loaded.
    loaded: LoadedMaps<BigMap<Host::KeySpace>>,
}

impl<Host: KeySpaceLoader> BigMaps<Host> {
    /// The big maps of a handle that loaded none.
    fn new() -> Self {
        Self {
            loaded: BTreeMap::new(),
        }
    }

    /// Big map `id`, loaded on first access through `host`, the host of the
    /// handle, as stored under its prefix. It has no backup then: the handle
    /// has not written it under any of its savepoints open, so each restores
    /// what it holds now.
    ///
    /// Errors with [`BigMapError::Loader`], or with
    /// [`BigMapError::UnsupportedInSafeCopy`] if `host` has a prefix without
    /// the `irmin-compat` feature: a safe copy then holds no big map, see
    /// [`Self::check_host`]. Nothing is loaded then.
    fn get_or_load(
        &mut self,
        host: &mut RawHost<&mut Host>,
        id: &BigMapKeyspaceId,
    ) -> Result<&mut BigMap<Host::KeySpace>, BigMapError> {
        Self::check_host(host)?;
        match self.loaded.entry(*id) {
            Entry::Occupied(entry) => Ok(entry.into_mut()),
            Entry::Vacant(entry) => Ok(entry.insert(load_big_map(host, id)?)),
        }
    }

    /// Loads through `host` each map in `copy`, the maps a safe copy of the
    /// handle loaded, that the handle does not hold yet. The handle keeps
    /// the maps loaded.
    ///
    /// The handle has `height` savepoints open: each map the copy loaded is
    /// backed up for the top one first, see [`BigMap::for_write`], so
    /// that the savepoints restore what it held when they opened.
    ///
    /// Errors with [`BigMapError::Loader`] if a map cannot be loaded: the
    /// handle loads no map. Errors with it too if a map cannot be backed up:
    /// the handle keeps the maps loaded and the backups taken, which its
    /// savepoints release. A backup taken holds what its map holds.
    fn load_missing(
        &mut self,
        copy: &LoadedMaps<Host::KeySpace>,
        host: &mut RawHost<&mut Host>,
        height: usize,
    ) -> Result<(), BigMapError> {
        // A failed load leaves the handle as it was: the maps loaded so far
        // are dropped, and none has a backup yet.
        let mut missing = LoadedMaps::new();
        for id in copy.keys() {
            if !self.loaded.contains_key(id) {
                missing.insert(*id, load_big_map(host, id)?);
            }
        }
        // Held by the handle before any is backed up: a failed backup leaves
        // no backup in storage that its savepoints do not release.
        self.loaded.append(&mut missing);
        let promoted = self
            .loaded
            .iter_mut()
            .filter(|(id, _)| copy.contains_key(*id));
        for (_, big_map) in promoted {
            big_map.for_write(host, height)?;
        }
        Ok(())
    }

    /// Overwrites big map `to` with a copy of big map `from`. No-op if they
    /// are the same map. `to` is first backed up for the top of the `height`
    /// open savepoints, see [`BigMap::for_write`].
    ///
    /// Errors with [`BigMapError::Loader`] if a map cannot be loaded or `to`
    /// cannot be backed up, and with [`BigMapError::UnsupportedInSafeCopy`]
    /// as [`Self::get_or_load`], writing nothing.
    fn copy(
        &mut self,
        host: &mut RawHost<&mut Host>,
        height: usize,
        from: &BigMapKeyspaceId,
        to: &BigMapKeyspaceId,
    ) -> Result<(), BigMapError> {
        if from == to {
            return Ok(());
        }
        self.get_or_load(host, from)?;
        // Taken out of `loaded`, to borrow `from` alongside it.
        let mut target = match self.loaded.remove(to) {
            Some(target) => target,
            None => load_big_map(host, to)?,
        };
        let copied = target.for_write(host, height).map(|keyspace| {
            // `from` is loaded above.
            if let Some(source) = self.loaded.get(from) {
                keyspace.copy_from(&source.keyspace);
            }
        });
        self.loaded.insert(*to, target);
        Ok(copied?)
    }

    /// Releases the savepoints of the maps the handle loaded, and clears the
    /// maps.
    fn clear(mut self) {
        for big_map in self.loaded.values_mut() {
            big_map.snapshot.commit();
            big_map.keyspace.clear();
        }
    }

    /// The maps the handle loaded. Their snapshots are dropped: no savepoint
    /// may be open.
    fn into_loaded(self) -> LoadedMaps<Host::KeySpace> {
        self.loaded
            .into_iter()
            .map(|(id, big_map)| (id, big_map.keyspace))
            .collect()
    }
}

/// The big maps of a handle as one durable tree, `/tez/big_maps` under its
/// prefix, which a safe copy copies and promotes whole. Compiled only with
/// the `irmin-compat` feature.
///
/// The durable storage is then Irmin's, where a keyspace is stored at the
/// durable path of its name. No other code of the big maps reaches the
/// durable storage: without the feature, the `impl` below stands for this
/// one, reaches none, and refuses the big maps of a safe copy.
#[cfg(feature = "irmin-compat")]
impl<Host: KeySpaceLoader> BigMaps<Host> {
    /// The hash of `/tez/big_maps` while it does not exist.
    const NO_HASH: [u8; 32] = [0; 32];

    /// The durable path of the big maps under `prefix`, if any: the tree
    /// `/tez/big_maps` of the handle with that prefix, in which each map has
    /// its keyspace.
    ///
    /// Errors with the [`PathError`] of the concatenation if it exceeds the
    /// path size limit.
    fn root(prefix: Option<&OwnedPath>) -> Result<OwnedPath, PathError> {
        match prefix {
            None => Ok(OwnedPath::from(BIG_MAPS_ROOT_PATH)),
            Some(prefix) => concat(prefix, &BIG_MAPS_ROOT_PATH),
        }
    }

    /// Accepts `host`, the host of a handle, with or without a prefix: a safe
    /// copy holds every big map of the handle it copies, see
    /// [`Self::copy_to`].
    fn check_host(_host: &RawHost<&mut Host>) -> Result<(), BigMapError> {
        Ok(())
    }

    /// Copies the big maps of the handle under `to`, the prefix of a safe
    /// copy of it: the whole tree `/tez/big_maps` under the prefix of
    /// `host`, the host of the handle, in one durable copy, whatever maps
    /// the handle loaded, over the one an earlier copy left there. If the
    /// handle stores no map, deletes the one an earlier copy left instead.
    ///
    /// Errors with [`SafeCopyError::Path`] if a big maps root exceeds the
    /// path size limit, or with [`SafeCopyError::Storage`] with the error of
    /// the durable storage: nothing is copied.
    fn copy_to(
        &self,
        host: &mut RawHost<&mut Host>,
        to: &OwnedPath,
    ) -> Result<(), SafeCopyError>
    where
        Host: StorageV1,
    {
        let from = Self::root(host.prefix.as_ref())?;
        let to = Self::root(Some(to))?;
        if host.host.store_has(&from)?.is_none() {
            return Ok(delete_if_present(host.host, &to)?);
        }
        host.host.store_copy(&from, &to)?;
        Ok(())
    }

    /// Moves the big maps stored under `from`, the prefix of a safe copy,
    /// over those of the handle: the whole tree `/tez/big_maps`, in one
    /// durable move to the prefix of `host`, the host of the handle,
    /// whatever maps the copy loaded. The copy holds every big map, see
    /// [`Self::copy_to`]: the handle then holds the big maps as the copy
    /// left them, even those that a copy resumed by
    /// [`RuntimeKeyspaces::resume_safe`] wrote before and has not loaded
    /// since. If no map is stored under `from`, none is left to the handle.
    ///
    /// Errors with [`SafeCopyError::Path`] if a big maps root exceeds the
    /// path size limit, or with [`SafeCopyError::Storage`] with the error of
    /// the durable storage: nothing is moved.
    fn move_from(
        &self,
        host: &mut RawHost<&mut Host>,
        from: &OwnedPath,
    ) -> Result<(), SafeCopyError>
    where
        Host: StorageV1,
    {
        let from = Self::root(Some(from))?;
        let to = Self::root(host.prefix.as_ref())?;
        if host.host.store_has(&from)?.is_none() {
            return Ok(delete_if_present(host.host, &to)?);
        }
        host.host.store_move(&from, &to)?;
        Ok(())
    }

    /// Deletes the big maps stored under the prefix of `host`, the host of a
    /// safe copy: the whole tree `/tez/big_maps` under it, if any.
    ///
    /// Errors with [`SafeCopyError::Path`] if the big maps root exceeds the
    /// path size limit, or with [`SafeCopyError::Storage`] with the error of
    /// the durable storage.
    fn drop_tree(host: &mut RawHost<&mut Host>) -> Result<(), SafeCopyError>
    where
        Host: StorageV1,
    {
        let root = Self::root(host.prefix.as_ref())?;
        Ok(delete_if_present(host.host, &root)?)
    }

    /// The durable hash of the big maps stored under the prefix of `host`,
    /// the host of a handle: the hash of the whole tree `/tez/big_maps`, or
    /// [`Self::NO_HASH`] while it does not exist.
    ///
    /// Errors with [`RuntimeError::PathNotFound`] if the root exceeds the
    /// path size limit, or with the error of the durable storage.
    fn hash(host: &RawHost<&mut Host>) -> Result<Option<[u8; 32]>, RuntimeError>
    where
        Host: StorageV1,
    {
        let root =
            Self::root(host.prefix.as_ref()).map_err(|_| RuntimeError::PathNotFound)?;
        let hash = match host.host.store_has(&root)? {
            None => Self::NO_HASH,
            Some(_) => host.host.store_get_hash(&root)?,
        };
        Ok(Some(hash))
    }
}

/// The big maps of a handle without the `irmin-compat` feature, in place of
/// the `impl` above.
///
/// The durable storage is then NDS, where a keyspace is not stored at the
/// durable path of its name: no durable tree holds the big maps, so a safe
/// copy holds none, and refuses every access to one, see
/// [`Self::check_host`]. Nothing here reaches the durable storage.
#[cfg(not(feature = "irmin-compat"))]
impl<Host: KeySpaceLoader> BigMaps<Host> {
    /// Refuses `host` if it is the host of a safe copy, the one with a
    /// prefix: a safe copy holds no big map.
    ///
    /// Errors with [`BigMapError::UnsupportedInSafeCopy`] then.
    fn check_host(host: &RawHost<&mut Host>) -> Result<(), BigMapError> {
        if host.prefix.is_some() {
            return Err(BigMapError::UnsupportedInSafeCopy);
        }
        Ok(())
    }

    /// Copies nothing: a safe copy holds no big map.
    fn copy_to(
        &self,
        _host: &mut RawHost<&mut Host>,
        _to: &OwnedPath,
    ) -> Result<(), SafeCopyError> {
        Ok(())
    }

    /// Moves nothing: a safe copy holds no big map.
    fn move_from(
        &self,
        _host: &mut RawHost<&mut Host>,
        _from: &OwnedPath,
    ) -> Result<(), SafeCopyError> {
        Ok(())
    }

    /// Deletes nothing: a safe copy holds no big map.
    fn drop_tree(_host: &mut RawHost<&mut Host>) -> Result<(), SafeCopyError> {
        Ok(())
    }

    /// No hash: no durable tree holds the big maps.
    fn hash(_host: &RawHost<&mut Host>) -> Result<Option<[u8; 32]>, RuntimeError> {
        Ok(None)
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
    big_maps: BigMaps<Host>,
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
    /// access, as stored under the prefix of the handle. In a safe copy, it
    /// starts with what the handle it copies held for that map when the copy
    /// started, see [`Self::start_safe`].
    ///
    /// Errors with [`BigMapError::Loader`]: a name the loader cannot accept,
    /// or a keyspace already held elsewhere. Errors with
    /// [`BigMapError::UnsupportedInSafeCopy`] in a safe copy without the
    /// `irmin-compat` feature: the copy holds no big map. Nothing is loaded
    /// then.
    pub fn big_map(
        &mut self,
        id: &BigMapKeyspaceId,
    ) -> Result<&Host::KeySpace, BigMapError> {
        let big_map = self.big_maps.get_or_load(&mut self.host, id)?;
        Ok(&big_map.keyspace)
    }

    /// The keyspace of big map `id`, for the writers. See [`Self::big_map`].
    /// While Michelson savepoints are open, it is backed up for the top one
    /// on the first call under it, see [`BigMap::for_write`]: a
    /// savepoint copies only the maps written under it.
    ///
    /// Errors as [`Self::big_map`], and with [`BigMapError::Loader`] if the
    /// backup cannot be loaded: the map stays loaded, with no backup.
    pub fn big_map_mut(
        &mut self,
        id: &BigMapKeyspaceId,
    ) -> Result<&mut Host::KeySpace, BigMapError> {
        let height = self.michelson_savepoints();
        let big_map = self.big_maps.get_or_load(&mut self.host, id)?;
        Ok(big_map.for_write(&mut self.host, height)?)
    }

    /// Overwrites big map `to` with a copy of big map `from`. No-op if they
    /// are the same map. `to` is backed up as by [`Self::big_map_mut`], so
    /// the open Michelson savepoints roll the copy back.
    ///
    /// Errors as [`Self::big_map_mut`], writing nothing.
    pub fn big_map_copy(
        &mut self,
        from: &BigMapKeyspaceId,
        to: &BigMapKeyspaceId,
    ) -> Result<(), BigMapError> {
        let height = self.michelson_savepoints();
        self.big_maps.copy(&mut self.host, height, from, to)
    }

    /// Releases every Michelson savepoint: deletes the backups the snapshots
    /// of `/tez/tez_accounts` and of the big maps loaded still hold, keeping
    /// the live writes. The next backups start the stacks again at index 0.
    ///
    /// Reserved for the Michelson journal, as [`Self::michelson_savepoint`].
    pub fn michelson_release_all(&mut self) {
        self.tez_accounts_snapshot.commit();
        for big_map in self.big_maps.loaded.values_mut() {
            big_map.snapshot.commit();
        }
    }

    /// The number of Michelson savepoints open: the snapshot of
    /// `/tez/tez_accounts` holds one backup per savepoint open.
    pub fn michelson_savepoints(&self) -> usize {
        self.tez_accounts_snapshot.len()
    }

    /// Opens a Michelson savepoint: backs up `/tez/tez_accounts`. A big map
    /// is backed up later, on the first write to it while the savepoint is
    /// the top one, see [`Self::big_map_mut`]. The backups are loaded under
    /// the prefix of the handle, so those of a safe copy are deleted with the
    /// copy.
    ///
    /// Fails with a [`KeySpaceLoaderError`], and opens no savepoint, when the
    /// host cannot load a backup keyspace, e.g. when its name exceeds the
    /// keyspace name size limit.
    ///
    /// Reserved for the Michelson journal, like the other functions that open,
    /// release or roll back the Michelson savepoints: the journal counts the
    /// savepoints open across the handles it drives, and derives its
    /// checkpoint indices and frame watermarks from that count. A savepoint
    /// opened, released or rolled back here by anything else leaves the count
    /// wrong.
    // TODO: L2-2253
    // Keep the count with the snapshot, so that nothing has to be in sync.
    pub fn michelson_savepoint(&mut self) -> Result<(), KeySpaceLoaderError> {
        self.tez_accounts_snapshot
            .savepoint(&mut self.host, &self.keyspaces.tez_accounts)
    }

    /// Releases the Michelson savepoints above the `height` oldest, keeping
    /// the live writes. A big map written under a released savepoint only
    /// keeps its backup for the new top one, see
    /// [`LazySnapshot::release_to`].
    ///
    /// Fails with [`SnapshotError::ReleaseAboveHeight`], and releases
    /// nothing, when fewer than `height` savepoints are open.
    ///
    /// Reserved for the Michelson journal, as [`Self::michelson_savepoint`].
    pub fn michelson_release_to(&mut self, height: usize) -> Result<(), SnapshotError> {
        self.tez_accounts_snapshot.release_to(height)?;
        for big_map in self.big_maps.loaded.values_mut() {
            big_map.snapshot.release_to(height);
        }
        Ok(())
    }

    /// Restores `/tez/tez_accounts` and the big maps written under the top
    /// Michelson savepoint to what they held when it opened, and releases
    /// it. A big map not written under it has no backup, and is left as is.
    ///
    /// Fails with [`SnapshotError::NoSavepoint`], and leaves the keyspaces
    /// unchanged, when no savepoint is open.
    ///
    /// Reserved for the Michelson journal, as [`Self::michelson_savepoint`].
    pub fn michelson_rollback(&mut self) -> Result<(), SnapshotError> {
        let height = self.michelson_savepoints();
        self.tez_accounts_snapshot
            .rollback(&mut self.keyspaces.tez_accounts)?;
        for big_map in self.big_maps.loaded.values_mut() {
            big_map.snapshot.rollback(&mut big_map.keyspace, height);
        }
        Ok(())
    }

    /// Restores `/tez/tez_accounts` and the big maps written under the top
    /// Michelson savepoint to what they held when it opened, keeping it for
    /// a later restore. See [`Self::michelson_rollback`].
    ///
    /// Fails with [`SnapshotError::NoSavepoint`], and leaves the keyspaces
    /// unchanged, when no savepoint is open.
    ///
    /// Reserved for the Michelson journal, as [`Self::michelson_savepoint`].
    pub fn michelson_restore_top(&mut self) -> Result<(), SnapshotError> {
        let height = self.michelson_savepoints();
        self.tez_accounts_snapshot
            .restore_top(&mut self.keyspaces.tez_accounts)?;
        for big_map in self.big_maps.loaded.values_mut() {
            big_map.snapshot.restore_top(&mut big_map.keyspace, height);
        }
        Ok(())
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
    /// Errors with the [`PathError`] of the concatenation if it exceeds the
    /// path size limit.
    fn copy_prefix(&self) -> Result<OwnedPath, PathError> {
        match &self.host.prefix {
            None => Ok(OwnedPath::from(TMP_PATH)),
            Some(prefix) => concat(&TMP_PATH, prefix),
        }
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
    /// loaded no big map.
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
            big_maps: BigMaps::new(),
            tez_accounts_snapshot: Snapshot::new(),
        }
    }

    /// Errors with [`SafeCopyError::SavepointsOpen`] if a Michelson
    /// savepoint is open.
    fn check_no_savepoint(&self) -> Result<(), SafeCopyError> {
        match self.tez_accounts_snapshot.len() {
            0 => Ok(()),
            open => Err(SafeCopyError::SavepointsOpen(open)),
        }
    }

    /// The keyspaces of a safe copy and the big maps it loaded, ending its
    /// borrow of the handle it copies, for [`Self::promote_from`].
    ///
    /// Errors with [`SafeCopyError::SavepointsOpen`] if a Michelson savepoint
    /// is open: the copy is dropped with its savepoints.
    pub fn into_keyspaces(self) -> Result<CopyKeyspaces<Host::KeySpace>, SafeCopyError> {
        self.check_no_savepoint()?;
        Ok(CopyKeyspaces {
            keyspaces: self.keyspaces,
            big_maps: self.big_maps.into_loaded(),
        })
    }
}

/// The host of a [`RuntimeKeyspaces`] that reaches the tree of its big maps,
/// `/tez/big_maps`, in the durable storage, with the `irmin-compat` feature.
///
/// With the feature, a safe copy copies this tree when it starts, moves it
/// back when it is promoted and deletes it when it is reverted, and
/// [`RuntimeKeyspaces::big_maps_hash`] reads its hash: the host is a
/// [`KeySpaceLoader`] and a [`StorageV1`]. Without the feature, no durable
/// tree holds the big maps: the host is any [`KeySpaceLoader`].
#[cfg(feature = "irmin-compat")]
pub trait BigMapsTreeHost: KeySpaceLoader + StorageV1 {}

#[cfg(feature = "irmin-compat")]
impl<Host: KeySpaceLoader + StorageV1> BigMapsTreeHost for Host {}

/// The host of a [`RuntimeKeyspaces`] that reaches the tree of its big maps,
/// `/tez/big_maps`, in the durable storage, with the `irmin-compat` feature.
/// Without the feature, no durable tree holds the big maps: the host is any
/// [`KeySpaceLoader`].
#[cfg(not(feature = "irmin-compat"))]
pub trait BigMapsTreeHost: KeySpaceLoader {}

#[cfg(not(feature = "irmin-compat"))]
impl<Host: KeySpaceLoader> BigMapsTreeHost for Host {}

impl<Host: BigMapsTreeHost> RuntimeKeyspaces<'_, Host> {
    /// A safe copy of `self`, with no side effect on what it holds: loads the
    /// keyspaces under `/tmp` and `self`'s prefix, copies `self`'s big maps
    /// and keyspaces into them over what an earlier copy left there, then
    /// marks the copy as open in its `/common_world_state`. The copy has no
    /// Michelson savepoint open, and `self`'s cannot be reached until the copy
    /// is gone.
    ///
    /// The big maps are copied all at once, loaded or not, see
    /// [`BigMaps::copy_to`]. `self` keeps the maps it loaded, and the copy
    /// loads a map on first access, as stored under its prefix. Without the
    /// `irmin-compat` feature, no big map is copied, and the copy refuses
    /// every access to a big map, see [`Self::big_map`].
    ///
    /// With `irmin-compat`, the `/tez/big_maps` of the copy hashes as the one
    /// of `self` once the copy is promoted.
    ///
    /// The copy must be closed by [`Self::into_keyspaces`] and
    /// [`Self::promote_from`], once its savepoints are released through the
    /// journal, or by [`Self::revert_safe`].
    ///
    /// Errors with [`SafeCopyError::Path`] if a path of the copy exceeds the
    /// path size limit, or with [`SafeCopyError::Loader`], writing nothing,
    /// or, with `irmin-compat`, with [`SafeCopyError::Storage`] if the copy
    /// of the big maps fails: no keyspace is copied then. Errors with
    /// [`SafeCopyError::KeySpace`] if the mark cannot be written.
    pub fn start_safe(&mut self) -> Result<RuntimeKeyspaces<'_, Host>, SafeCopyError> {
        let (mut keyspaces, prefix) = self.load_copy()?;
        self.big_maps.copy_to(&mut self.host, &prefix)?;
        keyspaces.zip_mut(&mut self.keyspaces, |copy, keyspace| {
            copy.copy_from(keyspace)
        });
        mark_open_copy(&mut keyspaces.common_world_state)?;
        Ok(self.copy_over(keyspaces, prefix))
    }

    /// The safe copy of `self` that a dropped handle left, e.g. on a kernel
    /// reboot, without deleting or copying anything: its keyspaces and its
    /// big maps are kept as stored under its prefix. Closed as the copy of
    /// [`Self::start_safe`] is.
    ///
    /// Errors with [`SafeCopyError::NoCopy`] if the `/common_world_state` of
    /// the copy holds no mark of an open copy: no copy was started, or it was
    /// closed. Promoting its empty keyspaces would clear `self`'s. Errors with
    /// [`SafeCopyError::ResumedUnderSavepoints`] if a Michelson savepoint is
    /// open on `self`: the copy has not loaded the big maps it wrote before
    /// it was resumed, so that promoting it could not back them up for the
    /// savepoints of `self`. Errors with [`SafeCopyError::Path`] if the
    /// prefix of the copy exceeds the path size limit, or with
    /// [`SafeCopyError::Loader`].
    pub fn resume_safe(&mut self) -> Result<RuntimeKeyspaces<'_, Host>, SafeCopyError> {
        match self.michelson_savepoints() {
            0 => (),
            open => return Err(SafeCopyError::ResumedUnderSavepoints(open)),
        }
        let (keyspaces, prefix) = self.load_copy()?;
        if !is_open_copy(&keyspaces.common_world_state) {
            return Err(SafeCopyError::NoCopy);
        }
        Ok(self.copy_over(keyspaces, prefix))
    }

    /// Promotes a safe copy of `self`: moves the copy's big maps and
    /// keyspaces over `self`'s. A Michelson savepoint open on `self` still
    /// rolls back to what `self` held when it opened, the promoted big maps
    /// included. The mark of an open copy moves with the keyspaces when
    /// `self` is a copy, which stays open, and is dropped when it is not.
    ///
    /// The big maps are moved all at once, loaded or not, see
    /// [`BigMaps::move_from`]: `self` then holds the big maps as the copy left
    /// them. It first loads the maps the copy loaded, backs each up for its
    /// top savepoint, see [`BigMaps::load_missing`], and keeps them. Without
    /// the `irmin-compat` feature, the copy holds no big map and none is
    /// moved.
    ///
    /// `keyspaces` can come from a copy of a copy of `self`: the copies
    /// between them must be closed by [`Self::revert_safe`] first, else their
    /// keyspaces, mark included, stay as they are.
    ///
    /// Errors with [`SafeCopyError::Path`] if the copy prefix or a big maps
    /// root exceeds the path size limit. Nothing is moved in that case.
    /// Errors with [`SafeCopyError::BigMap`] if a map of `self` cannot be
    /// loaded or backed up, or, with `irmin-compat`, with
    /// [`SafeCopyError::Storage`] if the move of the big maps fails: nothing
    /// is moved then.
    pub fn promote_from(
        &mut self,
        keyspaces: CopyKeyspaces<Host::KeySpace>,
    ) -> Result<(), SafeCopyError> {
        let prefix = self.copy_prefix()?;

        let CopyKeyspaces {
            mut keyspaces,
            big_maps,
        } = keyspaces;
        let height = self.michelson_savepoints();
        self.big_maps
            .load_missing(&big_maps, &mut self.host, height)?;
        drop(big_maps);
        self.big_maps.move_from(&mut self.host, &prefix)?;
        if self.host.prefix.is_none() {
            unmark_open_copy(&mut keyspaces.common_world_state);
        }
        self.keyspaces
            .zip_mut(&mut keyspaces, |keyspace, copy| keyspace.move_from(copy));
        Ok(())
    }

    /// Releases the Michelson savepoints still open, clears the keyspaces of
    /// a safe copy and the big maps it loaded, then deletes its big maps, see
    /// [`BigMaps::drop_tree`].
    ///
    /// The release bypasses the Michelson journal: the caller must drop or
    /// reset the journal that counts these savepoints.
    ///
    /// Errors with [`SafeCopyError::NotACopy`] if `self` has no prefix: the
    /// handle is dropped and nothing is released, cleared or deleted. With
    /// `irmin-compat`, errors with [`SafeCopyError::Path`] or
    /// [`SafeCopyError::Storage`] if the deletion fails.
    pub fn revert_safe(mut self) -> Result<(), SafeCopyError> {
        if self.host.prefix.is_none() {
            return Err(SafeCopyError::NotACopy);
        }
        self.tez_accounts_snapshot.commit();
        self.keyspaces.for_each_mut(|copy| copy.clear());
        self.big_maps.clear();
        BigMaps::drop_tree(&mut self.host)?;
        Ok(())
    }

    /// The durable hash of the `/tez/big_maps` of `self`, the tree under its
    /// prefix in which each of its big maps has its keyspace, or 32 zero
    /// bytes while it does not exist, see [`BigMaps::hash`].
    ///
    /// `None` without the `irmin-compat` feature: no durable tree holds the
    /// big maps then, and the durable storage is not read.
    ///
    /// Errors with the error of the durable storage.
    pub fn big_maps_hash(&self) -> Result<Option<[u8; 32]>, RuntimeError> {
        BigMaps::hash(&self.host)
    }
}

/// Why a big map cannot be loaded.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum BigMapError {
    #[error("big map keyspace loader error: {0}")]
    Loader(#[from] KeySpaceLoaderError),
    /// Without the `irmin-compat` feature, a safe copy holds no big map.
    #[error("big maps are not supported in a safe copy without irmin-compat")]
    UnsupportedInSafeCopy,
}

/// Why a safe copy cannot be started, resumed, promoted or reverted.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum SafeCopyError {
    #[error("safe copy keyspace loader error: {0}")]
    Loader(#[from] KeySpaceLoaderError),
    #[error("safe copy big map error: {0}")]
    BigMap(#[from] BigMapError),
    /// The durable storage failed on the tree of the big maps of the copy,
    /// the only durable access of a safe copy, with `irmin-compat` only.
    #[cfg(feature = "irmin-compat")]
    #[error("safe copy storage error: {0}")]
    Storage(#[from] RuntimeError),
    /// A path of the safe copy exceeds the path size limit.
    #[error("safe copy path error: {0}")]
    Path(#[from] PathError),
    #[error("safe copy keyspace error: {0}")]
    KeySpace(#[from] KeySpaceError),
    #[error("safe copy promoted with {0} savepoints open")]
    SavepointsOpen(usize),
    #[error("safe copy resumed by a handle with {0} savepoints open")]
    ResumedUnderSavepoints(usize),
    #[error("reverted handle is not a safe copy")]
    NotACopy,
    #[error("no safe copy to resume")]
    NoCopy,
}

/// Deletes `path` from `host`, if present.
#[cfg(feature = "irmin-compat")]
fn delete_if_present(
    host: &mut impl StorageV1,
    path: &OwnedPath,
) -> Result<(), RuntimeError> {
    if host.store_has(path)?.is_none() {
        return Ok(());
    }
    host.store_delete(path)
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
/// open, and calls [`Self::into_base`] or [`Self::into_base_and_kernel`]
/// before it loads a [`RuntimeKeyspaces`] on the same host, which holds the
/// world states again.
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

    /// Keeps `/base` and `/kernel` and drops the world states, so that a
    /// [`RuntimeKeyspaces::init`] on the same host can load them again.
    pub fn into_base_and_kernel(self) -> (KS, KS) {
        (self.base, self.kernel)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[cfg(feature = "irmin-compat")]
    use tezos_smart_rollup_core::STORE_HASH_SIZE;
    use tezos_smart_rollup_host::storage::StorageV1;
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
        bk.base_mut().set(&PROBE, b"live").unwrap();
        assert_eq!(
            host.store_read_all(&RefPath::assert_from(b"/base/probe"))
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
        assert_eq!(rk.michelson_savepoints(), 0);
        assert_eq!(rk.michelson_release_to(0), Ok(()));
        assert_eq!(
            rk.michelson_release_to(1),
            Err(SnapshotError::ReleaseAboveHeight { height: 1, len: 0 })
        );
        assert_eq!(rk.michelson_rollback(), Err(SnapshotError::NoSavepoint));
        assert_eq!(rk.michelson_restore_top(), Err(SnapshotError::NoSavepoint));
    }

    #[test]
    fn tez_accounts_snapshot_restores_and_commit_keeps_the_writes() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"v0").unwrap();
        rk.michelson_savepoint().unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"v1").unwrap();
        rk.michelson_restore_top().unwrap();
        assert_eq!(rk.tez_accounts().get(&PROBE).as_deref(), Some(&b"v0"[..]));

        rk.tez_accounts_mut().set(&PROBE, b"v2").unwrap();
        rk.michelson_savepoint().unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"v3").unwrap();
        rk.michelson_rollback().unwrap();
        assert_eq!(rk.tez_accounts().get(&PROBE).as_deref(), Some(&b"v2"[..]));
        assert_eq!(rk.michelson_savepoints(), 1);

        rk.tez_accounts_mut().set(&PROBE, b"v4").unwrap();
        rk.michelson_release_all();
        assert_eq!(rk.tez_accounts().get(&PROBE).as_deref(), Some(&b"v4"[..]));
        assert_eq!(rk.michelson_savepoints(), 0);
        // Releasing every savepoint dropped the backup still held.
        let backup = RefPath::assert_from(b"/__savepoint/0/tez/tez_accounts/probe");
        assert!(rk.host().host.store_has(&backup).unwrap().is_none());
        // And the stack starts again at index 0.
        rk.michelson_savepoint().unwrap();
        assert_eq!(rk.host().host.store_read_all(&backup).unwrap(), b"v4");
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
            outer.revert_safe().unwrap();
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
        // Not under a savepoint of the handle: promoting the copy could not
        // back up the big maps it wrote before it was resumed.
        rk.michelson_savepoint().unwrap();
        assert_eq!(
            rk.resume_safe().err(),
            Some(SafeCopyError::ResumedUnderSavepoints(1))
        );
        rk.michelson_release_all();
        let copy = rk.resume_safe().unwrap();
        assert_eq!(names(&copy), TMP_NAMES);
        assert_eq!(get_probes(&copy), all(b"after"));
        let keyspaces = copy.into_keyspaces().unwrap();
        rk.promote_from(keyspaces).unwrap();
        assert_eq!(get_probes(&rk), all(b"after"));
        assert_eq!(rk.host().host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn close_left_copy_closes_the_copy_of_a_dropped_handle() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            set_probes(&mut copy, b"after");
        }
        close_left_copy(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(rk.resume_safe().err(), Some(SafeCopyError::NoCopy));
        let copy = rk.start_safe().unwrap();
        assert_eq!(get_probes(&copy), all(b"before"));
    }

    #[test]
    fn resume_safe_reopens_a_copy_that_holds_no_key() {
        let mut host = MockKernelHost::default();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let copy = rk.start_safe().unwrap();
            assert_eq!(get_probes(&copy), NONE);
        }
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let copy = rk.resume_safe().unwrap();
        assert_eq!(names(&copy), TMP_NAMES);
    }

    #[test]
    fn the_mark_of_an_open_copy_stays_out_of_the_live_keyspaces() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut outer = rk.start_safe().unwrap();
        let inner = outer.start_safe().unwrap();
        let keyspaces = inner.into_keyspaces().unwrap();
        outer.promote_from(keyspaces).unwrap();
        assert!(is_open_copy(outer.common_world_state()));
        let keyspaces = outer.into_keyspaces().unwrap();
        rk.promote_from(keyspaces).unwrap();
        assert!(!is_open_copy(rk.common_world_state()));
    }

    /// A raw path outside the keyspaces.
    const RAW: RefPath = RefPath::assert_from(b"/raw");

    /// A key that only a copy holds, e.g. a trace of an interrupted block.
    const STALE: Key = Key::from_static(b"/trace/call_trace/0");

    // Without `irmin-compat`, the copies are not asked for a big map.
    #[cfg_attr(not(feature = "irmin-compat"), allow(unused_mut))]
    #[test]
    fn start_safe_replaces_what_a_dropped_copy_left_and_resume_safe_keeps_it() {
        let mut host = seeded_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            set_probes(&mut copy, b"left");
            copy.common_world_state_mut().set(&STALE, b"left").unwrap();
            #[cfg(feature = "irmin-compat")]
            copy.big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"left")
                .unwrap();
        }
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.resume_safe().unwrap();
            assert_eq!(get_probes(&copy), all(b"left"));
            #[cfg(feature = "irmin-compat")]
            assert_eq!(
                copy.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"left"[..])
            );
        }
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        assert_eq!(get_probes(&copy), all(b"before"));
        assert_eq!(copy.common_world_state().get(&STALE), None);
        #[cfg(feature = "irmin-compat")]
        assert_eq!(copy.big_map(&map(0)).unwrap().get(&PROBE), None);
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
            assert_eq!(rk.host().host.store_read_all(&leftover).unwrap(), b"left");
        }
        assert_eq!(held.get(&PROBE), None);
        drop(held);
        assert_eq!(probes_in(&mut host, TMP_NAMES), NONE);
    }

    /// The raw accesses of a copy go under its prefix, and stay there when it
    /// closes: only its keyspaces are promoted or dropped.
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
            assert_eq!(
                outer.host().host.store_read_all(&tmp_tmp_raw).unwrap(),
                b"inner"
            );
            assert_eq!(outer.host().store_read_all(&RAW).unwrap(), b"outer");
            let keyspaces = outer.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
            assert_eq!(get_probes(&rk), all(b"outer"));
        }
        assert_eq!(host.store_read_all(&RAW).unwrap(), b"live");
        assert_eq!(host.store_read_all(&tmp_raw).unwrap(), b"outer");
    }

    #[test]
    fn a_savepoint_of_the_parent_is_usable_again_after_promote() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.michelson_savepoint().unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"outer").unwrap();
        let mut copy = rk.start_safe().unwrap();
        assert_eq!(copy.michelson_savepoints(), 0);
        assert_eq!(copy.michelson_rollback(), Err(SnapshotError::NoSavepoint));
        assert_eq!(
            copy.michelson_release_to(1),
            Err(SnapshotError::ReleaseAboveHeight { height: 1, len: 0 })
        );
        copy.tez_accounts_mut().set(&PROBE, b"inner").unwrap();
        let keyspaces = copy.into_keyspaces().unwrap();
        rk.promote_from(keyspaces).unwrap();

        assert_eq!(rk.michelson_savepoints(), 1);
        rk.michelson_rollback().unwrap();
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
        copy.michelson_savepoint().unwrap();
        assert_eq!(copy.host().host.store_read_all(&backup).unwrap(), b"before");
        assert_eq!(
            copy.host()
                .host
                .store_has(&RefPath::assert_from(b"/__savepoint"))
                .unwrap(),
            None
        );
        copy.tez_accounts_mut().set(&PROBE, b"after").unwrap();
        copy.michelson_release_to(0).unwrap();
        let keyspaces = copy.into_keyspaces().unwrap();
        rk.promote_from(keyspaces).unwrap();
        assert_eq!(rk.host().host.store_has(&backup).unwrap(), None);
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
        nested.michelson_savepoint().unwrap();
        assert_eq!(
            nested.host().host.store_read_all(&backup).unwrap(),
            b"before"
        );
        nested.michelson_release_to(0).unwrap();
        assert_eq!(nested.host().host.store_has(&backup).unwrap(), None);
    }

    #[test]
    fn promoting_a_copy_with_a_savepoint_open_fails() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        copy.michelson_savepoint().unwrap();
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
            copy.michelson_savepoint().unwrap();
            copy.tez_accounts_mut().set(&PROBE, b"inside").unwrap();
            copy.michelson_savepoint().unwrap();
            assert_eq!(copy.michelson_savepoints(), 2);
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

    #[cfg(feature = "irmin-compat")]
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

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn a_copy_starts_a_big_map_from_the_live_state_and_promotes_it() {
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

    #[cfg(feature = "irmin-compat")]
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
            // Copied with the tree when the copy starts, as `rk` holds it,
            // and loaded on first access.
            assert!(copy.big_maps.loaded.is_empty());
            assert_eq!(
                copy.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"handle"[..])
            );
        }
        assert_eq!(
            rk.big_maps.loaded[&map(0)].keyspace.get(&PROBE).as_deref(),
            Some(&b"handle"[..])
        );
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn start_safe_copies_the_big_map_tree_of_the_handle() {
        let copied = RefPath::assert_from(b"/tmp/tez/big_maps/0/probe");
        let copied_again = RefPath::assert_from(b"/tmp/tmp/tez/big_maps/0/probe");
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        // Map 0 is stored under the prefix of the copy, though no handle
        // loaded it.
        assert!(copy.big_maps.loaded.is_empty());
        assert_eq!(copy.host().host.store_read_all(&copied).unwrap(), b"before");
        let inner = copy.start_safe().unwrap();
        assert!(inner.big_maps.loaded.is_empty());
        assert_eq!(
            inner.host().host.store_read_all(&copied_again).unwrap(),
            b"before"
        );
    }

    /// In a block, the next operation sees the big maps the operation before
    /// it wrote.
    #[cfg(feature = "irmin-compat")]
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
    #[cfg(feature = "irmin-compat")]
    fn write_map_and_promote<Host: BigMapsTreeHost>(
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

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn promote_from_keeps_the_big_maps_loaded() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut block = rk.start_safe().unwrap();
        write_map_and_promote(&mut block, b"operation");
        let promoted = &block.big_maps.loaded[&map(0)].keyspace;
        assert_eq!(promoted.name().to_string(), "/tmp/tez/big_maps/0");
        assert_eq!(promoted.get(&PROBE).as_deref(), Some(&b"operation"[..]));
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn a_copy_starts_a_big_map_from_the_handle_it_copies() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut block = rk.start_safe().unwrap();
            write_map_and_promote(&mut block, b"block");
            let mut operation = block.start_safe().unwrap();
            {
                // Written by the block only.
                let mut inner = operation.start_safe().unwrap();
                assert_eq!(
                    inner.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                    Some(&b"block"[..])
                );
                inner.revert_safe().unwrap();
            }
            write_map_and_promote(&mut operation, b"operation");
            {
                // Written by the operation too: its copy starts from what
                // it holds.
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

    #[cfg(feature = "irmin-compat")]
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

    #[cfg(feature = "irmin-compat")]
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

    /// Without `irmin-compat`, a safe copy holds no big map: an access fails
    /// rather than read an empty map, or write what no promote keeps. No
    /// durable tree holds the big maps, so they have no durable hash.
    #[cfg(not(feature = "irmin-compat"))]
    #[test]
    fn a_safe_copy_refuses_the_big_maps_without_irmin_compat() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(rk.big_maps_hash(), Ok(None));
        {
            let mut copy = rk.start_safe().unwrap();
            assert_eq!(
                copy.big_map(&map(0)).err(),
                Some(BigMapError::UnsupportedInSafeCopy)
            );
            assert_eq!(
                copy.big_map_mut(&map(1)).err(),
                Some(BigMapError::UnsupportedInSafeCopy)
            );
            assert!(copy.big_maps.loaded.is_empty());
            assert_eq!(copy.big_maps_hash(), Ok(None));
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        // The handle that is not a copy still reaches its maps.
        assert_eq!(
            rk.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
            Some(&b"before"[..])
        );
    }

    #[cfg(feature = "irmin-compat")]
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

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn an_inner_copy_starts_a_big_map_no_handle_loaded_from_the_live_state() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut outer = rk.start_safe().unwrap();
            let mut inner = outer.start_safe().unwrap();
            // Neither `rk` nor `outer` loaded map 0: `inner` holds it as the
            // live state does, and they still have not loaded it.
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

    #[cfg(feature = "irmin-compat")]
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

    #[cfg(feature = "irmin-compat")]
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
            // Loaded by `inner` only: promoting it makes `outer` load it.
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

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn promote_from_failing_to_load_a_big_map_under_a_savepoint_backs_none_up() {
        let backups = RefPath::assert_from(b"/__savepoint/0/tez/big_maps");
        let mut host = host_with_map();
        // Map 1 of `rk` is held: `rk` cannot load it.
        let held = host
            .load_or_create(Name::from_static("/tez/big_maps/1"))
            .unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            rk.michelson_savepoint().unwrap();
            let mut copy = rk.start_safe().unwrap();
            set_map_probe(&mut copy, 0, b"after");
            set_map_probe(&mut copy, 1, b"after");
            let keyspaces = copy.into_keyspaces().unwrap();
            assert_eq!(
                rk.promote_from(keyspaces),
                Err(SafeCopyError::BigMap(BigMapError::Loader(
                    KeySpaceLoaderError::AlreadyLoaded
                )))
            );
            // Map 0 is loaded before map 1 fails to be: `rk` does not hold
            // it, and it was dropped with no backup for the savepoint.
            assert!(rk.big_maps.loaded.is_empty());
            assert_eq!(rk.michelson_savepoints(), 1);
            assert_eq!(rk.host().host.store_has(&backups).unwrap(), None);
            assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        }
        drop(held);
        // The copy keeps its writes.
        assert_eq!(map_probe_in(&mut host, "/tmp", 0), Some(b"after".to_vec()));
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn promote_from_failing_to_back_up_a_big_map_moves_nothing() {
        let mut host = host_with_map();
        // The backup of map 1 for the savepoint of `rk` is held: `rk` cannot
        // back the map up.
        let held = host
            .load_or_create(Name::from_static("/__savepoint/0/tez/big_maps/1"))
            .unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            rk.michelson_savepoint().unwrap();
            let mut copy = rk.start_safe().unwrap();
            set_map_probe(&mut copy, 0, b"after");
            set_map_probe(&mut copy, 1, b"after");
            let keyspaces = copy.into_keyspaces().unwrap();
            assert_eq!(
                rk.promote_from(keyspaces),
                Err(SafeCopyError::BigMap(BigMapError::Loader(
                    KeySpaceLoaderError::AlreadyLoaded
                )))
            );
            // Map 0 is backed up before map 1 fails to be, and is not moved.
            assert_eq!(rk.michelson_savepoints(), 1);
            assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
            assert_eq!(map_probe(&mut rk, 1), None);
            // `rk` holds the backup taken: its savepoint releases it.
            rk.michelson_rollback().unwrap();
            assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        }
        drop(held);
        assert_eq!(map_probe_in(&mut host, "/__savepoint/0", 0), None);
        // The copy keeps its writes.
        assert_eq!(map_probe_in(&mut host, "/tmp", 0), Some(b"after".to_vec()));
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn resume_safe_keeps_the_big_maps_of_the_copy() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            rk.big_map_mut(&map(2))
                .unwrap()
                .set(&PROBE, b"live")
                .unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"after")
                .unwrap();
            copy.big_map_mut(&map(1))
                .unwrap()
                .set(&PROBE, b"new")
                .unwrap();
            copy.big_map_mut(&map(2)).unwrap().clear();
        }
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.resume_safe().unwrap();
            // Loaded on first access, as stored under the prefix of the
            // copy: not copied from the live state again.
            assert!(copy.big_maps.loaded.is_empty());
            assert_eq!(
                copy.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"after"[..])
            );
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"after".to_vec()));
        // Written before the copy was resumed, and not loaded since: promoted
        // all the same.
        assert_eq!(map_probe_in(&mut host, "", 1), Some(b"new".to_vec()));
        assert_eq!(map_probe_in(&mut host, "", 2), None);
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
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
            nested.michelson_savepoint().unwrap();
        }
        assert_eq!(nested.michelson_savepoints(), 1000);
        nested.michelson_release_all();
        nested.revert_safe().unwrap();
    }

    /// The value at the probe of big map `id` of `rk`.
    fn map_probe<Host: KeySpaceLoader>(
        rk: &mut RuntimeKeyspaces<'_, Host>,
        id: i64,
    ) -> Option<Vec<u8>> {
        rk.big_map(&map(id)).unwrap().get(&PROBE)
    }

    /// Writes `value` at the probe of big map `id` of `rk`.
    fn set_map_probe<Host: KeySpaceLoader>(
        rk: &mut RuntimeKeyspaces<'_, Host>,
        id: i64,
        value: &[u8],
    ) {
        rk.big_map_mut(&map(id))
            .unwrap()
            .set(&PROBE, value)
            .unwrap();
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn a_copy_started_under_a_savepoint_sees_the_map_of_the_handle() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.michelson_savepoint().unwrap();
        set_map_probe(&mut rk, 0, b"handle");
        {
            let mut copy = rk.start_safe().unwrap();
            // Copied with the tree when the copy starts, as `rk` holds it,
            // and loaded on first access.
            assert!(copy.big_maps.loaded.is_empty());
            assert_eq!(map_probe(&mut copy, 0), Some(b"handle".to_vec()));
            assert_eq!(
                copy.big_map(&map(0)).unwrap().name().to_string(),
                "/tmp/tez/big_maps/0"
            );
        }
        // `rk` keeps the map, and its backup with it.
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn a_big_map_promoted_under_a_savepoint_is_rolled_back_with_it() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut block = rk.start_safe().unwrap();
        block.michelson_savepoint().unwrap();
        write_map_and_promote(&mut block, b"operation");
        assert_eq!(map_probe(&mut block, 0), Some(b"operation".to_vec()));
        block.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut block, 0), Some(b"before".to_vec()));
        // A copy of the block starts from the block's.
        let mut next = block.start_safe().unwrap();
        assert_eq!(map_probe(&mut next, 0), Some(b"before".to_vec()));
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn a_big_map_the_handle_holds_is_promoted_into_under_a_savepoint() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut block = rk.start_safe().unwrap();
        set_map_probe(&mut block, 0, b"block");
        block.michelson_savepoint().unwrap();
        write_map_and_promote(&mut block, b"operation");
        assert_eq!(map_probe(&mut block, 0), Some(b"operation".to_vec()));
        block.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut block, 0), Some(b"block".to_vec()));
    }

    #[test]
    fn a_big_map_loaded_before_a_savepoint_is_rolled_back_with_it() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        rk.michelson_savepoint().unwrap();
        set_map_probe(&mut rk, 0, b"after");
        rk.michelson_restore_top().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        set_map_probe(&mut rk, 0, b"after");
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        assert_eq!(rk.michelson_savepoints(), 0);
    }

    #[test]
    fn a_big_map_loaded_under_savepoints_is_restored_by_each() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.michelson_savepoint().unwrap();
        rk.michelson_savepoint().unwrap();
        // Loaded under both savepoints: each restores what it held then.
        set_map_probe(&mut rk, 0, b"two");
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        set_map_probe(&mut rk, 0, b"one");
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        assert_eq!(rk.michelson_savepoints(), 0);
    }

    #[test]
    fn a_savepoint_backs_up_a_big_map_on_its_first_write_only() {
        let backup_0 = RefPath::assert_from(b"/__savepoint/0/tez/big_maps/0/probe");
        let backup_1 = RefPath::assert_from(b"/__savepoint/1/tez/big_maps/0/probe");
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        rk.michelson_savepoint().unwrap();
        rk.michelson_savepoint().unwrap();
        // Read only: no copy.
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        assert_eq!(rk.host().host.store_has(&backup_0).unwrap(), None);
        // Written twice: one copy, for the top savepoint.
        set_map_probe(&mut rk, 0, b"two");
        set_map_probe(&mut rk, 0, b"again");
        assert_eq!(rk.host().host.store_read_all(&backup_0).unwrap(), b"before");
        assert_eq!(rk.host().host.store_has(&backup_1).unwrap(), None);
        // Each savepoint restores what the map held when it opened.
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
    }

    #[test]
    fn a_big_map_written_under_a_released_savepoint_is_rolled_back_below_it() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.michelson_savepoint().unwrap();
        rk.michelson_savepoint().unwrap();
        // Written under the second savepoint only.
        set_map_probe(&mut rk, 0, b"two");
        rk.michelson_release_to(1).unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"two".to_vec()));
        // The first one restores what the map held when it opened.
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
    }

    #[test]
    fn michelson_release_to_releases_the_big_map_backups() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.michelson_savepoint().unwrap();
        set_map_probe(&mut rk, 0, b"one");
        rk.michelson_savepoint().unwrap();
        set_map_probe(&mut rk, 0, b"two");
        // Releases the second savepoint, keeping the writes made under it.
        rk.michelson_release_to(1).unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"two".to_vec()));
        // The first one still restores what the map held when it was loaded.
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
    }

    #[test]
    fn michelson_release_all_drops_the_big_map_backups() {
        let backup = RefPath::assert_from(b"/__savepoint/0/tez/big_maps/0/probe");
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        rk.michelson_savepoint().unwrap();
        set_map_probe(&mut rk, 0, b"after");
        assert_eq!(rk.host().host.store_read_all(&backup).unwrap(), b"before");
        rk.michelson_release_all();
        assert_eq!(rk.host().host.store_has(&backup).unwrap(), None);
        assert_eq!(map_probe(&mut rk, 0), Some(b"after".to_vec()));
        // The stacks start again at index 0.
        rk.michelson_savepoint().unwrap();
        set_map_probe(&mut rk, 0, b"again");
        assert_eq!(rk.host().host.store_read_all(&backup).unwrap(), b"after");
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn the_big_map_backups_of_a_copy_are_under_its_prefix() {
        let loaded_before =
            RefPath::assert_from(b"/tmp/__savepoint/0/tmp/tez/big_maps/0/probe");
        let loaded_under =
            RefPath::assert_from(b"/tmp/__savepoint/0/tmp/tez/big_maps/1/probe");
        let mut host = host_with_map();
        // Written through a handle of its own, so that `rk` does not load it.
        set_map_probe(&mut RuntimeKeyspaces::init(&mut host).unwrap(), 1, b"one");
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            // Loaded before the savepoint, backed up on its first write.
            copy.big_map(&map(0)).unwrap();
            copy.michelson_savepoint().unwrap();
            set_map_probe(&mut copy, 0, b"zero");
            assert_eq!(
                copy.host().host.store_read_all(&loaded_before).unwrap(),
                b"before"
            );
            // Loaded under the savepoint, backed up on its first write.
            set_map_probe(&mut copy, 1, b"two");
            assert_eq!(
                copy.host().host.store_read_all(&loaded_under).unwrap(),
                b"one"
            );
            copy.revert_safe().unwrap();
        }
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[test]
    fn a_big_map_write_failing_to_back_up_the_map_fails_and_keeps_the_savepoint() {
        let map_backup = RefPath::assert_from(b"/__savepoint/0/tez/big_maps/0/probe");
        let mut host = host_with_map();
        // The backup of map 0 is held: its first write under a savepoint
        // fails.
        let held = host
            .load_or_create(Name::from_static("/__savepoint/0/tez/big_maps/0"))
            .unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            // Opening the savepoint copies no map.
            rk.michelson_savepoint().unwrap();
            assert_eq!(
                rk.big_map_mut(&map(0)).map(|_| ()),
                Err(BigMapError::Loader(KeySpaceLoaderError::AlreadyLoaded))
            );
            assert_eq!(rk.michelson_savepoints(), 1);
            assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
            rk.michelson_rollback().unwrap();
            assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
        }
        drop(held);
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(rk.host().host.store_has(&map_backup).unwrap(), None);
        rk.michelson_savepoint().unwrap();
        set_map_probe(&mut rk, 0, b"after");
        rk.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut rk, 0), Some(b"before".to_vec()));
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn big_map_copy_overwrites_the_target_with_the_source() {
        let mut host = host_with_map();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            rk.big_map_mut(&map(1))
                .unwrap()
                .set(&PROBE, b"stale")
                .unwrap();
            let other = Key::from_static(b"/other");
            rk.big_map_mut(&map(1))
                .unwrap()
                .set(&other, b"stale")
                .unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.big_map_copy(&map(0), &map(1)).unwrap();
            assert_eq!(
                copy.big_map(&map(1)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            assert_eq!(copy.big_map(&map(1)).unwrap().get(&other), None);
            // A map copied onto itself is left as is.
            copy.big_map_copy(&map(0), &map(0)).unwrap();
            assert_eq!(
                copy.big_map(&map(0)).unwrap().get(&PROBE).as_deref(),
                Some(&b"before"[..])
            );
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
        }
        assert_eq!(map_probe_in(&mut host, "", 1), Some(b"before".to_vec()));
        assert_eq!(map_probe_in(&mut host, "", 0), Some(b"before".to_vec()));
    }

    #[test]
    fn big_map_copy_failing_writes_nothing() {
        let mut host = host_with_map();
        set_map_probe(&mut RuntimeKeyspaces::init(&mut host).unwrap(), 1, b"kept");
        // The source cannot be loaded.
        let held = host
            .load_or_create(Name::from_static("/tez/big_maps/0"))
            .unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            assert_eq!(
                rk.big_map_copy(&map(0), &map(1)),
                Err(BigMapError::Loader(KeySpaceLoaderError::AlreadyLoaded))
            );
            assert_eq!(map_probe(&mut rk, 1), Some(b"kept".to_vec()));
        }
        drop(held);
        // The target cannot be backed up for the open savepoint.
        let held = host
            .load_or_create(Name::from_static("/__savepoint/0/tez/big_maps/1"))
            .unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            rk.michelson_savepoint().unwrap();
            assert_eq!(
                rk.big_map_copy(&map(0), &map(1)),
                Err(BigMapError::Loader(KeySpaceLoaderError::AlreadyLoaded))
            );
            assert_eq!(map_probe(&mut rk, 1), Some(b"kept".to_vec()));
            rk.michelson_rollback().unwrap();
        }
        drop(held);
        assert_eq!(map_probe_in(&mut host, "", 1), Some(b"kept".to_vec()));
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn big_map_copy_under_a_savepoint_is_rolled_back() {
        let mut host = host_with_map();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        set_map_probe(&mut copy, 0, b"zero");
        copy.michelson_savepoint().unwrap();
        copy.big_map_copy(&map(0), &map(1)).unwrap();
        assert_eq!(map_probe(&mut copy, 1), Some(b"zero".to_vec()));
        copy.michelson_rollback().unwrap();
        assert_eq!(map_probe(&mut copy, 1), None);
        assert_eq!(map_probe(&mut copy, 0), Some(b"zero".to_vec()));
    }

    /// The hash of `/tez/big_maps` in `host`, with no prefix, if it exists.
    #[cfg(feature = "irmin-compat")]
    fn big_maps_hash(host: &impl StorageV1) -> Option<[u8; STORE_HASH_SIZE]> {
        host.store_has(&BIG_MAPS_ROOT_PATH)
            .unwrap()
            .map(|_| host.store_get_hash(&BIG_MAPS_ROOT_PATH).unwrap())
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn the_big_maps_of_a_copy_hash_as_the_promoted_ones() {
        let mut host = host_with_map();
        RuntimeKeyspaces::init(&mut host)
            .unwrap()
            .big_map_mut(&map(1))
            .unwrap()
            .set(&PROBE, b"one")
            .unwrap();
        let in_copy = {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut copy = rk.start_safe().unwrap();
            // Before any write, the copy hashes as `self`.
            assert_eq!(
                copy.big_maps_hash().unwrap(),
                big_maps_hash(&*copy.host().host)
            );
            copy.big_map_mut(&map(0))
                .unwrap()
                .set(&PROBE, b"after")
                .unwrap();
            copy.big_map_mut(&map(1)).unwrap().clear();
            copy.big_map_mut(&map(2))
                .unwrap()
                .set(&PROBE, b"two")
                .unwrap();
            let in_copy = copy.big_maps_hash().unwrap();
            assert_ne!(in_copy, big_maps_hash(&*copy.host().host));
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
            in_copy
        };
        assert!(in_copy.is_some());
        assert_eq!(in_copy, big_maps_hash(&host));
        assert_eq!(host.store_has(&TMP_PATH).unwrap(), None);
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn the_big_maps_of_a_copy_of_a_copy_hash_as_the_promoted_ones() {
        let mut host = host_with_map();
        let in_inner = {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut outer = rk.start_safe().unwrap();
            set_map_probe(&mut outer, 1, b"outer");
            let in_inner = {
                let mut inner = outer.start_safe().unwrap();
                set_map_probe(&mut inner, 2, b"inner");
                let in_inner = inner.big_maps_hash().unwrap();
                let keyspaces = inner.into_keyspaces().unwrap();
                outer.promote_from(keyspaces).unwrap();
                in_inner
            };
            assert_eq!(in_inner, outer.big_maps_hash().unwrap());
            let keyspaces = outer.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
            in_inner
        };
        assert!(in_inner.is_some());
        assert_eq!(in_inner, big_maps_hash(&host));
    }

    #[cfg(feature = "irmin-compat")]
    #[test]
    fn a_copy_has_no_big_maps_without_big_maps() {
        let mut host = seeded_host();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut copy = rk.start_safe().unwrap();
        let no_tree = Some(BigMaps::<MockKernelHost>::NO_HASH);
        assert_eq!(copy.big_maps_hash().unwrap(), no_tree);
        // A map loaded empty creates nothing.
        copy.big_map(&map(0)).unwrap();
        assert_eq!(copy.big_maps_hash().unwrap(), no_tree);
    }
}
