// SPDX-FileCopyrightText: 2023 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2024 Trilitech <contact@trili.tech>
//
// SPDX-License-Identifier: MIT

use crate::error::Error;
use crate::storage::{
    read_evm_chain_id, read_storage_version, store_storage_version, StorageVersion,
    STORAGE_VERSION_KEY,
};
use anyhow::Context;
use rlp::{DecoderError, Rlp};
use tezos_ethereum::rlp_helpers::{check_list, decode_field};
use tezos_evm_logging::{log, Level::*};
use tezos_evm_runtime::runtime::IrminCompatStorage;
use tezos_evm_runtime::runtime_keyspaces::BlueprintKeyspaces;
#[cfg(feature = "irmin-compat")]
use tezos_smart_rollup::storage::path::RefPath;
#[cfg(feature = "irmin-compat")]
use tezos_smart_rollup_host::runtime::RuntimeError;
use tezos_smart_rollup_keyspace::{
    Key, KeySpace, KeySpaceError, KeySpaceLoader, ReadKind,
};
#[cfg(not(feature = "irmin-compat"))]
use tezos_smart_rollup_keyspace::{KeySpaceLoaderError, Name};
use tezosx_types::StorageReadErrorKind;

#[derive(Eq, PartialEq)]
pub enum MigrationStatus {
    None,
    InProgress,
    Done,
}

// /!\ the following functions are migratin helpers, do not remove them /!\

#[allow(dead_code)]
const TESTNET_CHAIN_ID: u64 = 128123;

#[allow(dead_code)]
const MAINNET_CHAIN_ID: u64 = 42793;

#[allow(dead_code)]
fn is_etherlink_network(evm_world_state: &impl KeySpace, expected_chain_id: u64) -> bool {
    matches!(read_evm_chain_id(evm_world_state), Ok(id) if id == expected_chain_id.into())
}

#[cfg(feature = "irmin-compat")]
pub fn allow_path_not_found(res: Result<(), RuntimeError>) -> Result<(), RuntimeError> {
    match res {
        Ok(()) => Ok(()),
        Err(RuntimeError::PathNotFound) => Ok(()),
        Err(err) => Err(err),
    }
}

mod legacy {
    use super::*;

    // Every kernel so far keeps the copy of its block under this path.
    #[cfg(feature = "irmin-compat")]
    pub const SAFE_COPY_PATH: RefPath = RefPath::assert_from(b"/tmp");

    // Every kernel so far that marks its safe copy as open writes this key in
    // this keyspace of the copy.
    #[cfg(not(feature = "irmin-compat"))]
    pub const SAFE_COPY_COMMON_WORLD_STATE: Name =
        Name::from_static("/tmp/common_world_state");

    #[cfg(not(feature = "irmin-compat"))]
    pub const SAFE_COPY_MARK_KEY: Key = Key::from_static(b"/__safe_copy");

    pub const BACKLOG_KEY: Key = Key::from_static(b"/fees/backlog");

    pub const BACKLOG_TIMESTAMP_KEY: Key = Key::from_static(b"/fees/last_timestamp");

    pub const CURRENT_BLOCK_HEADER_KEY: Key = Key::from_static(b"/current_block_header");

    pub const SEQUENCER_STATE_KEYS: [Key; 5] = [
        Key::from_static(b"/sequencer"),
        Key::from_static(b"/sequencer_upgrade"),
        Key::from_static(b"/sequencer_key_change"),
        Key::from_static(b"/sequencer_change_counter"),
        Key::from_static(b"/sequencer_governance"),
    ];

    pub const SEQUENCER_POOL_ADDRESS_KEY: Key =
        Key::from_static(b"/sequencer_pool_address");

    pub const TICKETER_KEY: Key = Key::from_static(b"/ticketer");

    pub const DELAYED_INBOX_META_KEY: Key = Key::from_static(b"/delayed-inbox/meta");

    #[cfg(feature = "irmin-compat")]
    pub const EVM_OUTBOX_QUEUE_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/__outbox_queue");

    #[cfg(feature = "irmin-compat")]
    pub const COMMON_OUTBOX_QUEUE_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/__outbox_queue");

    /// Returns the front and back pointers that `meta`, a delayed inbox meta
    /// of the kernels before V78, holds after the prefix of the list, or
    /// `None` when the list is empty.
    ///
    /// Errors when `meta` is not the rlp list of a prefix and of empty data
    /// or a list.
    pub fn migration_delayed_inbox_pointers(
        meta: &[u8],
    ) -> Result<Option<&[u8]>, DecoderError> {
        let meta = Rlp::new(meta);
        check_list(&meta, 2)?;
        let _prefix: Vec<u8> = decode_field(&meta.at(0)?, "prefix")?;
        let pointers = meta.at(1)?;
        if pointers.is_empty() {
            Ok(None)
        } else if pointers.is_list() {
            Ok(Some(pointers.as_raw()))
        } else {
            Err(DecoderError::RlpExpectedToBeList)
        }
    }
}

fn migrate_to<Host, KS>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<KS>,
    version: StorageVersion,
) -> anyhow::Result<MigrationStatus>
where
    Host: IrminCompatStorage,
    KS: KeySpace,
{
    #[cfg(not(feature = "irmin-compat"))]
    let _ = host;
    log!(Info, "Migrating to {:?}", version);
    match version {
        StorageVersion::V70 => Ok(MigrationStatus::Done),
        StorageVersion::V71 => {
            // No data to move: migration drops the previous block in progress with /tmp.
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V72 => {
            // Traces only exist on replay and simulation states: nothing to move.
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V73 => {
            // The gas backlog and its timestamp are block state of both runtimes, mirrored in `/common_world_state`.
            let (evm, common) = bk.evm_and_common_world_state_mut();
            for key in [&legacy::BACKLOG_KEY, &legacy::BACKLOG_TIMESTAMP_KEY] {
                common.move_from_key(evm, key)?;
            }
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V74 => {
            // The current block header is block state of both runtimes.
            let (base, common) = bk.base_and_common_world_state_mut();
            common.move_from_key(base, &legacy::CURRENT_BLOCK_HEADER_KEY)?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V75 => {
            // The sequencer state is chain state of both runtimes; each key may be absent.
            let (evm, common) = bk.evm_and_common_world_state_mut();
            for key in &legacy::SEQUENCER_STATE_KEYS {
                common.move_from_key(evm, key)?;
            }
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V76 => {
            // The pool address is configuration of both runtimes.
            let (evm, common) = bk.evm_and_common_world_state_mut();
            common.move_from_key(evm, &legacy::SEQUENCER_POOL_ADDRESS_KEY)?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V77 => {
            // Moves the ticketer; a network without bridge has none.
            let (evm, common) = bk.evm_and_common_world_state_mut();
            common.move_from_key(evm, &legacy::TICKETER_KEY)?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V78 => {
            // The meta of the delayed inbox keeps the front and back pointers
            // of the list and drops the prefix before them.
            let base = bk.base_mut();
            let Some(meta) = base.get(&legacy::DELAYED_INBOX_META_KEY) else {
                return Ok(MigrationStatus::Done);
            };
            match legacy::migration_delayed_inbox_pointers(&meta)
                .context("invalid delayed inbox meta")?
            {
                Some(pointers) => base.set(&legacy::DELAYED_INBOX_META_KEY, pointers)?,
                // An empty list has no meta.
                None => {
                    base.delete(&legacy::DELAYED_INBOX_META_KEY);
                }
            }
            Ok(MigrationStatus::Done)
        }
        #[cfg(feature = "irmin-compat")]
        StorageVersion::V79 => {
            // Both runtimes write the withdrawal outbox queue, which moves to `/common_world_state`.
            // A keyspace cannot move a subtree, so the raw host moves the queue.
            allow_path_not_found(host.store_move(
                &legacy::EVM_OUTBOX_QUEUE_PATH,
                &legacy::COMMON_OUTBOX_QUEUE_PATH,
            ))?;
            Ok(MigrationStatus::Done)
        }
        #[cfg(feature = "irmin-compat")]
        StorageVersion::V80 => {
            // Move the big maps to `/tez/big_maps`, one keyspace per map. The
            // next-ID counter is set aside during the move, so that it stays
            // in `/tez/tez_accounts`. Run again, the step moves nothing.
            const BIG_MAP_V79: RefPath =
                RefPath::assert_from(b"/tez/tez_accounts/big_map");
            const NEXT_ID_V79: RefPath =
                RefPath::assert_from(b"/tez/tez_accounts/big_map/next_id");
            const NEXT_ID_ASIDE_V80: RefPath =
                RefPath::assert_from(b"/tez/big_map_next_id_v80");
            const BIG_MAPS_V80: RefPath = RefPath::assert_from(b"/tez/big_maps");
            allow_path_not_found(host.store_move(&NEXT_ID_V79, &NEXT_ID_ASIDE_V80))?;
            allow_path_not_found(host.store_move(&BIG_MAP_V79, &BIG_MAPS_V80))?;
            allow_path_not_found(host.store_move(&NEXT_ID_ASIDE_V80, &NEXT_ID_V79))?;
            Ok(MigrationStatus::Done)
        }
        #[cfg(not(feature = "irmin-compat"))]
        StorageVersion::V79 | StorageVersion::V80 => Err(legacy_migration_error(version)),
    }
}

/// The error of a migration that reaches `version`, V79 or V80, without
/// `irmin-compat`: no raw host access moves the legacy tree of that step.
#[cfg(not(feature = "irmin-compat"))]
fn legacy_migration_error(version: StorageVersion) -> anyhow::Error {
    anyhow::anyhow!("Migrating to {version:?} requires the irmin-compat feature to move legacy storage trees")
}

/// Closes the safe copy left open under `/tmp`: drops the mark of an open
/// copy from the `/common_world_state` of the copy, which it loads from
/// `host`.
///
/// Errors with the loader's error.
#[cfg(not(feature = "irmin-compat"))]
fn unmark_left_copy(host: &mut impl KeySpaceLoader) -> Result<(), KeySpaceLoaderError> {
    host.load_or_create(legacy::SAFE_COPY_COMMON_WORLD_STATE)?
        .delete(&legacy::SAFE_COPY_MARK_KEY);
    Ok(())
}

// The workflow for migration is the following:
//
// - add a new variant to `storage::StorageVersion`, update `STORAGE_VERSION`
//   accordingly.
// - update `migrate_to` pattern matching  with all the needed migration functions
// - compile the kernel and run all the E2E migration tests to make sure all the
//   data is still available from the EVM proxy-node.
// - upgrade the failed_migration.wasm kernel, see tests/ressources/README.md
//
// A step must not keep data under /tmp: migration deletes it before each step.
//
// /!\
//     If the migration takes more than 999 reboots, we will lose the inbox
//     of a level. At least one reboot must be allocated to the stage one
//     to consume the inbox. Therefore, if the migration happens to take more
//     than 999 reboots, you have to rethink this. This limitation exists
//     because we consider that the inbox should not be collected during
//     a migration because it impacts the storage. We could in theory end up
//     in an inconsistent storage.
// /!\
//
fn migration<Host>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
) -> anyhow::Result<MigrationStatus>
where
    Host: IrminCompatStorage + KeySpaceLoader,
{
    let base = bk.base();
    let storage_version = read_storage_version(base)?.ok_or_else(|| {
        KeySpaceError::<StorageReadErrorKind>::read(
            base.name(),
            &STORAGE_VERSION_KEY,
            ReadKind::Ext(StorageReadErrorKind::NotSeeded),
        )
    })?;
    match storage_version.next() {
        Some(next_version) => {
            #[cfg(feature = "irmin-compat")]
            allow_path_not_found(host.store_delete(&legacy::SAFE_COPY_PATH))?;
            #[cfg(not(feature = "irmin-compat"))]
            {
                // Refuse before the first step: a refusal at V79 or V80
                // would leave the storage migrated halfway.
                if storage_version < StorageVersion::V80 {
                    return Err(legacy_migration_error(
                        next_version.max(StorageVersion::V79),
                    ));
                }
                unmark_left_copy(host)?;
            }
            let status = migrate_to(host, bk, next_version)?;

            // Record the migration was applied. Even if the migration for `next_version` returns
            // `None`, we consider it done. A good use case for `None` is for instance for a
            // migration that does not apply to the current network.
            if status != MigrationStatus::InProgress {
                store_storage_version(bk.base_mut(), next_version)?;
                // `InProgress` so that we reboot and try apply the next migration, if any.
                return Ok(MigrationStatus::InProgress);
            }

            Ok(status)
        }
        None => Ok(MigrationStatus::None),
    }
}

pub fn storage_migration<Host>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
) -> Result<MigrationStatus, Error>
where
    Host: IrminCompatStorage + KeySpaceLoader,
{
    let migration_result = migration(host, bk);
    migration_result.map_err(Error::MigrationFailed)
}

#[cfg(test)]
mod tests {
    #![allow(clippy::disallowed_methods)]
    use super::*;
    use crate::delayed_inbox::{delayed_inbox_meta_key, Hash, DELAYED_INBOX_KEY};
    use crate::linked_list::LinkedList;
    #[cfg(feature = "irmin-compat")]
    use crate::outbox_queue::flush_outbox_queue;
    #[cfg(feature = "irmin-compat")]
    use crate::outbox_queue::tests::{message, output};
    use rlp::{encode, RlpStream, NULL_RLP};
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::MockRuntimeKeyspaces;
    #[cfg(feature = "irmin-compat")]
    use tezos_smart_rollup::outbox::OutboxQueue as SdkOutboxQueue;
    #[cfg(feature = "irmin-compat")]
    use tezos_smart_rollup_host::storage::StorageV1;
    use tezos_smart_rollup_keyspace::{ErrorKind, KeySpaceLoader};

    /// Runs the step to `version` on `host`, with blueprint keyspaces loaded
    /// for this step only.
    #[cfg(feature = "irmin-compat")]
    fn run_step(
        host: &mut MockKernelHost,
        version: StorageVersion,
    ) -> anyhow::Result<MigrationStatus> {
        let mut bk = crate::load_keyspaces(host).unwrap();
        migrate_to(host, &mut bk, version)
    }

    /// V71 moves no data: the legacy block in progress stays, in the safe copy and live.
    #[test]
    fn v71_migration_is_a_version_bump() {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        let mut copy = host
            .load_or_create("/tmp/evm/world_state".parse().unwrap())
            .unwrap();
        let key = Key::from_static(b"/blocks/in_progress");
        copy.set(&key, b"safe copy").unwrap();
        bk.evm_world_state_mut().set(&key, b"live").unwrap();

        let status = migrate_to(&mut host, &mut bk, StorageVersion::V71).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert_eq!(copy.get(&key).unwrap(), b"safe copy");
        assert_eq!(bk.evm_world_state().get(&key).unwrap(), b"live");
    }

    /// The migrated keys replace stale values. Other keys keep their values.
    fn check_world_state_migration(
        version: StorageVersion,
        values: &[(&Key, &[u8])],
        sibling: &Key,
    ) {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        for (key, value) in values {
            bk.evm_world_state_mut().set(key, value).unwrap();
            bk.common_world_state_mut()
                .set(key, b"stale destination")
                .unwrap();
        }
        bk.evm_world_state_mut().set(sibling, b"sibling").unwrap();

        for _ in 0..2 {
            let status = migrate_to(&mut host, &mut bk, version).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            for (key, value) in values {
                assert!(!bk.evm_world_state().contains(key));
                assert_eq!(bk.common_world_state().get(key).as_deref(), Some(*value));
            }
            assert_eq!(bk.evm_world_state().get(sibling).unwrap(), b"sibling");
        }
    }

    /// Makes sure that the step to `version` succeeds on a state without `keys`,
    /// and writes none of them in `/evm/world_state` or `/common_world_state`.
    fn check_absent_keys(version: StorageVersion, keys: &[Key]) {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        let status = migrate_to(&mut host, &mut bk, version).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for key in keys {
            assert!(!bk.evm_world_state().contains(key));
            assert!(!bk.common_world_state().contains(key));
        }
    }

    const BACKLOG: Key = Key::from_static(b"/fees/backlog");
    const LAST_TIMESTAMP: Key = Key::from_static(b"/fees/last_timestamp");
    const DA_FEE: Key = Key::from_static(b"/fees/da_fee_per_byte");

    /// V73 moves the gas backlog and its timestamp to `/common_world_state`,
    /// bytes unchanged, and a second run changes nothing.
    #[test]
    fn v73_migration_moves_the_gas_backlog() {
        check_world_state_migration(
            StorageVersion::V73,
            &[
                (&BACKLOG, &123_456_789u64.to_le_bytes()),
                (&LAST_TIMESTAMP, &1_700_000_000u64.to_le_bytes()),
            ],
            &DA_FEE,
        );
    }

    /// V73 is a no-op when no block ever wrote the gas backlog.
    #[test]
    fn v73_migration_without_gas_backlog_is_a_no_op() {
        check_absent_keys(StorageVersion::V73, &[BACKLOG, LAST_TIMESTAMP]);
    }

    #[test]
    fn failed_migration_keeps_its_error() {
        // No storage version: the migration cannot read it.
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();

        let Err(Error::MigrationFailed(error)) = storage_migration(&mut host, &mut bk)
        else {
            panic!("expected a failed migration");
        };
        assert!(matches!(
            error
                .downcast_ref::<KeySpaceError<StorageReadErrorKind>>()
                .map(KeySpaceError::kind),
            Some(ErrorKind::Read(ReadKind::Ext(
                StorageReadErrorKind::NotSeeded
            )))
        ));
    }

    /// The migration reads the storage version at `/base/storage_version`
    /// and writes the next one there. Without `irmin-compat`, no version
    /// before V80 migrates.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn migration_steps_the_storage_version_at_its_durable_path() {
        const VERSION: Key = Key::from_static(b"/storage_version");
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        assert_eq!(bk.base().name().as_ref(), "/base");
        let latest = u64::from(crate::storage::STORAGE_VERSION);
        bk.base_mut()
            .set(&VERSION, (latest - 1).to_le_bytes())
            .unwrap();

        let status = storage_migration(&mut host, &mut bk).unwrap();
        assert!(matches!(status, MigrationStatus::InProgress));
        assert_eq!(bk.base().get(&VERSION).unwrap(), latest.to_le_bytes());

        let status = storage_migration(&mut host, &mut bk).unwrap();
        assert!(matches!(status, MigrationStatus::None));
    }

    const HEADER: Key = Key::from_static(b"/current_block_header");

    /// V74 moves the header bytes, writes nothing in the safe copy under `/tmp`,
    /// and is idempotent.
    #[test]
    fn v74_migration_moves_the_current_block_header() {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        bk.base_mut().set(&HEADER, b"header").unwrap();
        let copy = host
            .load_or_create("/tmp/common_world_state".parse().unwrap())
            .unwrap();
        for _ in 0..2 {
            let status = migrate_to(&mut host, &mut bk, StorageVersion::V74).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            assert!(!bk.base().contains(&HEADER));
            assert_eq!(bk.common_world_state().get(&HEADER).unwrap(), b"header");
            assert!(!copy.contains(&HEADER));
        }
    }

    /// V74 is a no-op when no block was ever produced.
    #[test]
    fn v74_migration_without_current_block_header_is_a_no_op() {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        let status = migrate_to(&mut host, &mut bk, StorageVersion::V74).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert!(!bk.base().contains(&HEADER));
        assert!(!bk.common_world_state().contains(&HEADER));
    }

    const SEQUENCER_KEYS: [Key; 5] = [
        Key::from_static(b"/sequencer"),
        Key::from_static(b"/sequencer_upgrade"),
        Key::from_static(b"/sequencer_key_change"),
        Key::from_static(b"/sequencer_change_counter"),
        Key::from_static(b"/sequencer_governance"),
    ];

    /// V75 moves the bytes of the five keys over any value at the destination,
    /// and is idempotent.
    #[test]
    fn v75_migration_moves_the_sequencer_state() {
        let keys = SEQUENCER_KEYS;
        let values = keys
            .each_ref()
            .into_iter()
            .zip([b"aaa", b"bbb", b"ccc", b"ddd", b"eee"])
            .map(|(key, value)| (key, value.as_slice()))
            .collect::<Vec<_>>();
        check_world_state_migration(StorageVersion::V75, &values, &DA_FEE);
    }

    /// V75 is a no-op on a state without the sequencer keys.
    #[test]
    fn v75_migration_without_sequencer_state_is_a_no_op() {
        check_absent_keys(StorageVersion::V75, &SEQUENCER_KEYS);
    }

    const POOL: Key = Key::from_static(b"/sequencer_pool_address");

    /// V76 moves the pool address over any value at the destination, keeps
    /// its siblings, and is idempotent.
    #[test]
    fn v76_migration_moves_the_pool_address() {
        check_world_state_migration(
            StorageVersion::V76,
            &[(&POOL, &[0x42; 20])],
            &DA_FEE,
        );
    }

    /// V76 is a no-op on a state without pool address.
    #[test]
    fn v76_migration_without_pool_address_is_a_no_op() {
        check_absent_keys(StorageVersion::V76, &[POOL]);
    }

    const TICKETER: Key = Key::from_static(b"/ticketer");

    /// V77 moves the ticketer over any value at the destination, keeps its
    /// siblings, and is idempotent.
    #[test]
    fn v77_migration_moves_the_ticketer() {
        check_world_state_migration(
            StorageVersion::V77,
            &[(&TICKETER, b"KT1DWVsu4Jtu2ficZ1qtNheGPunm5YVniegT")],
            &Key::from_static(b"/chain_id"),
        );
    }

    /// V77 is a no-op on a state without ticketer.
    #[test]
    fn v77_migration_without_ticketer_is_a_no_op() {
        check_absent_keys(StorageVersion::V77, &[TICKETER]);
    }

    /// `migration` deletes `/tmp` before each step it applies, else keeps it.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn migration_deletes_tmp_before_each_applied_step() {
        let mut host = MockKernelHost::default();
        let in_copy = [
            (
                "/tmp/common_world_state",
                Key::from_static(b"/block_in_progress"),
            ),
            ("/tmp/evm/world_state", Key::from_static(b"/probe")),
        ];
        let write_copy = |host: &mut MockKernelHost| {
            for (name, key) in &in_copy {
                host.load_or_create(name.parse().unwrap())
                    .unwrap()
                    .set(key, b"copy")
                    .unwrap();
            }
        };
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        store_storage_version(bk.base_mut(), StorageVersion::V72).unwrap();
        write_copy(&mut host);

        for expected in [StorageVersion::V73, StorageVersion::V74] {
            assert!(
                migration(&mut host, &mut bk).unwrap() == MigrationStatus::InProgress
            );
            assert!(host
                .store_has(&RefPath::assert_from(b"/tmp"))
                .unwrap()
                .is_none());
            assert_eq!(read_storage_version(bk.base()).unwrap(), Some(expected));
            write_copy(&mut host);
        }

        store_storage_version(bk.base_mut(), crate::storage::STORAGE_VERSION).unwrap();
        assert!(migration(&mut host, &mut bk).unwrap() == MigrationStatus::None);
        for (name, key) in &in_copy {
            assert_eq!(
                host.load_or_create(name.parse().unwrap())
                    .unwrap()
                    .get(key)
                    .unwrap(),
                b"copy"
            );
        }
    }

    /// Makes sure that, without `irmin-compat`, a migration from any version
    /// before V80 fails before its first step: the storage version, the gas
    /// backlog that V73 moves and the outbox queue that V79 moves stay, and the
    /// safe copy stays open.
    #[cfg(not(feature = "irmin-compat"))]
    #[test]
    fn legacy_tree_migration_requires_irmin_before_changing_state() {
        for version in [
            StorageVersion::V70,
            StorageVersion::V72,
            StorageVersion::V78,
            StorageVersion::V79,
        ] {
            let mut host = MockKernelHost::default();
            MockRuntimeKeyspaces::init(&mut host)
                .unwrap()
                .start_safe()
                .unwrap();
            let mut bk = crate::load_keyspaces(&mut host).unwrap();
            store_storage_version(bk.base_mut(), version).unwrap();
            let queue = Key::from_static(b"/__outbox_queue/meta");
            bk.evm_world_state_mut().set(&queue, b"legacy").unwrap();
            let backlog = Key::from_static(b"/fees/backlog");
            bk.evm_world_state_mut().set(&backlog, b"backlog").unwrap();

            assert!(
                matches!(storage_migration(&mut host, &mut bk), Err(Error::MigrationFailed(err)) if err.to_string().contains("irmin-compat"))
            );
            assert_eq!(read_storage_version(bk.base()).unwrap(), Some(version));
            assert_eq!(bk.evm_world_state().get(&queue).unwrap(), b"legacy");
            assert_eq!(bk.evm_world_state().get(&backlog).unwrap(), b"backlog");
            assert!(!bk.common_world_state().contains(&backlog));
            drop(bk);
            assert!(MockRuntimeKeyspaces::init(&mut host)
                .unwrap()
                .resume_safe()
                .is_ok());
        }
    }

    /// `unmark_left_copy` closes the safe copy that a dropped handle left
    /// open, marked as the runtime marks it.
    #[cfg(not(feature = "irmin-compat"))]
    #[test]
    fn unmark_left_copy_closes_the_copy_left_open() {
        use tezos_evm_runtime::runtime_keyspaces::SafeCopyError;

        let mut host = MockKernelHost::default();
        MockRuntimeKeyspaces::init(&mut host)
            .unwrap()
            .start_safe()
            .unwrap();
        unmark_left_copy(&mut host).unwrap();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(rk.resume_safe().err(), Some(SafeCopyError::NoCopy));
    }

    const DELAYED_INBOX_META: Key = Key::from_static(b"/delayed-inbox/meta");

    /// Returns the delayed inbox meta in its format before V78: the prefix of
    /// the list, then `pointers`.
    fn delayed_inbox_meta_with_prefix(pointers: &[u8]) -> Vec<u8> {
        let mut meta = RlpStream::new_list(2);
        meta.append(&b"/delayed-inbox".as_slice());
        meta.append_raw(pointers, 1);
        meta.out().to_vec()
    }

    /// V78 leaves the pointers alone in the delayed inbox meta, as the
    /// kernel writes them, and the items stay readable.
    #[test]
    fn v78_migration_drops_the_prefix_of_the_delayed_inbox_meta() {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        let ids = [Hash([1; 32]), Hash([2; 32])];
        {
            let base = bk.base_mut();
            let mut list =
                LinkedList::new(DELAYED_INBOX_KEY, delayed_inbox_meta_key(), base)
                    .unwrap();
            list.push(base, &ids[0], &10u8).unwrap();
            list.push(base, &ids[1], &20u8).unwrap();
        }
        let pointers = bk.base().get(&DELAYED_INBOX_META).unwrap();
        bk.base_mut()
            .set(
                &DELAYED_INBOX_META,
                delayed_inbox_meta_with_prefix(&pointers),
            )
            .unwrap();
        {
            let base = bk.base();
            assert!(LinkedList::<Hash, u8>::new(
                DELAYED_INBOX_KEY,
                delayed_inbox_meta_key(),
                base
            )
            .is_err());
        }

        let status = migrate_to(&mut host, &mut bk, StorageVersion::V78).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert_eq!(bk.base().get(&DELAYED_INBOX_META).unwrap(), pointers);
        let base = bk.base();
        let list = LinkedList::<Hash, u8>::new(
            DELAYED_INBOX_KEY,
            delayed_inbox_meta_key(),
            base,
        )
        .unwrap();
        assert_eq!(list.first_with_id(base).unwrap(), Some((ids[0], 10)));
        assert_eq!(list.find(base, &ids[1]).unwrap(), Some(20));
    }

    /// V78 deletes the meta of an empty delayed inbox.
    #[test]
    fn v78_migration_deletes_the_meta_of_an_empty_delayed_inbox() {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        bk.base_mut()
            .set(
                &DELAYED_INBOX_META,
                delayed_inbox_meta_with_prefix(&NULL_RLP),
            )
            .unwrap();

        let status = migrate_to(&mut host, &mut bk, StorageVersion::V78).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert!(!bk.base().contains(&DELAYED_INBOX_META));
        let base = bk.base();
        let list = LinkedList::<Hash, u8>::new(
            DELAYED_INBOX_KEY,
            delayed_inbox_meta_key(),
            base,
        )
        .unwrap();
        assert!(list.is_empty());
    }

    /// V78 is a no-op when the delayed inbox has no meta.
    #[test]
    fn v78_migration_without_delayed_inbox_meta_is_a_no_op() {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();

        let status = migrate_to(&mut host, &mut bk, StorageVersion::V78).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert!(!bk.base().contains(&DELAYED_INBOX_META));
    }

    /// V78 fails, and leaves the meta unchanged, when the delayed inbox meta
    /// has no prefix, or no pointers after the prefix.
    #[test]
    fn v78_migration_rejects_a_meta_in_another_format() {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        {
            let base = bk.base_mut();
            let mut list =
                LinkedList::new(DELAYED_INBOX_KEY, delayed_inbox_meta_key(), base)
                    .unwrap();
            list.push(base, &Hash([1; 32]), &10u8).unwrap();
        }
        let pointers = bk.base().get(&DELAYED_INBOX_META).unwrap();
        let not_pointers = delayed_inbox_meta_with_prefix(&encode(&1u8));

        for meta in [pointers, not_pointers] {
            bk.base_mut().set(&DELAYED_INBOX_META, &meta).unwrap();
            assert!(migrate_to(&mut host, &mut bk, StorageVersion::V78).is_err());
            assert_eq!(bk.base().get(&DELAYED_INBOX_META).unwrap(), meta);
        }
    }

    /// V79 moves the outbox queue to `/common_world_state`, bytes unchanged,
    /// and a second run changes nothing. The kernel then flushes the moved
    /// messages, oldest first.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn v79_migration_moves_the_outbox_queue() {
        let mut host = MockKernelHost::default();
        let queue =
            SdkOutboxQueue::new(&legacy::EVM_OUTBOX_QUEUE_PATH, u32::MAX).unwrap();
        for payload in 0..2 {
            queue
                .queue_message(&mut host, message(vec![payload]))
                .unwrap();
        }
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        let config = Key::from_static(b"/fees/da_fee_per_byte");
        bk.evm_world_state_mut().set(&config, b"config").unwrap();
        let entries = ["meta", "00000000", "01000000"].map(|suffix| {
            let key = Key::try_from(format!("/__outbox_queue/{suffix}")).unwrap();
            let bytes = bk.evm_world_state().get(&key).unwrap();
            (key, bytes)
        });

        for _ in 0..2 {
            let status = migrate_to(&mut host, &mut bk, StorageVersion::V79).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            assert!(host
                .store_has(&legacy::EVM_OUTBOX_QUEUE_PATH)
                .unwrap()
                .is_none());
            for (key, bytes) in &entries {
                assert_eq!(bk.common_world_state().get(key).as_ref(), Some(bytes));
            }
            assert_eq!(bk.evm_world_state().get(&config).unwrap(), b"config");
        }
        drop(bk);

        let level = host.host.level();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(flush_outbox_queue(&mut rk).unwrap(), 2);
        drop(rk);
        assert_eq!(host.host.outbox_at(level), vec![output(0), output(1)]);

        // A legacy reader can also drain messages appended after migration.
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        crate::outbox_queue::queue_outbox_message(&mut rk, message(vec![2])).unwrap();
        drop(rk);
        let legacy_reader =
            SdkOutboxQueue::new(&legacy::COMMON_OUTBOX_QUEUE_PATH, u32::MAX).unwrap();
        assert_eq!(legacy_reader.flush_queue(&mut host), 1);
        assert_eq!(
            host.host.outbox_at(level),
            vec![output(0), output(1), output(2)]
        );
    }

    /// V79 is a no-op when the outbox queue is empty.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn v79_migration_without_outbox_queue_is_a_no_op() {
        let mut host = MockKernelHost::default();

        let status = run_step(&mut host, StorageVersion::V79).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for path in [
            &legacy::EVM_OUTBOX_QUEUE_PATH,
            &legacy::COMMON_OUTBOX_QUEUE_PATH,
        ] {
            assert!(host.store_has(path).unwrap().is_none());
        }
    }

    /// V80 moves each big map to its own keyspace under `/tez/big_maps`,
    /// bytes unchanged, and keeps the next-ID counter in `/tez/tez_accounts`.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn v80_migration_moves_the_big_maps_to_their_keyspaces() {
        let mut host = MockKernelHost::default();
        let next_id = Key::from_static(b"/big_map/next_id");
        let entries: [(i64, &str, &[u8]); 6] = [
            (0, "/key_type", b"\x03\x5b"),
            (0, "/value_type", b"\x03\x68"),
            (0, "/total_bytes", b"\x2a"),
            (0, "/0011aabb", b"value"),
            (1, "/key_type", b"\x03\x5b"),
            (-1, "/key_type", b"\x03\x5b"),
        ];
        let old_key = |id, key| Key::try_from(format!("/big_map/{id}{key}")).unwrap();
        let mut accounts = host
            .load_or_create("/tez/tez_accounts".parse().unwrap())
            .unwrap();
        accounts.set(&next_id, [2]).unwrap();
        for (id, key, bytes) in entries {
            accounts.set(&old_key(id, key), bytes).unwrap();
        }

        for _ in 0..2 {
            let status = run_step(&mut host, StorageVersion::V80).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            for (id, key, bytes) in entries {
                let map = host
                    .load_or_create(format!("/tez/big_maps/{id}").try_into().unwrap())
                    .unwrap();
                assert_eq!(
                    map.get(&Key::from_bytes(key.as_bytes()).unwrap())
                        .as_deref(),
                    Some(bytes)
                );
                assert!(!accounts.contains(&old_key(id, key)));
            }
            assert_eq!(accounts.get(&next_id).unwrap(), [2]);
            assert!(host
                .store_has(&RefPath::assert_from(b"/tez/big_maps/next_id"))
                .unwrap()
                .is_none());
        }
    }

    /// V80 keeps the counter on a chain whose big maps were all removed.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn v80_migration_keeps_the_counter_without_big_maps() {
        let mut host = MockKernelHost::default();
        let next_id = Key::from_static(b"/big_map/next_id");
        let mut accounts = host
            .load_or_create("/tez/tez_accounts".parse().unwrap())
            .unwrap();
        accounts.set(&next_id, [5]).unwrap();

        let status = run_step(&mut host, StorageVersion::V80).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert_eq!(accounts.get(&next_id).unwrap(), [5]);
        assert!(host
            .store_has(&RefPath::assert_from(b"/tez/big_maps"))
            .unwrap()
            .is_none());
        assert!(host
            .store_has(&RefPath::assert_from(b"/tez/big_map_next_id_v80"))
            .unwrap()
            .is_none());
    }

    /// V80 is a no-op on a chain that never created a big map.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn v80_migration_is_safe_when_absent() {
        let mut host = MockKernelHost::default();

        let status = run_step(&mut host, StorageVersion::V80).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert!(host
            .store_has(&RefPath::assert_from(b"/tez/big_maps"))
            .unwrap()
            .is_none());
    }

    /// After V80, the runtime reads the moved maps through their keyspaces.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn v80_migration_leaves_the_big_maps_readable_through_their_keyspaces() {
        use tezos_evm_runtime::runtime_keyspaces::{BigMapKeyspaceId, RuntimeKeyspaces};
        use tezos_smart_rollup_keyspace::{Key, KeySpace};

        let mut host = MockKernelHost::default();
        host.load_or_create("/tez/tez_accounts".parse().unwrap())
            .unwrap()
            .set(&Key::from_static(b"/big_map/7/total_bytes"), b"total")
            .unwrap();
        run_step(&mut host, StorageVersion::V80).unwrap();

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let map = rk.big_map(&BigMapKeyspaceId(7)).unwrap();
        assert_eq!(
            map.get(&Key::from_static(b"/total_bytes")).as_deref(),
            Some(&b"total"[..])
        );
    }
}
