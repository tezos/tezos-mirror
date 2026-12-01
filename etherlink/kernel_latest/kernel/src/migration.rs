// SPDX-FileCopyrightText: 2023 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2024 Trilitech <contact@trili.tech>
//
// SPDX-License-Identifier: MIT

use crate::error::Error;
use crate::storage::{read_evm_chain_id, StorageVersion};
use anyhow::Context;
use revm_etherlink::storage::block::BLOCKS_STORED;
use rlp::{DecoderError, Rlp};
use tezos_ethereum::rlp_helpers::{check_list, decode_field};
use tezos_evm_logging::{log, Level::*};
use tezos_evm_runtime::runtime_keyspaces::EVM_WORLD_STATE_ROOT_PATH;
use tezos_smart_rollup::storage::path::RefPath;
use tezos_smart_rollup_host::path::{concat, OwnedPath};
use tezos_smart_rollup_host::runtime::{RuntimeError, ValueType};
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_keyspace::KeySpace;
use tezos_storage::read_u256_le;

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

#[allow(dead_code)]
pub fn allow_path_not_found(res: Result<(), RuntimeError>) -> Result<(), RuntimeError> {
    match res {
        Ok(()) => Ok(()),
        Err(RuntimeError::PathNotFound) => Ok(()),
        Err(err) => Err(err),
    }
}

mod legacy {
    use super::*;
    use num_traits::FromPrimitive;

    pub const TMP_NEXT_BLUEPRINT_PATH: RefPath =
        RefPath::assert_from(b"/__tmp_next_blueprint_path");

    // Every kernel so far keeps the copy of its block under this path.
    pub const SAFE_COPY_PATH: RefPath = RefPath::assert_from(b"/tmp");

    const STORAGE_VERSION_PATH: RefPath = RefPath::assert_from(b"/base/storage_version");

    const ENABLE_TEZOS_RUNTIME_PATH: RefPath =
        RefPath::assert_from(b"/base/feature_flags/enable_tezos_runtime");

    pub const CHUNKED_TRANSACTIONS_PATH: RefPath =
        RefPath::assert_from(b"/chunked_transactions");

    pub const BASE_CHUNKED_TRANSACTIONS_PATH: RefPath =
        RefPath::assert_from(b"/base/chunked_transactions");

    pub const EVM_BACKLOG_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/fees/backlog");

    pub const EVM_BACKLOG_TIMESTAMP_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/fees/last_timestamp");

    pub const COMMON_BACKLOG_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/fees/backlog");

    pub const COMMON_BACKLOG_TIMESTAMP_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/fees/last_timestamp");

    pub const BASE_CURRENT_BLOCK_HEADER_PATH: RefPath =
        RefPath::assert_from(b"/base/current_block_header");

    pub const COMMON_CURRENT_BLOCK_HEADER_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/current_block_header");

    pub const EVM_SEQUENCER_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/sequencer");

    pub const COMMON_SEQUENCER_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer");

    pub const EVM_SEQUENCER_UPGRADE_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/sequencer_upgrade");

    pub const COMMON_SEQUENCER_UPGRADE_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer_upgrade");

    pub const EVM_SEQUENCER_KEY_CHANGE_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/sequencer_key_change");

    pub const COMMON_SEQUENCER_KEY_CHANGE_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer_key_change");

    pub const EVM_SEQUENCER_CHANGE_COUNTER_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/sequencer_change_counter");

    pub const COMMON_SEQUENCER_CHANGE_COUNTER_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer_change_counter");

    pub const EVM_SEQUENCER_GOVERNANCE_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/sequencer_governance");

    pub const COMMON_SEQUENCER_GOVERNANCE_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer_governance");

    pub const EVM_SEQUENCER_POOL_ADDRESS_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/sequencer_pool_address");

    pub const COMMON_SEQUENCER_POOL_ADDRESS_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer_pool_address");

    pub const EVM_TICKETER_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/ticketer");

    pub const COMMON_TICKETER_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/ticketer");

    pub const DELAYED_INBOX_META_PATH: RefPath =
        RefPath::assert_from(b"/base/delayed-inbox/meta");

    pub const EVM_OUTBOX_QUEUE_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/__outbox_queue");

    pub const COMMON_OUTBOX_QUEUE_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/__outbox_queue");

    pub fn migration_read_storage_version(
        host: &impl StorageV1,
    ) -> Result<StorageVersion, Error> {
        let bytes =
            host.store_read(&STORAGE_VERSION_PATH, 0, std::mem::size_of::<u64>())?;
        let slice: [u8; 8] =
            bytes[..].try_into().map_err(|_| Error::InvalidConversion)?;
        FromPrimitive::from_u64(u64::from_le_bytes(slice)).ok_or(Error::InvalidConversion)
    }

    pub fn migration_store_storage_version(
        host: &mut impl StorageV1,
        storage_version: StorageVersion,
    ) -> Result<(), Error> {
        let storage_version = u64::from(storage_version);
        host.store_write_all(&STORAGE_VERSION_PATH, &storage_version.to_le_bytes())?;
        Ok(())
    }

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

    pub fn migration_enable_tezos_runtime(host: &impl StorageV1) -> bool {
        matches!(
            host.store_has(&ENABLE_TEZOS_RUNTIME_PATH),
            Ok(Some(ValueType::Value | ValueType::ValueWithSubtree))
        )
    }
}

fn migrate_to<Host>(
    host: &mut Host,
    version: StorageVersion,
) -> anyhow::Result<MigrationStatus>
where
    Host: StorageV1,
{
    log!(Info, "Migrating to {:?}", version);
    match version {
        StorageVersion::V47 => Ok(MigrationStatus::Done),
        StorageVersion::V48 => {
            // Clean remaining leftover block indexes from V41.
            if let Ok(current_number) = read_u256_le(
                host,
                &RefPath::assert_from(b"/evm/world_state/blocks/current/number"),
            ) {
                let last_to_keep = current_number.as_u64().saturating_sub(BLOCKS_STORED);
                let paths_indexed_blocks = concat(
                    &EVM_WORLD_STATE_ROOT_PATH,
                    &RefPath::assert_from(b"/indexes/blocks"),
                )?;
                // We keep the last BLOCKS_STORED block hashes.
                let mut block_hashes: Vec<(OwnedPath, Vec<u8>)> =
                    Vec::with_capacity(BLOCKS_STORED.try_into().unwrap_or(256));
                for i in last_to_keep..=current_number.as_u64() {
                    let path: Vec<u8> = format!("/{i}").into();
                    let owned_path = RefPath::assert_from(&path);
                    let read_path = concat(&paths_indexed_blocks, &owned_path)?;
                    match host.store_read_all(&read_path) {
                        Ok(hash) => {
                            block_hashes.push((read_path, hash));
                            Ok(())
                        }
                        Err(RuntimeError::PathNotFound) => Ok(()),
                        Err(err) => Err(err),
                    }?;
                }

                // We dump all the remaining block hashes.
                allow_path_not_found(host.store_delete(&paths_indexed_blocks))?;

                // We rewrite the last BLOCKS_STORED block hashes.
                for (path, hash) in block_hashes {
                    host.store_write_all(&path, &hash)?;
                }
            }
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V49 => {
            // Starting version 49, blueprints from the sequencer can
            // have a version field
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V50 => {
            // Starting version 50, the kernel produce blocks for Michelson Runtime
            // when TezosX feature is activated.

            Ok(MigrationStatus::Done)
        }
        StorageVersion::V51 => {
            // Starting version 51, the sequencer upgrade is stored in the world state, and the sequencer key
            // is also stored in the world state. We move them from their legacy location to the new one.
            let legacy_sequencer_upgrade =
                RefPath::assert_from(b"/evm/sequencer_upgrade");
            let legacy_sequencer_key = RefPath::assert_from(b"/evm/sequencer");

            // Both paths are optional: the sequencer upgrade only exists when a
            // governance upgrade is pending, and the sequencer key is absent in
            // proxy mode or after a governance removal.
            allow_path_not_found(host.store_move(
                &legacy_sequencer_upgrade,
                &RefPath::assert_from(b"/evm/world_state/sequencer_upgrade"),
            ))?;
            allow_path_not_found(host.store_move(
                &legacy_sequencer_key,
                &RefPath::assert_from(b"/evm/world_state/sequencer"),
            ))?;

            Ok(MigrationStatus::Done)
        }
        StorageVersion::V52 => {
            // Phase 1 of the durable storage reorganization: move IPC
            // paths from root-level locations to /base/ prefix.
            // Note: tezosx paths (__simulation, tezosx_entrypoints) are
            // not in production and do not need migration.
            allow_path_not_found(host.store_move(
                &RefPath::assert_from(b"/__evm_node"),
                &RefPath::assert_from(b"/base/__evm_node"),
            ))?;
            allow_path_not_found(host.store_move(
                &RefPath::assert_from(b"/__delayed_input"),
                &RefPath::assert_from(b"/base/__delayed_input"),
            ))?;
            allow_path_not_found(host.store_move(
                &RefPath::assert_from(b"/__backup_kernel"),
                &RefPath::assert_from(b"/base/__backup_kernel"),
            ))?;
            allow_path_not_found(host.store_move(
                &RefPath::assert_from(b"/__tmp"),
                &RefPath::assert_from(b"/base/__tmp"),
            ))?;

            // Clean up dead migration artifact from V23.
            allow_path_not_found(host.store_delete(&legacy::TMP_NEXT_BLUEPRINT_PATH))?;

            Ok(MigrationStatus::Done)
        }
        StorageVersion::V53 => {
            // Starting version 53, the EVM node uses the TezosX
            // envelope format (List [runtime_id, inner_transaction]).
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V54 => {
            // Phase 2 of the durable storage reorganization: move
            // governance / sequencing / config paths from /evm/ to
            // /base/.
            //
            // Move paths from /evm/ to /base/. /base/blueprints is kept as
            // a pure blueprint subtree (no config scalars nested inside),
            // so that a future wholesale delete of /base/blueprints (e.g.
            // Irmin slim-commit) can safely discard it.
            let moves: &[(&[u8], &[u8])] = &[
                (b"/evm/blueprints", b"/base/blueprints"),
                (
                    b"/evm/max_blueprint_lookahead_in_seconds",
                    b"/base/max_blueprint_lookahead_in_seconds",
                ),
                (
                    b"/evm/max_delayed_inbox_blueprint_length",
                    b"/base/max_delayed_inbox_blueprint_length",
                ),
                (b"/evm/kernel_version", b"/base/kernel_version"),
                (b"/evm/kernel_root_hash", b"/base/kernel_root_hash"),
                (b"/evm/kernel_upgrade", b"/base/kernel_upgrade"),
                (b"/evm/logging_verbosity", b"/base/logging_verbosity"),
                (b"/evm/l1_level", b"/base/l1_level"),
                (b"/evm/messages", b"/base/messages"),
                (b"/evm/admin", b"/base/admin"),
                (b"/evm/kernel_governance", b"/base/kernel_governance"),
                (
                    b"/evm/kernel_security_governance",
                    b"/base/kernel_security_governance",
                ),
                (b"/evm/delayed_bridge", b"/base/delayed_bridge"),
                (b"/evm/remove_whitelist", b"/base/remove_whitelist"),
                (
                    b"/evm/maximum_allowed_ticks",
                    b"/base/maximum_allowed_ticks",
                ),
                (b"/evm/dal_slots", b"/base/dal_slots"),
                (
                    b"/evm/dal_publishers_whitelist",
                    b"/base/dal_publishers_whitelist",
                ),
                (
                    b"/evm/delayed_inbox_timeout",
                    b"/base/delayed_inbox_timeout",
                ),
                (
                    b"/evm/delayed_inbox_min_levels",
                    b"/base/delayed_inbox_min_levels",
                ),
                (b"/evm/current_block_header", b"/base/current_block_header"),
                // Subtrees
                (b"/evm/delayed-inbox", b"/base/delayed-inbox"),
                (b"/evm/info_per_level", b"/base/info_per_level"),
                (b"/evm/chain_configurations", b"/base/chain_configurations"),
                // Renamed: events -> rollup_events
                (b"/evm/events", b"/base/rollup_events"),
                (b"/evm/keep_events", b"/base/keep_rollup_events"),
            ];
            for (old, new) in moves {
                allow_path_not_found(
                    host.store_move(
                        &RefPath::assert_from(old),
                        &RefPath::assert_from(new),
                    ),
                )?;
            }

            Ok(MigrationStatus::Done)
        }
        StorageVersion::V55 => {
            // Phase 3 of the durable storage reorganization: consolidate
            // all feature flags under /base/feature_flags/.
            //
            // - Move the 5 flags at /evm/feature_flags/* (outside safe
            //   storage) by moving the whole subtree.
            // - Drop the 3 flags at /evm/world_state/feature_flags/
            //   (enable_revm, enable_fast_withdrawal,
            //   enable_fast_fa_withdrawal): none is read by
            //   kernel_latest. revm and the fast-withdrawal code paths
            //   became unconditional in pre-Farfadet kernels, so there
            //   is no live data worth migrating.

            // Move the /evm/feature_flags subtree wholesale.
            allow_path_not_found(host.store_move(
                &RefPath::assert_from(b"/evm/feature_flags"),
                &RefPath::assert_from(b"/base/feature_flags"),
            ))?;

            // Drop dead flags rather than migrating them.
            let legacy_drops: &[&[u8]] = &[
                b"/evm/world_state/feature_flags/enable_revm",
                b"/evm/world_state/feature_flags/enable_fast_withdrawal",
                b"/evm/world_state/feature_flags/enable_fast_fa_withdrawal",
            ];
            for path in legacy_drops {
                allow_path_not_found(host.store_delete(&RefPath::assert_from(path)))?;
            }

            Ok(MigrationStatus::Done)
        }
        StorageVersion::V56 => {
            // L2-1296: clear the persisted balance of TEZOSX_CALLER_ADDRESS
            // (0x7e20580000000000000000000000000000000001) on networks that
            // run the Michelson runtime.
            //
            // Earlier kernels funded the internal TezosX caller used by
            // `ensure_alias` by writing `U256::MAX` to durable storage,
            // because they assumed REVM's pre-flight balance check would
            // require a positive balance. The surrounding `run_transaction`
            // is `TransactionOrigin::CrossRuntime` so its EVM journal is
            // never committed: only the manual storage write persisted, and
            // the address ended up showing balance ≈ 2^256 - 1 on
            // Blockscout. The funding has been removed (gas_price = 0 and
            // value = 0 mean no balance is required); this migration
            // discards the residue from networks that already imprinted it.
            //
            // We restrict the cleanup to TezosX networks because
            // TEZOSX_CALLER_ADDRESS is only ever written to by
            // `init_tezosx_alias`, which is unreachable when
            // `enable_tezos_runtime` is unset.
            let tezos_runtime_enabled = legacy::migration_enable_tezos_runtime(host);
            if tezos_runtime_enabled {
                // The internal caller has no nonce / code / storage to
                // preserve, only the manually-written `info` (and a
                // possible legacy `/balance` path). Drop the whole subtree
                // so subsequent reads fall back to `AccountInfo::default()`
                // (balance = 0, nonce = 0, empty code). Paths are spelled
                // out: a migration must keep addressing what the storage
                // held when it ran, whatever the live constants become.
                const INFO_PATH: RefPath = RefPath::assert_from(
                    b"/evm/eth_accounts/7e20580000000000000000000000000000000001/info",
                );
                allow_path_not_found(host.store_delete(&INFO_PATH))?;
                // Legacy per-field layout used by very old kernels.
                const LEGACY_BALANCE_PATH: RefPath = RefPath::assert_from(
                    b"/evm/world_state/eth_accounts/7e20580000000000000000000000000000000001/balance",
                );
                allow_path_not_found(host.store_delete(&LEGACY_BALANCE_PATH))?;
                Ok(MigrationStatus::Done)
            } else {
                Ok(MigrationStatus::None)
            }
        }
        StorageVersion::V57 => {
            // Phase 5.5 of the durable storage reorganization: move the
            // two Michelson-runtime activation slots that slipped past
            // the Phase 1–6 keyspace reorg under /tez/world_state/.
            //
            // TezosX-only paths: target_sunrise_level is written by the
            // installer when scheduling a Michelson activation, and
            // sunrise_level is written by the kernel at the sunrise
            // block. Mainnet has neither path. Gate on
            // [enable_tezos_runtime] so we skip cleanly there.
            let tezos_runtime_enabled = legacy::migration_enable_tezos_runtime(host);
            if tezos_runtime_enabled {
                let moves: &[(&[u8], &[u8])] = &[
                    (
                        b"/evm/michelson_runtime/target_sunrise_level",
                        b"/tez/world_state/michelson_runtime/target_sunrise_level",
                    ),
                    (
                        b"/evm/michelson_runtime/sunrise_level",
                        b"/tez/world_state/michelson_runtime/sunrise_level",
                    ),
                ];
                for (old, new) in moves {
                    allow_path_not_found(host.store_move(
                        &RefPath::assert_from(old),
                        &RefPath::assert_from(new),
                    ))?;
                }
                // Drop the now-empty /evm/michelson_runtime parent so
                // /evm/ doesn't keep a stale subtree.
                allow_path_not_found(
                    host.store_delete(&RefPath::assert_from(b"/evm/michelson_runtime")),
                )?;
                Ok(MigrationStatus::Done)
            } else {
                Ok(MigrationStatus::None)
            }
        }
        StorageVersion::V58 => {
            // Phase 6 of the durable storage reorganization: move the
            // remaining EVM config scalars under /evm/world_state/, and
            // reorganize the block-index path so /evm/world_state/indexes/
            // disappears.
            //
            // /evm/sequencer_key_change is already at /evm/world_state/.
            // /evm/simulation_result and /evm/trace are not migrated here —
            // they remain at their legacy paths.
            let moves: &[(&[u8], &[u8])] = &[
                (b"/evm/chain_id", b"/evm/world_state/chain_id"),
                (b"/evm/evm_version", b"/evm/world_state/evm_version"),
                (
                    b"/evm/sequencer_governance",
                    b"/evm/world_state/sequencer_governance",
                ),
                (
                    b"/evm/sequencer_pool_address",
                    b"/evm/world_state/sequencer_pool_address",
                ),
                (
                    b"/evm/maximum_gas_per_transaction",
                    b"/evm/world_state/maximum_gas_per_transaction",
                ),
                // Internal reorg: move the contents of indexes/blocks/
                // under blocks/indexes/. We move /evm/world_state/indexes/blocks
                // (not /evm/world_state/indexes) to avoid an extra blocks/
                // nesting at the destination.
                (
                    b"/evm/world_state/indexes/blocks",
                    b"/evm/world_state/blocks/indexes",
                ),
            ];
            for (old, new) in moves {
                allow_path_not_found(
                    host.store_move(
                        &RefPath::assert_from(old),
                        &RefPath::assert_from(new),
                    ),
                )?;
            }
            // Drop the now-empty /evm/world_state/indexes parent.
            allow_path_not_found(
                host.store_delete(&RefPath::assert_from(b"/evm/world_state/indexes")),
            )?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V59 => {
            // Phase 7: isolate EVM accounts into /evm/eth_accounts/.
            // Order is load-bearing, do not alphabetise: the eth_accounts
            // move overwrites the destination subtree, so it must run
            // before eth_codes is placed at /evm/eth_accounts/eth_codes.
            let moves: &[(&[u8], &[u8])] = &[
                (b"/evm/world_state/eth_accounts", b"/evm/eth_accounts"),
                (
                    b"/evm/world_state/eth_codes",
                    b"/evm/eth_accounts/eth_codes",
                ),
            ];
            for (old, new) in moves {
                allow_path_not_found(
                    host.store_move(
                        &RefPath::assert_from(old),
                        &RefPath::assert_from(new),
                    ),
                )?;
            }
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V60 => {
            // Phase 7.5: simulation & trace IPC moved under /base/.
            // No store_move needed — every affected path
            // (`/evm/simulation_result`, `/evm/simulation_http_traces`,
            // `/evm/trace/input`, `/evm/world_state/__http_trace/traces`,
            // `/tez/world_state/simulation_result`) is ephemeral IPC,
            // populated only inside `simulate_and_read*` host calls and
            // never persisted across rollup blocks. The version bump is
            // sufficient.
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V61 => {
            // L2-1526: seed the shared Michelson alias implementation at
            // /tez/tez_accounts/tezosx/__system__/alias_implementation for
            // networks that already activated the Michelson runtime (the
            // activation-time seeding only fires on fresh activations). The
            // slot receives the forwarder code every alias already runs, so
            // this is a semantic no-op; it just gives existing aliases a single
            // shared implementation to resolve to. Idempotent.
            //
            // The path and code are frozen here as literals rather than read
            // from the live constants: a migration can run long after it was
            // written, so it must keep writing these exact bytes even if the
            // live `ALIAS_IMPLEMENTATION_KEY` / `forwarder_code()` change later
            // (migration discipline).
            const ALIAS_IMPLEMENTATION_PATH: RefPath = RefPath::assert_from(
                b"/tez/tez_accounts/tezosx/__system__/alias_implementation",
            );
            const FORWARDER_CODE_HEX_V61: &str = "02000000740500036c0501036805020200000065031703210743036e01000000244b5431386f444a4a4b584d4b68664531625375415047703932705963775644697173507705550368072f02000000120743036801000000076761746577617903270200000000031505700002034d053d036d034c031b0342";
            let tezos_runtime_enabled = legacy::migration_enable_tezos_runtime(host);
            if tezos_runtime_enabled {
                if host.store_has(&ALIAS_IMPLEMENTATION_PATH)?.is_none() {
                    let code = hex::decode(FORWARDER_CODE_HEX_V61)?;
                    host.store_write_all(&ALIAS_IMPLEMENTATION_PATH, &code)?;
                }
                Ok(MigrationStatus::Done)
            } else {
                Ok(MigrationStatus::None)
            }
        }
        StorageVersion::V62 => {
            // Michelson blocks move from /tez/world_state/tez_blocks up to the
            // world-state root /tez/world_state (mirroring the EVM layout).
            // Move the existing block subtrees so a network that already
            // produced Michelson blocks keeps them across the upgrade; the
            // moves are no-ops (path not found) on a network that never
            // activated the Michelson runtime.
            let moves: &[(&[u8], &[u8])] = &[
                (
                    b"/tez/world_state/tez_blocks/blocks",
                    b"/tez/world_state/blocks",
                ),
                (
                    b"/tez/world_state/tez_blocks/live_blocks",
                    b"/tez/world_state/live_blocks",
                ),
                (
                    b"/tez/world_state/tez_blocks/current_chain_header",
                    b"/tez/world_state/current_chain_header",
                ),
            ];
            for (old, new) in moves {
                allow_path_not_found(
                    host.store_move(
                        &RefPath::assert_from(old),
                        &RefPath::assert_from(new),
                    ),
                )?;
            }
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V63 => {
            const ENABLE_TEZOS_RUNTIME_V63: RefPath =
                RefPath::assert_from(b"/base/feature_flags/enable_tezos_runtime");
            host.store_write(&ENABLE_TEZOS_RUNTIME_V63, &[], 0)?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V64 => {
            // Starting version 64, the kernel exposes the `tezosx_run_code`
            // entrypoint. No data to migrate: the version is the signal the
            // node gates the entrypoint on.
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V65 => {
            // Starting version 65, the `callTracer` accounts the
            // transaction's intrinsic gas on the top-level frame only. No
            // data to migrate: the version is the signal that tells the node
            // whether the traces a kernel produces need correcting.
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V66 => {
            // The Michelson-runtime activation level moves into the `/base`
            // keyspace, so `ExperimentalFeatures::read_from_storage` can
            // read it alongside the other feature flags without a raw
            // `StorageV1` host. Gated on `enable_tezos_runtime`, like the
            // other Michelson-runtime migrations above (V57, V61): a no-op
            // wherever that flag isn't set.
            let tezos_runtime_enabled = legacy::migration_enable_tezos_runtime(host);
            if tezos_runtime_enabled {
                allow_path_not_found(host.store_move(
                    &RefPath::assert_from(
                        b"/tez/world_state/michelson_runtime/target_sunrise_level",
                    ),
                    &RefPath::assert_from(
                        b"/base/michelson_runtime_target_sunrise_level",
                    ),
                ))?;
                Ok(MigrationStatus::Done)
            } else {
                Ok(MigrationStatus::None)
            }
        }
        StorageVersion::V67 => {
            // Starting version 67, the EVM alias of a tz1/tz2/tz3 account is
            // its recoverable alias (RFC-26051), and the kernel exposes the
            // `tezosx_compute_alias` entrypoint. No data to migrate: the
            // version is the signal the node gates the entrypoint on.
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V68 => {
            // Enable the Michelson runtime gas refund.
            const ENABLE_MICHELSON_GAS_REFUND_V68: RefPath =
                RefPath::assert_from(b"/base/feature_flags/enable_michelson_gas_refund");
            host.store_write(&ENABLE_MICHELSON_GAS_REFUND_V68, &[], 0)?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V69 => {
            // The proxy inbox reassembles chunked transactions in the `/base` keyspace.
            allow_path_not_found(host.store_move(
                &legacy::CHUNKED_TRANSACTIONS_PATH,
                &legacy::BASE_CHUNKED_TRANSACTIONS_PATH,
            ))?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V70 => {
            // The `debug_trace*` and `http_trace*` output only exists on the
            // throwaway states of replays and simulations: nothing to move.
            Ok(MigrationStatus::Done)
        }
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
            allow_path_not_found(
                host.store_move(&legacy::EVM_BACKLOG_PATH, &legacy::COMMON_BACKLOG_PATH),
            )?;
            allow_path_not_found(host.store_move(
                &legacy::EVM_BACKLOG_TIMESTAMP_PATH,
                &legacy::COMMON_BACKLOG_TIMESTAMP_PATH,
            ))?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V74 => {
            // The current block header is block state of both runtimes.
            allow_path_not_found(host.store_move(
                &legacy::BASE_CURRENT_BLOCK_HEADER_PATH,
                &legacy::COMMON_CURRENT_BLOCK_HEADER_PATH,
            ))?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V75 => {
            // The sequencer state is chain state of both runtimes; each key may be absent.
            for (from, to) in [
                (&legacy::EVM_SEQUENCER_PATH, &legacy::COMMON_SEQUENCER_PATH),
                (
                    &legacy::EVM_SEQUENCER_UPGRADE_PATH,
                    &legacy::COMMON_SEQUENCER_UPGRADE_PATH,
                ),
                (
                    &legacy::EVM_SEQUENCER_KEY_CHANGE_PATH,
                    &legacy::COMMON_SEQUENCER_KEY_CHANGE_PATH,
                ),
                (
                    &legacy::EVM_SEQUENCER_CHANGE_COUNTER_PATH,
                    &legacy::COMMON_SEQUENCER_CHANGE_COUNTER_PATH,
                ),
                (
                    &legacy::EVM_SEQUENCER_GOVERNANCE_PATH,
                    &legacy::COMMON_SEQUENCER_GOVERNANCE_PATH,
                ),
            ] {
                allow_path_not_found(host.store_move(from, to))?;
            }
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V76 => {
            // The pool address is configuration of both runtimes.
            allow_path_not_found(host.store_move(
                &legacy::EVM_SEQUENCER_POOL_ADDRESS_PATH,
                &legacy::COMMON_SEQUENCER_POOL_ADDRESS_PATH,
            ))?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V77 => {
            // Moves the ticketer; a network without bridge has none.
            allow_path_not_found(
                host.store_move(
                    &legacy::EVM_TICKETER_PATH,
                    &legacy::COMMON_TICKETER_PATH,
                ),
            )?;
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V78 => {
            // The meta of the delayed inbox keeps the front and back pointers
            // of the list and drops the prefix before them.
            let meta = match host.store_read_all(&legacy::DELAYED_INBOX_META_PATH) {
                Ok(meta) => meta,
                Err(RuntimeError::PathNotFound) => return Ok(MigrationStatus::Done),
                Err(err) => return Err(err.into()),
            };
            match legacy::migration_delayed_inbox_pointers(&meta)
                .context("invalid delayed inbox meta")?
            {
                Some(pointers) => {
                    host.store_write_all(&legacy::DELAYED_INBOX_META_PATH, pointers)?
                }
                // An empty list has no meta.
                None => host.store_delete_value(&legacy::DELAYED_INBOX_META_PATH)?,
            }
            Ok(MigrationStatus::Done)
        }
        StorageVersion::V79 => {
            // Both runtimes write the withdrawal outbox queue, which moves to `/common_world_state`.
            allow_path_not_found(host.store_move(
                &legacy::EVM_OUTBOX_QUEUE_PATH,
                &legacy::COMMON_OUTBOX_QUEUE_PATH,
            ))?;
            Ok(MigrationStatus::Done)
        }
    }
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
fn migration<Host>(host: &mut Host) -> anyhow::Result<MigrationStatus>
where
    Host: StorageV1,
{
    match legacy::migration_read_storage_version(host)?.next() {
        Some(next_version) => {
            // No safe copy of the previous kernel outlives a storage version step.
            allow_path_not_found(host.store_delete(&legacy::SAFE_COPY_PATH))?;
            let status = migrate_to(host, next_version)?;

            // Record the migration was applied. Even if the migration for `next_version` returns
            // `None`, we consider it done. A good use case for `None` is for instance for a
            // migration that does not apply to the current network.
            if status != MigrationStatus::InProgress {
                legacy::migration_store_storage_version(host, next_version)?;
                // `InProgress` so that we reboot and try apply the next migration, if any.
                return Ok(MigrationStatus::InProgress);
            }

            Ok(status)
        }
        None => Ok(MigrationStatus::None),
    }
}

pub fn storage_migration<Host>(host: &mut Host) -> Result<MigrationStatus, Error>
where
    Host: StorageV1,
{
    let migration_result = migration(host);
    migration_result.map_err(Error::MigrationFailed)
}

#[cfg(test)]
mod tests {
    #![allow(clippy::disallowed_methods)]
    use super::*;
    use crate::delayed_inbox::{Hash, DELAYED_INBOX_KEY};
    use crate::linked_list::LinkedList;
    use crate::outbox_queue::flush_outbox_queue;
    use crate::outbox_queue::tests::{message, output};
    use revm::primitives::U256 as AlloyU256;
    use revm_etherlink::precompiles::constants::TEZOSX_CALLER_ADDRESS;
    use revm_etherlink::storage::world_state_handler::{AccountInfo, StorageAccount};
    use rlp::{encode, RlpStream, NULL_RLP};
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::MockRuntimeKeyspaces;
    use tezos_smart_rollup::outbox::OutboxQueue as SdkOutboxQueue;
    use tezos_smart_rollup_keyspace::KeySpaceLoader;

    /// L2-1296: the V56 migration must drop the persisted balance of
    /// [`TEZOSX_CALLER_ADDRESS`] on networks where the Michelson runtime
    /// has been enabled.
    #[test]
    fn v56_migration_clears_tezosx_caller_balance_on_tezosx_networks() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let host = rk.host_mut();

        // Mark this host as a TezosX network — the migration is gated on
        // [`enable_tezos_runtime`] reading [`ValueType::Value`] at this
        // path.
        host.store_write_all(&crate::storage::ENABLE_TEZOS_RUNTIME, &[1u8])
            .unwrap();

        // Reproduce the bug state: write a `U256::MAX` balance to the
        // internal caller's `info` path the way pre-fix kernels did via
        // `set_info_without_code`.
        let mut account = StorageAccount::from_address(&TEZOSX_CALLER_ADDRESS).unwrap();
        account
            .set_info_without_code(
                rk.eth_accounts_mut(),
                AccountInfo {
                    balance: AlloyU256::MAX,
                    nonce: 0,
                    code_hash: revm::primitives::B256::ZERO,
                    ..AccountInfo::default()
                },
            )
            .unwrap();
        // Sanity: the bug state is observable before the migration.
        let info_before = account.info(rk.eth_accounts_mut()).unwrap();
        assert_eq!(info_before.balance, AlloyU256::MAX);

        // Run the V56 step directly. We dispatch via `migrate_to` rather
        // than the full `migration` pipeline so the assertion is scoped
        // to V56's behaviour and is not affected by other version steps.
        let status = migrate_to(rk.host_mut(), StorageVersion::V56).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        // After migration the `info` path is gone: reading it must fall
        // back to `AccountInfo::default()` (balance 0, nonce 0, empty
        // code), which is what RPC consumers see as a "non-existent"
        // account.
        let info_after = account.info(rk.eth_accounts_mut()).unwrap();
        assert_eq!(info_after.balance, AlloyU256::ZERO);
        assert_eq!(info_after.nonce, 0);
    }

    /// L2-1296: the V56 migration must be a no-op on non-TezosX networks
    /// (TEZOSX_CALLER_ADDRESS is only ever written by code that runs
    /// under `enable_tezos_runtime`, so there is nothing to clean up
    /// elsewhere — and we don't want to touch unrelated state).
    #[test]
    fn v56_migration_is_a_no_op_on_non_tezosx_networks() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        // Do NOT set ENABLE_TEZOS_RUNTIME.

        let status = migrate_to(rk.host_mut(), StorageVersion::V56).unwrap();
        assert!(matches!(status, MigrationStatus::None));

        // The caller account info path must remain absent (the migration
        // must not have created one as a side effect of the no-op).
        let account = StorageAccount::from_address(&TEZOSX_CALLER_ADDRESS).unwrap();
        assert!(account
            .info_without_migration(rk.eth_accounts())
            .unwrap()
            .is_none());
    }

    /// L2-1526: the V61 migration seeds the shared Michelson alias
    /// implementation on networks where the Michelson runtime is enabled.
    ///
    /// The expected durable path is spelled out as a literal here on purpose:
    /// a migration is a frozen historical record and must keep targeting these
    /// exact bytes even if the live path constant is later moved or renamed
    /// (etherlink/AGENTS.md migration discipline). If this assertion ever
    /// drifts from the code, the migration — not the test — is wrong.
    #[test]
    fn v61_migration_seeds_alias_implementation_on_tezosx_networks() {
        const ALIAS_IMPLEMENTATION_PATH: RefPath = RefPath::assert_from(
            b"/tez/tez_accounts/tezosx/__system__/alias_implementation",
        );

        let mut host = MockKernelHost::default();
        host.store_write_all(&crate::storage::ENABLE_TEZOS_RUNTIME, &[1u8])
            .unwrap();

        // Absent before the migration.
        assert!(matches!(
            host.store_read_all(&ALIAS_IMPLEMENTATION_PATH),
            Err(RuntimeError::PathNotFound)
        ));

        let status = migrate_to(&mut host, StorageVersion::V61).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        // Seeded with exactly the forwarder bytes frozen in the V61 arm. We
        // assert against the frozen literal (not the live `forwarder_code()`)
        // so a future drift of the live constant cannot mask a divergence.
        const FORWARDER_CODE_HEX_V61: &str = "02000000740500036c0501036805020200000065031703210743036e01000000244b5431386f444a4a4b584d4b68664531625375415047703932705963775644697173507705550368072f02000000120743036801000000076761746577617903270200000000031505700002034d053d036d034c031b0342";
        let seeded = host.store_read_all(&ALIAS_IMPLEMENTATION_PATH).unwrap();
        assert_eq!(seeded, hex::decode(FORWARDER_CODE_HEX_V61).unwrap());
    }

    /// L2-1526: the V61 migration is a no-op on non-TezosX networks — it must
    /// not write the slot (the activation-time seeding covers those networks if
    /// they ever enable the runtime).
    #[test]
    fn v61_migration_is_a_no_op_on_non_tezosx_networks() {
        const ALIAS_IMPLEMENTATION_PATH: RefPath = RefPath::assert_from(
            b"/tez/tez_accounts/tezosx/__system__/alias_implementation",
        );

        let mut host = MockKernelHost::default();
        // Do NOT enable the Michelson runtime.

        let status = migrate_to(&mut host, StorageVersion::V61).unwrap();
        assert!(matches!(status, MigrationStatus::None));
        assert!(matches!(
            host.store_read_all(&ALIAS_IMPLEMENTATION_PATH),
            Err(RuntimeError::PathNotFound)
        ));
    }

    /// Sanity: the cleanup is safe even if the bug state was never
    /// imprinted (fresh TezosX network that activated post-fix).
    #[test]
    fn v56_migration_is_safe_when_no_bug_state_exists() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        rk.host_mut()
            .store_write_all(&crate::storage::ENABLE_TEZOS_RUNTIME, &[1u8])
            .unwrap();

        // No prior `set_info_without_code` write here, the account info
        // path doesn't exist before the migration runs.
        let account = StorageAccount::from_address(&TEZOSX_CALLER_ADDRESS).unwrap();
        assert!(account
            .info_without_migration(rk.eth_accounts())
            .unwrap()
            .is_none());

        let status = migrate_to(rk.host_mut(), StorageVersion::V56).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        // Still no info path: both deletes are wrapped in
        // `allow_path_not_found`.
        assert!(account
            .info_without_migration(rk.eth_accounts())
            .unwrap()
            .is_none());
    }

    /// Phase 5.5: V57 must move both Michelson-runtime activation
    /// paths from `/evm/michelson_runtime/...` to
    /// `/tez/world_state/michelson_runtime/...` on TezosX networks.
    #[test]
    fn v57_migration_moves_michelson_runtime_paths_on_tezosx_networks() {
        let mut host = MockKernelHost::default();
        host.store_write_all(&crate::storage::ENABLE_TEZOS_RUNTIME, &[1u8])
            .unwrap();

        let legacy_target =
            RefPath::assert_from(b"/evm/michelson_runtime/target_sunrise_level");
        let legacy_sunrise =
            RefPath::assert_from(b"/evm/michelson_runtime/sunrise_level");
        let new_target = RefPath::assert_from(
            b"/tez/world_state/michelson_runtime/target_sunrise_level",
        );
        let new_sunrise =
            RefPath::assert_from(b"/tez/world_state/michelson_runtime/sunrise_level");

        // Sentinel bytes so we can verify the values survive the move.
        let target_bytes = [0xAA; 32];
        let sunrise_bytes = [0xBB; 32];
        host.store_write_all(&legacy_target, &target_bytes).unwrap();
        host.store_write_all(&legacy_sunrise, &sunrise_bytes)
            .unwrap();

        let status = migrate_to(&mut host, StorageVersion::V57).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        // Legacy paths are gone.
        assert!(matches!(
            host.store_read_all(&legacy_target),
            Err(RuntimeError::PathNotFound)
        ));
        assert!(matches!(
            host.store_read_all(&legacy_sunrise),
            Err(RuntimeError::PathNotFound)
        ));
        // The legacy parent is dropped too.
        assert!(host
            .store_has(&RefPath::assert_from(b"/evm/michelson_runtime"))
            .unwrap()
            .is_none());

        // New paths hold the original bytes.
        assert_eq!(host.store_read_all(&new_target).unwrap(), target_bytes);
        assert_eq!(host.store_read_all(&new_sunrise).unwrap(), sunrise_bytes);
    }

    /// Phase 1 of the durable-storage reorg: V52 must move the EVM-node
    /// flag from [/__evm_node] to [/base/__evm_node].
    #[test]
    fn v52_migration_moves_evm_node_flag() {
        let mut host = MockKernelHost::default();
        let legacy = RefPath::assert_from(b"/__evm_node");
        let new = RefPath::assert_from(b"/base/__evm_node");

        host.store_write_all(&legacy, b"evm_node_sentinel").unwrap();

        let status = migrate_to(&mut host, StorageVersion::V52).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        // Source must be gone.
        assert!(host.store_has(&legacy).unwrap().is_none());
        // Destination must carry the original bytes.
        assert_eq!(host.store_read_all(&new).unwrap(), b"evm_node_sentinel");
    }

    /// V52 must tolerate a missing [/__evm_node] (the path is absent on
    /// rollup-node sequencers that never set the flag) — the
    /// [allow_path_not_found] wrapper must not propagate the error.
    #[test]
    fn v52_migration_is_safe_when_evm_node_flag_absent() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V52).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        // Nothing created as a side-effect.
        assert!(host
            .store_has(&RefPath::assert_from(b"/__evm_node"))
            .unwrap()
            .is_none());
        assert!(host
            .store_has(&RefPath::assert_from(b"/base/__evm_node"))
            .unwrap()
            .is_none());
    }

    /// Phase 5.5: V57 is a no-op on non-TezosX networks (mainnet has
    /// never written these paths).
    #[test]
    fn v57_migration_is_a_no_op_on_non_tezosx_networks() {
        let mut host = MockKernelHost::default();
        // Do NOT set ENABLE_TEZOS_RUNTIME.

        let status = migrate_to(&mut host, StorageVersion::V57).unwrap();
        assert!(matches!(status, MigrationStatus::None));
    }

    /// Phase 5.5: V57 is safe on a fresh TezosX network where neither
    /// path was ever written (covers the `allow_path_not_found`
    /// idempotency contract).
    #[test]
    fn v57_migration_is_safe_when_paths_are_absent() {
        let mut host = MockKernelHost::default();
        host.store_write_all(&crate::storage::ENABLE_TEZOS_RUNTIME, &[1u8])
            .unwrap();

        let status = migrate_to(&mut host, StorageVersion::V57).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        // No paths created as a side effect of the no-op moves.
        assert!(host
            .store_has(&RefPath::assert_from(b"/tez/world_state/michelson_runtime"))
            .unwrap()
            .is_none());
    }

    /// Phase 6 (V58): EVM config scalars and block-index are moved under
    /// /evm/world_state/.
    #[test]
    fn v58_migration_moves_evm_config_paths() {
        let mut host = MockKernelHost::default();

        let old_paths: &[&[u8]] = &[
            b"/evm/chain_id",
            b"/evm/evm_version",
            b"/evm/sequencer_governance",
            b"/evm/sequencer_pool_address",
            b"/evm/maximum_gas_per_transaction",
        ];
        let new_paths: &[&[u8]] = &[
            b"/evm/world_state/chain_id",
            b"/evm/world_state/evm_version",
            b"/evm/world_state/sequencer_governance",
            b"/evm/world_state/sequencer_pool_address",
            b"/evm/world_state/maximum_gas_per_transaction",
        ];
        for (i, old) in old_paths.iter().enumerate() {
            host.store_write_all(&RefPath::assert_from(old), &[i as u8; 4])
                .unwrap();
        }

        // Seed indexes subtree.
        let old_index = RefPath::assert_from(b"/evm/world_state/indexes/blocks/0");
        host.store_write_all(&old_index, b"block_hash_0").unwrap();

        // Simulate the pre-existing blocks/current subtree that the kernel always
        // writes before this migration runs (block_storage.rs writes current/number
        // and current/hash). The indexes move must land as a sibling, not clobber it.
        let current_number =
            RefPath::assert_from(b"/evm/world_state/blocks/current/number");
        host.store_write_all(&current_number, b"\x00\x00\x00\x01")
            .unwrap();

        let status = migrate_to(&mut host, StorageVersion::V58).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        // Legacy paths are gone.
        for old in old_paths {
            assert!(
                host.store_has(&RefPath::assert_from(old))
                    .unwrap()
                    .is_none(),
                "legacy path {} should be empty after V58",
                std::str::from_utf8(old).unwrap()
            );
        }
        // New paths have the values.
        for (i, new) in new_paths.iter().enumerate() {
            assert_eq!(
                host.store_read_all(&RefPath::assert_from(new)).unwrap(),
                vec![i as u8; 4],
                "new path {} should hold the migrated value",
                std::str::from_utf8(new).unwrap()
            );
        }
        // Block-index reorganized.
        let new_index = RefPath::assert_from(b"/evm/world_state/blocks/indexes/0");
        assert_eq!(
            host.store_read_all(&new_index).unwrap(),
            b"block_hash_0",
            "new index path should hold the migrated value"
        );
        assert!(
            host.store_has(&old_index).unwrap().is_none(),
            "legacy index path {} should be empty after V58",
            "/evm/world_state/indexes/blocks/0"
        );
        // The empty /evm/world_state/indexes parent is removed.
        assert!(host
            .store_has(&RefPath::assert_from(b"/evm/world_state/indexes"))
            .unwrap()
            .is_none());
        // The pre-existing blocks/current subtree is untouched — indexes landed as a
        // sibling, not a replacement.
        assert_eq!(
            host.store_read_all(&current_number).unwrap(),
            b"\x00\x00\x00\x01",
            "blocks/current/number must survive the indexes move"
        );
        assert!(
            host.store_has(&RefPath::assert_from(b"/evm/world_state/blocks/current"))
                .unwrap()
                .is_some(),
            "blocks/current subtree must still exist after migration"
        );
        assert!(
            host.store_has(&RefPath::assert_from(b"/evm/world_state/blocks/indexes"))
                .unwrap()
                .is_some(),
            "blocks/indexes subtree must exist after migration"
        );
    }

    /// Phase 6 (V58) migration is idempotent on a host with no legacy paths.
    #[test]
    fn v58_migration_is_safe_when_paths_are_absent() {
        let mut host = MockKernelHost::default();
        let status = migrate_to(&mut host, StorageVersion::V58).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
    }

    /// V66 must move the target-sunrise-level activation slot from
    /// `/tez/world_state/michelson_runtime/target_sunrise_level` into the
    /// `/base` keyspace on TezosX networks.
    #[test]
    fn v66_migration_moves_target_sunrise_level_on_tezosx_networks() {
        let mut host = MockKernelHost::default();
        host.store_write_all(&crate::storage::ENABLE_TEZOS_RUNTIME, &[1u8])
            .unwrap();

        let legacy_target = RefPath::assert_from(
            b"/tez/world_state/michelson_runtime/target_sunrise_level",
        );
        let new_target =
            RefPath::assert_from(b"/base/michelson_runtime_target_sunrise_level");

        let target_bytes = [0xCC; 32];
        host.store_write_all(&legacy_target, &target_bytes).unwrap();

        let status = migrate_to(&mut host, StorageVersion::V66).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        assert!(matches!(
            host.store_read_all(&legacy_target),
            Err(RuntimeError::PathNotFound)
        ));
        assert_eq!(host.store_read_all(&new_target).unwrap(), target_bytes);
    }

    /// V66 is a no-op on networks where `enable_tezos_runtime` isn't set.
    #[test]
    fn v66_migration_is_a_no_op_on_non_tezosx_networks() {
        let mut host = MockKernelHost::default();
        // Do NOT set ENABLE_TEZOS_RUNTIME.

        let status = migrate_to(&mut host, StorageVersion::V66).unwrap();
        assert!(matches!(status, MigrationStatus::None));
    }

    /// V66 is safe on a fresh TezosX network where the slot was never
    /// written (covers the `allow_path_not_found` idempotency contract).
    #[test]
    fn v66_migration_is_safe_when_path_is_absent() {
        let mut host = MockKernelHost::default();
        host.store_write_all(&crate::storage::ENABLE_TEZOS_RUNTIME, &[1u8])
            .unwrap();

        let status = migrate_to(&mut host, StorageVersion::V66).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        assert!(host
            .store_has(&RefPath::assert_from(
                b"/base/michelson_runtime_target_sunrise_level"
            ))
            .unwrap()
            .is_none());
    }

    /// V68 enables the Michelson runtime gas refund.
    #[test]
    fn v68_migration_enables_michelson_gas_refund() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V68).unwrap();
        assert!(matches!(status, MigrationStatus::Done));

        let base = crate::load_base(&mut host).unwrap();
        assert!(crate::storage::enable_michelson_gas_refund(&base));
    }

    /// V69 moves the chunked transactions under `/base`, bytes unchanged.
    #[test]
    fn v69_migration_moves_the_chunked_transactions_under_base() {
        let mut host = MockKernelHost::default();
        let tx = "11".repeat(32);
        let legacy = |suffix: &str| {
            OwnedPath::try_from(format!("/chunked_transactions/{tx}{suffix}")).unwrap()
        };
        let moved = |suffix: &str| {
            OwnedPath::try_from(format!("/base/chunked_transactions/{tx}{suffix}"))
                .unwrap()
        };
        let num_chunks = 2u16.to_le_bytes();
        let mut rlp = rlp::RlpStream::new_list(2);
        rlp.append(&[1u8; 32].as_slice());
        rlp.append(&[2u8; 32].as_slice());
        let chunk_hashes = rlp.out().to_vec();
        let chunk0 = vec![0xABu8; 3000];
        let entries: [(&str, &[u8]); 3] = [
            ("/num_chunks", &num_chunks),
            ("/chunk_hashes", &chunk_hashes),
            ("/0", &chunk0),
        ];
        for (suffix, bytes) in entries {
            host.store_write_all(&legacy(suffix), bytes).unwrap();
        }

        let status = migrate_to(&mut host, StorageVersion::V69).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for (suffix, bytes) in entries {
            assert!(matches!(
                host.store_read_all(&legacy(suffix)),
                Err(RuntimeError::PathNotFound)
            ));
            assert_eq!(host.store_read_all(&moved(suffix)).unwrap(), bytes);
        }

        let status = migrate_to(&mut host, StorageVersion::V69).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for (suffix, bytes) in entries {
            assert_eq!(host.store_read_all(&moved(suffix)).unwrap(), bytes);
        }
    }

    /// V69 is a no-op when no chunked transaction is pending.
    #[test]
    fn v69_migration_is_safe_when_absent() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V69).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert!(host
            .store_has(&legacy::BASE_CHUNKED_TRANSACTIONS_PATH)
            .unwrap()
            .is_none());
    }

    /// V71 moves no data: the legacy block in progress stays, in the safe copy and live.
    #[test]
    fn v71_migration_is_a_version_bump() {
        let mut host = MockKernelHost::default();
        let safe_copy = RefPath::assert_from(b"/tmp/evm/world_state/blocks/in_progress");
        let live = RefPath::assert_from(b"/evm/world_state/blocks/in_progress");
        host.store_write_all(&safe_copy, b"safe copy").unwrap();
        host.store_write_all(&live, b"live").unwrap();

        let status = migrate_to(&mut host, StorageVersion::V71).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert_eq!(host.store_read_all(&safe_copy).unwrap(), b"safe copy");
        assert_eq!(host.store_read_all(&live).unwrap(), b"live");
    }

    /// V73 moves the gas backlog and its timestamp to `/common_world_state`,
    /// bytes unchanged, and a second run changes nothing.
    #[test]
    fn v73_migration_moves_the_gas_backlog() {
        let mut host = MockKernelHost::default();
        let backlog = 123_456_789u64.to_le_bytes();
        let timestamp = 1_700_000_000u64.to_le_bytes();
        host.store_write_all(&legacy::EVM_BACKLOG_PATH, &backlog)
            .unwrap();
        host.store_write_all(&legacy::EVM_BACKLOG_TIMESTAMP_PATH, &timestamp)
            .unwrap();
        let config = RefPath::assert_from(b"/evm/world_state/fees/da_fee_per_byte");
        host.store_write_all(&config, b"config").unwrap();

        for _ in 0..2 {
            let status = migrate_to(&mut host, StorageVersion::V73).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            for old in [
                &legacy::EVM_BACKLOG_PATH,
                &legacy::EVM_BACKLOG_TIMESTAMP_PATH,
            ] {
                assert!(host.store_has(old).unwrap().is_none());
            }
            assert_eq!(
                host.store_read_all(&legacy::COMMON_BACKLOG_PATH).unwrap(),
                backlog
            );
            assert_eq!(
                host.store_read_all(&legacy::COMMON_BACKLOG_TIMESTAMP_PATH)
                    .unwrap(),
                timestamp
            );
            assert_eq!(host.store_read_all(&config).unwrap(), b"config");
            assert!(host
                .store_has(&RefPath::assert_from(b"/tmp"))
                .unwrap()
                .is_none());
        }
    }

    /// V73 is a no-op when no block ever wrote the gas backlog.
    #[test]
    fn v73_migration_without_gas_backlog_is_a_no_op() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V73).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for path in [
            &legacy::EVM_BACKLOG_PATH,
            &legacy::EVM_BACKLOG_TIMESTAMP_PATH,
            &legacy::COMMON_BACKLOG_PATH,
            &legacy::COMMON_BACKLOG_TIMESTAMP_PATH,
        ] {
            assert!(host.store_has(path).unwrap().is_none());
        }
    }

    #[test]
    fn failed_migration_keeps_its_error() {
        // No storage version: the migration cannot read it.
        let mut host = MockKernelHost::default();

        let Err(Error::MigrationFailed(error)) = storage_migration(&mut host) else {
            panic!("expected a failed migration");
        };
        assert!(matches!(
            error.downcast_ref::<Error>(),
            Some(Error::Storage(crate::error::StorageError::Runtime(
                RuntimeError::PathNotFound
            )))
        ));
    }

    const BASE_HEADER: RefPath = RefPath::assert_from(b"/base/current_block_header");
    const COMMON_HEADER: RefPath =
        RefPath::assert_from(b"/common_world_state/current_block_header");

    /// V74 moves the header bytes, writes nothing under `/tmp`, and is idempotent.
    #[test]
    fn v74_migration_moves_the_current_block_header() {
        let mut host = MockKernelHost::default();
        let header = b"header".to_vec();
        host.store_write_all(&BASE_HEADER, &header).unwrap();

        for _ in 0..2 {
            let status = migrate_to(&mut host, StorageVersion::V74).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            assert!(host.store_has(&BASE_HEADER).unwrap().is_none());
            assert_eq!(host.store_read_all(&COMMON_HEADER).unwrap(), header);
            assert!(host
                .store_has(&RefPath::assert_from(b"/tmp"))
                .unwrap()
                .is_none());
        }
    }

    /// V74 is a no-op when no block was ever produced.
    #[test]
    fn v74_migration_without_current_block_header_is_a_no_op() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V74).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for path in [&BASE_HEADER, &COMMON_HEADER] {
            assert!(host.store_has(path).unwrap().is_none());
        }
    }

    const SEQUENCER_STATE_PATHS: [(&[u8], &[u8]); 5] = [
        (
            b"/evm/world_state/sequencer",
            b"/common_world_state/sequencer",
        ),
        (
            b"/evm/world_state/sequencer_upgrade",
            b"/common_world_state/sequencer_upgrade",
        ),
        (
            b"/evm/world_state/sequencer_key_change",
            b"/common_world_state/sequencer_key_change",
        ),
        (
            b"/evm/world_state/sequencer_change_counter",
            b"/common_world_state/sequencer_change_counter",
        ),
        (
            b"/evm/world_state/sequencer_governance",
            b"/common_world_state/sequencer_governance",
        ),
    ];

    /// V75 moves the bytes of the five keys over any value at the destination, and is idempotent.
    #[test]
    fn v75_migration_moves_the_sequencer_state() {
        let mut host = MockKernelHost::default();
        for (i, (old, new)) in SEQUENCER_STATE_PATHS.iter().enumerate() {
            host.store_write_all(&RefPath::assert_from(old), &[i as u8; 3])
                .unwrap();
            host.store_write_all(&RefPath::assert_from(new), b"stale destination")
                .unwrap();
        }

        for _ in 0..2 {
            let status = migrate_to(&mut host, StorageVersion::V75).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            for (i, (old, new)) in SEQUENCER_STATE_PATHS.iter().enumerate() {
                assert!(host
                    .store_has(&RefPath::assert_from(old))
                    .unwrap()
                    .is_none());
                assert_eq!(
                    host.store_read_all(&RefPath::assert_from(new)).unwrap(),
                    vec![i as u8; 3]
                );
            }
        }
    }

    /// V75 is a no-op on a state without the sequencer keys.
    #[test]
    fn v75_migration_without_sequencer_state_is_a_no_op() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V75).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for (old, new) in SEQUENCER_STATE_PATHS {
            assert!(host
                .store_has(&RefPath::assert_from(old))
                .unwrap()
                .is_none());
            assert!(host
                .store_has(&RefPath::assert_from(new))
                .unwrap()
                .is_none());
        }
    }

    const EVM_POOL_ADDRESS: RefPath =
        RefPath::assert_from(b"/evm/world_state/sequencer_pool_address");
    const COMMON_POOL_ADDRESS: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer_pool_address");

    /// V76 moves the pool address over any value at the destination, keeps its siblings, and is idempotent.
    #[test]
    fn v76_migration_moves_the_pool_address() {
        let mut host = MockKernelHost::default();
        let sibling = RefPath::assert_from(b"/evm/world_state/fees/da_fee_per_byte");
        let address = [7u8; 20];
        host.store_write_all(&EVM_POOL_ADDRESS, &address).unwrap();
        host.store_write_all(&COMMON_POOL_ADDRESS, b"stale destination")
            .unwrap();
        host.store_write_all(&sibling, b"sibling").unwrap();

        for _ in 0..2 {
            let status = migrate_to(&mut host, StorageVersion::V76).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            assert!(host.store_has(&EVM_POOL_ADDRESS).unwrap().is_none());
            assert_eq!(host.store_read_all(&COMMON_POOL_ADDRESS).unwrap(), address);
            assert_eq!(host.store_read_all(&sibling).unwrap(), b"sibling");
        }
    }

    /// V76 is a no-op on a state without pool address.
    #[test]
    fn v76_migration_without_pool_address_is_a_no_op() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V76).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for path in [&EVM_POOL_ADDRESS, &COMMON_POOL_ADDRESS] {
            assert!(host.store_has(path).unwrap().is_none());
        }
    }

    const EVM_TICKETER: RefPath = RefPath::assert_from(b"/evm/world_state/ticketer");
    const COMMON_TICKETER: RefPath =
        RefPath::assert_from(b"/common_world_state/ticketer");

    /// V77 moves the ticketer over any value at the destination, keeps its siblings, and is idempotent.
    #[test]
    fn v77_migration_moves_the_ticketer() {
        let mut host = MockKernelHost::default();
        let sibling = RefPath::assert_from(b"/evm/world_state/chain_id");
        let ticketer = b"KT1DWVsu4Jtu2ficZ1qtNheGPunm5YVniegT";
        host.store_write_all(&EVM_TICKETER, ticketer).unwrap();
        host.store_write_all(&COMMON_TICKETER, b"stale destination")
            .unwrap();
        host.store_write_all(&sibling, b"sibling").unwrap();

        for _ in 0..2 {
            let status = migrate_to(&mut host, StorageVersion::V77).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            assert!(host.store_has(&EVM_TICKETER).unwrap().is_none());
            assert_eq!(host.store_read_all(&COMMON_TICKETER).unwrap(), ticketer);
            assert_eq!(host.store_read_all(&sibling).unwrap(), b"sibling");
        }
    }

    /// V77 is a no-op on a state without ticketer.
    #[test]
    fn v77_migration_without_ticketer_is_a_no_op() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V77).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for path in [&EVM_TICKETER, &COMMON_TICKETER] {
            assert!(host.store_has(path).unwrap().is_none());
        }
    }

    /// `migration` deletes `/tmp` before each step it applies, else keeps it.
    #[test]
    fn migration_deletes_tmp_before_each_applied_step() {
        let mut host = MockKernelHost::default();
        let in_copy = [
            RefPath::assert_from(b"/tmp/common_world_state/block_in_progress"),
            RefPath::assert_from(b"/tmp/evm/world_state/probe"),
        ];
        let write_copy = |host: &mut MockKernelHost| {
            for path in &in_copy {
                host.store_write_all(path, b"copy").unwrap();
            }
        };
        legacy::migration_store_storage_version(&mut host, StorageVersion::V72).unwrap();
        write_copy(&mut host);

        for expected in [StorageVersion::V73, StorageVersion::V74] {
            assert!(migration(&mut host).unwrap() == MigrationStatus::InProgress);
            assert!(host
                .store_has(&RefPath::assert_from(b"/tmp"))
                .unwrap()
                .is_none());
            assert_eq!(
                u64::from(legacy::migration_read_storage_version(&host).unwrap()),
                u64::from(expected)
            );
            write_copy(&mut host);
        }

        legacy::migration_store_storage_version(
            &mut host,
            crate::storage::STORAGE_VERSION,
        )
        .unwrap();
        assert!(migration(&mut host).unwrap() == MigrationStatus::None);
        for path in &in_copy {
            assert_eq!(host.store_read_all(path).unwrap(), b"copy");
        }
    }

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
        let ids = [Hash([1; 32]), Hash([2; 32])];
        {
            let mut base = host.load_or_create("/base".parse().unwrap()).unwrap();
            let mut list = LinkedList::new(&DELAYED_INBOX_KEY, &base).unwrap();
            list.push(&mut base, &ids[0], &10u8).unwrap();
            list.push(&mut base, &ids[1], &20u8).unwrap();
        }
        let pointers = host
            .store_read_all(&legacy::DELAYED_INBOX_META_PATH)
            .unwrap();
        host.store_write_all(
            &legacy::DELAYED_INBOX_META_PATH,
            &delayed_inbox_meta_with_prefix(&pointers),
        )
        .unwrap();
        {
            let base = host.load_or_create("/base".parse().unwrap()).unwrap();
            assert!(LinkedList::<Hash, u8>::new(&DELAYED_INBOX_KEY, &base).is_err());
        }

        let status = migrate_to(&mut host, StorageVersion::V78).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert_eq!(
            host.store_read_all(&legacy::DELAYED_INBOX_META_PATH)
                .unwrap(),
            pointers
        );
        let base = host.load_or_create("/base".parse().unwrap()).unwrap();
        let list = LinkedList::<Hash, u8>::new(&DELAYED_INBOX_KEY, &base).unwrap();
        assert_eq!(list.first_with_id(&base).unwrap(), Some((ids[0], 10)));
        assert_eq!(list.find(&base, &ids[1]).unwrap(), Some(20));
    }

    /// V78 deletes the meta of an empty delayed inbox.
    #[test]
    fn v78_migration_deletes_the_meta_of_an_empty_delayed_inbox() {
        let mut host = MockKernelHost::default();
        host.store_write_all(
            &legacy::DELAYED_INBOX_META_PATH,
            &delayed_inbox_meta_with_prefix(&NULL_RLP),
        )
        .unwrap();

        let status = migrate_to(&mut host, StorageVersion::V78).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert!(host
            .store_has(&legacy::DELAYED_INBOX_META_PATH)
            .unwrap()
            .is_none());
        let base = host.load_or_create("/base".parse().unwrap()).unwrap();
        let list = LinkedList::<Hash, u8>::new(&DELAYED_INBOX_KEY, &base).unwrap();
        assert!(list.is_empty());
    }

    /// V78 is a no-op when the delayed inbox has no meta.
    #[test]
    fn v78_migration_without_delayed_inbox_meta_is_a_no_op() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V78).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        assert!(host
            .store_has(&legacy::DELAYED_INBOX_META_PATH)
            .unwrap()
            .is_none());
    }

    /// V78 fails, and leaves the meta unchanged, when the delayed inbox meta
    /// has no prefix, or no pointers after the prefix.
    #[test]
    fn v78_migration_rejects_a_meta_in_another_format() {
        let mut host = MockKernelHost::default();
        {
            let mut base = host.load_or_create("/base".parse().unwrap()).unwrap();
            let mut list = LinkedList::new(&DELAYED_INBOX_KEY, &base).unwrap();
            list.push(&mut base, &Hash([1; 32]), &10u8).unwrap();
        }
        let pointers = host
            .store_read_all(&legacy::DELAYED_INBOX_META_PATH)
            .unwrap();
        let not_pointers = delayed_inbox_meta_with_prefix(&encode(&1u8));

        for meta in [pointers, not_pointers] {
            host.store_write_all(&legacy::DELAYED_INBOX_META_PATH, &meta)
                .unwrap();
            assert!(migrate_to(&mut host, StorageVersion::V78).is_err());
            assert_eq!(
                host.store_read_all(&legacy::DELAYED_INBOX_META_PATH)
                    .unwrap(),
                meta
            );
        }
    }

    /// V79 moves the outbox queue to `/common_world_state`, bytes unchanged,
    /// and a second run changes nothing. The kernel then flushes the moved
    /// messages, oldest first.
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
        let path = |root: &RefPath, suffix: &str| {
            concat(root, &OwnedPath::try_from(format!("/{suffix}")).unwrap()).unwrap()
        };
        let suffixes = ["meta", "00000000", "01000000"];
        let entries = suffixes.map(|suffix| {
            let bytes = host
                .store_read_all(&path(&legacy::EVM_OUTBOX_QUEUE_PATH, suffix))
                .unwrap();
            (suffix, bytes)
        });
        let config = RefPath::assert_from(b"/evm/world_state/fees/da_fee_per_byte");
        host.store_write_all(&config, b"config").unwrap();

        for _ in 0..2 {
            let status = migrate_to(&mut host, StorageVersion::V79).unwrap();
            assert!(matches!(status, MigrationStatus::Done));
            assert!(host
                .store_has(&legacy::EVM_OUTBOX_QUEUE_PATH)
                .unwrap()
                .is_none());
            for (suffix, bytes) in &entries {
                assert_eq!(
                    &host
                        .store_read_all(&path(&legacy::COMMON_OUTBOX_QUEUE_PATH, suffix))
                        .unwrap(),
                    bytes
                );
            }
            assert_eq!(host.store_read_all(&config).unwrap(), b"config");
        }

        let level = host.host.level();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(flush_outbox_queue(&mut rk).unwrap(), 2);
        drop(rk);
        assert_eq!(host.host.outbox_at(level), vec![output(0), output(1)]);
    }

    /// V79 is a no-op when the outbox queue is empty.
    #[test]
    fn v79_migration_without_outbox_queue_is_a_no_op() {
        let mut host = MockKernelHost::default();

        let status = migrate_to(&mut host, StorageVersion::V79).unwrap();
        assert!(matches!(status, MigrationStatus::Done));
        for path in [
            &legacy::EVM_OUTBOX_QUEUE_PATH,
            &legacy::COMMON_OUTBOX_QUEUE_PATH,
        ] {
            assert!(host.store_has(path).unwrap().is_none());
        }
    }
}
