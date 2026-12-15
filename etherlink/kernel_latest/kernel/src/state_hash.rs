// SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

//! TezosX block state-hash computation.
//!
//! Each runtime's block `state_root` is derived from its own accounts
//! subtree hash combined with a shared `blueprint_hash` that commits to
//! every blueprint input: EVM txs, delayed txs, Michelson ops, and
//! timestamp.
//!
//! ```text
//! michelson_ops_commitment = keccak256(concat(op.hash for op in tezos_ops))
//! blueprint_hash = keccak256(
//!     u32_le(valid_tx_hashes.len)  || concat(valid_tx_hashes)
//!  || u32_le(delayed_tx_hashes.len) || concat(delayed_tx_hashes)
//!  || michelson_ops_commitment
//!  || timestamp_le_bytes
//! )
//! evm_state_hash          = keccak256(h_keyspace(/evm/eth_accounts) || blueprint_hash)
//! tez_accounts_state_hash = keccak256(h_keyspace(/tez/tez_accounts)
//!                                     || h(/tez/big_maps)
//!                                     || blueprint_hash)
//! ```
//!
//! `h(/tez/big_maps)` is the durable hash of `/tez/big_maps`, or 32 zero
//! bytes while it does not exist, see [`RuntimeKeyspaces::big_maps_hash`]. It
//! is part of the formula only with the `irmin-compat` feature of the
//! runtime: without it, the durable storage is not read.
//!
//! The `u32`-length prefixes on each tx list disambiguate the boundary
//! between `valid_txs` and `delayed_txs`, both of which are sequences of
//! fixed-width 32-byte hashes. Without the prefixes, a blueprint with
//! `valid_txs = [t], delayed_txs = []` would collide with
//! `valid_txs = [], delayed_txs = [t]` even though the two are
//! semantically distinct (different inclusion/fee rules).
//!
//! The `blueprint_hash` factor alone guarantees uniqueness across
//! distinct blueprints at the same level: any divergence in EVM txs,
//! delayed txs, Michelson ops, or timestamp flips at least one term.
//! This makes the formula storage-layout-agnostic: migration phases
//! that move accounts subtrees do not affect the invariant.
//!
//! Both the blueprint and instant-confirmation paths populate
//! `valid_txs`, `delayed_txs`, `cumulative_tezos_operation_receipts`,
//! and `timestamp` identically in `BlockInProgress` (deterministic
//! execution loop appends in the same order), so both paths yield the
//! same `state_root` for the same semantic block.
//!
//! The two per-runtime helpers share the same `blueprint_hash` argument
//! so that, at a given level, both runtimes' state hashes diverge
//! together.

use sha3::{Digest, Keccak256};
use tezos_ethereum::transaction::TransactionHash;
use tezos_evm_runtime::runtime_keyspaces::{BigMapsTreeHost, RuntimeKeyspaces};
use tezos_smart_rollup_encoding::timestamp::Timestamp;
use tezos_smart_rollup_host::runtime::RuntimeError;
use tezos_smart_rollup_keyspace::KeySpace;
use tezos_tezlink::block::AppliedOperation;

/// Keccak256 over Michelson op hashes in execution order.
pub fn michelson_ops_commitment(ops: &[AppliedOperation]) -> [u8; 32] {
    let mut hasher = Keccak256::new();
    for op in ops {
        hasher.update(op.hash.as_ref());
    }
    hasher.finalize().into()
}

/// Shared per-level commitment to every blueprint input. The same value
/// feeds both `evm_state_hash` and `tez_accounts_state_hash` so that two
/// blueprints at the same level produce distinct `state_root` values on
/// every runtime.
pub fn blueprint_hash(
    valid_txs: &[TransactionHash],
    delayed_txs: &[TransactionHash],
    michelson_commitment: &[u8; 32],
    timestamp: Timestamp,
) -> [u8; 32] {
    let mut hasher = Keccak256::new();
    hasher.update((valid_txs.len() as u32).to_le_bytes());
    for h in valid_txs {
        hasher.update(h);
    }
    hasher.update((delayed_txs.len() as u32).to_le_bytes());
    for h in delayed_txs {
        hasher.update(h);
    }
    hasher.update(michelson_commitment);
    hasher.update(timestamp.i64().to_le_bytes());
    hasher.finalize().into()
}

/// Keccak over an accounts subtree hash and the blueprint hash.
fn runtime_state_hash(accounts: &[u8], blueprint_hash: &[u8; 32]) -> Vec<u8> {
    let mut hasher = Keccak256::new();
    hasher.update(accounts);
    hasher.update(blueprint_hash);
    hasher.finalize().to_vec()
}

/// Compute `keccak256(h_keyspace(/evm/eth_accounts) || blueprint_hash)` and
/// return it as a byte vector suitable for `EthBlock::state_root`.
pub fn evm_state_hash(
    eth_accounts: &impl KeySpace,
    blueprint_hash: &[u8; 32],
) -> Vec<u8> {
    runtime_state_hash(&eth_accounts.hash(), blueprint_hash)
}

/// Computes the [`TezBlock::state_root`] of a block, always 32 bytes long.
///
/// The value is `keccak256(h(/tez/tez_accounts) || h(/tez/big_maps) ||
/// blueprint_hash)`, with both hashes read in `rk`, and `blueprint_hash` the
/// result of [`blueprint_hash()`] for the same block. `h(/tez/big_maps)` is
/// left out when [`RuntimeKeyspaces::big_maps_hash`] is `None`, without the
/// `irmin-compat` feature of the runtime.
///
/// Errors if the host cannot hash `/tez/big_maps`.
///
/// [`TezBlock::state_root`]: tezos_tezlink::block::TezBlock::state_root
pub fn tez_accounts_state_hash<Host: BigMapsTreeHost>(
    rk: &RuntimeKeyspaces<'_, Host>,
    blueprint_hash: &[u8; 32],
) -> Result<Vec<u8>, RuntimeError> {
    let mut hashes = rk.tez_accounts().hash();
    if let Some(big_maps_hash) = rk.big_maps_hash()? {
        hashes.extend(big_maps_hash);
    }
    Ok(runtime_state_hash(&hashes, blueprint_hash))
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::MockRuntimeKeyspaces;
    #[cfg(feature = "irmin-compat")]
    use tezos_evm_runtime::runtime_keyspaces::{BigMapKeyspaceId, RuntimeKeyspaces};
    #[cfg(feature = "irmin-compat")]
    use tezos_smart_rollup_host::{path::RefPath, storage::StorageV1};
    use tezos_smart_rollup_keyspace::{Key, KeySpaceLoader};

    /// Durable root of the EVM accounts keyspace, spelled out and not derived
    /// from the keyspace name. The tests below compare the keyspace hash with
    /// the host hash of this exact path. With one builder for both sides, a
    /// change to the builder moves both sides, and no test fails.
    #[cfg(feature = "irmin-compat")]
    const EVM_ACCOUNTS_PATH: RefPath = RefPath::assert_from(b"/evm/eth_accounts");
    /// Durable root of the Tez accounts keyspace, spelled out for the same
    /// reason as [`EVM_ACCOUNTS_PATH`].
    #[cfg(feature = "irmin-compat")]
    const TEZ_ACCOUNTS_PATH: RefPath = RefPath::assert_from(b"/tez/tez_accounts");
    /// Durable root of the big-map keyspaces, spelled out for the same reason
    /// as [`EVM_ACCOUNTS_PATH`].
    #[cfg(feature = "irmin-compat")]
    const BIG_MAPS_PATH: RefPath = RefPath::assert_from(b"/tez/big_maps");
    /// A key that gives a keyspace a value, and so a hash of its own.
    const PROBE: Key = Key::from_static(b"/probe");

    fn fixture_inputs() -> (
        [TransactionHash; 2],
        [TransactionHash; 1],
        [u8; 32],
        Timestamp,
    ) {
        let valid = [[7u8; 32], [8u8; 32]];
        let delayed = [[9u8; 32]];
        let michelson = [42u8; 32];
        let ts = Timestamp::from(1_700_000_000i64);
        (valid, delayed, michelson, ts)
    }

    /// Two blueprints at the same level with divergent inputs must
    /// produce distinct `blueprint_hash` values. Spot-check that every
    /// factor (valid_txs, delayed_txs, michelson ops, timestamp) flips
    /// the result.
    #[test]
    fn blueprint_hash_is_sensitive_to_every_input() {
        let (valid, delayed, michelson, ts) = fixture_inputs();
        let base = blueprint_hash(&valid, &delayed, &michelson, ts);

        // Flip valid_txs.
        let valid2 = [[7u8; 32], [9u8; 32]];
        assert_ne!(base, blueprint_hash(&valid2, &delayed, &michelson, ts));

        // Flip delayed_txs.
        let delayed2 = [[10u8; 32]];
        assert_ne!(base, blueprint_hash(&valid, &delayed2, &michelson, ts));

        // Flip michelson commitment.
        let michelson2 = [43u8; 32];
        assert_ne!(base, blueprint_hash(&valid, &delayed, &michelson2, ts));

        // Flip timestamp.
        let ts2 = Timestamp::from(ts.i64() + 1);
        assert_ne!(base, blueprint_hash(&valid, &delayed, &michelson, ts2));
    }

    /// The length prefix on each tx list disambiguates the boundary
    /// between `valid_txs` and `delayed_txs`. Without it, moving a hash
    /// from one list to the other would collide.
    #[test]
    fn blueprint_hash_tx_list_boundary_is_disambiguated() {
        let tx: TransactionHash = [42u8; 32];
        let michelson = [0u8; 32];
        let ts = Timestamp::from(0i64);

        let a = blueprint_hash(&[tx], &[], &michelson, ts);
        let b = blueprint_hash(&[], &[tx], &michelson, ts);
        assert_ne!(a, b);
    }

    /// The two per-runtime helpers must yield different hashes for the
    /// same `blueprint_hash` when their input subtrees differ.
    #[test]
    fn evm_and_tez_accounts_state_hashes_are_independent() {
        let (valid, delayed, michelson, ts) = fixture_inputs();
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();

        // Two empty roots hash the same, so each root gets its own value.
        rk.eth_accounts_mut().set(&PROBE, b"evm").unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"tez").unwrap();

        let bh = blueprint_hash(&valid, &delayed, &michelson, ts);
        let evm = evm_state_hash(rk.eth_accounts(), &bh);
        let tez = tez_accounts_state_hash(&rk, &bh).unwrap();

        assert_ne!(evm, tez);
    }

    /// Makes sure that the EVM keyspace hash equals the raw host hash of
    /// `/evm/eth_accounts`. A difference changes the `state_root` of every
    /// block.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn evm_hash_matches_the_durable_subtree_hash() {
        let (valid, delayed, michelson, ts) = fixture_inputs();
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        rk.eth_accounts_mut().set(&PROBE, b"evm").unwrap();

        let bh = blueprint_hash(&valid, &delayed, &michelson, ts);
        let through_keyspace = evm_state_hash(rk.eth_accounts(), &bh);
        let raw = rk
            .host_mut()
            .unprefixed_mut()
            .unwrap()
            .store_get_hash(&EVM_ACCOUNTS_PATH)
            .unwrap();
        let through_host = runtime_state_hash(&raw, &bh);

        assert_eq!(through_keyspace, through_host);
    }

    /// Makes sure that, without `irmin-compat`, the EVM state hash is the one
    /// of the `/evm/eth_accounts` keyspace.
    #[cfg(not(feature = "irmin-compat"))]
    #[test]
    fn evm_hash_uses_the_eth_accounts_keyspace() {
        let (valid, delayed, michelson, ts) = fixture_inputs();
        let bh = blueprint_hash(&valid, &delayed, &michelson, ts);
        let mut host = MockKernelHost::default();
        let mut accounts = host
            .load_or_create("/evm/eth_accounts".parse().unwrap())
            .unwrap();
        accounts.set(&PROBE, b"evm").unwrap();
        let expected = runtime_state_hash(&accounts.hash(), &bh);
        drop(accounts);
        let rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(evm_state_hash(rk.eth_accounts(), &bh), expected);
    }

    /// Makes sure that the Tez hash computed in a safe copy equals the hash
    /// of the live roots once the copy is promoted, big maps the copy did not
    /// load included.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn tez_hash_in_the_block_copy_matches_the_durable_roots_once_promoted() {
        let (valid, delayed, michelson, ts) = fixture_inputs();
        let bh = blueprint_hash(&valid, &delayed, &michelson, ts);
        let mut host = MockKernelHost::default();
        let key = Key::from_static(b"/key");
        let mut unloaded = host
            .load_or_create("/tez/big_maps/1".parse().unwrap())
            .unwrap();
        unloaded.set(&key, b"one").unwrap();
        drop(unloaded);

        let in_the_copy = {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            rk.tez_accounts_mut().set(&PROBE, b"tez").unwrap();
            let mut copy = rk.start_safe().unwrap();
            copy.tez_accounts_mut()
                .set(&Key::from_static(b"/contracts/index/kt1"), b"contract")
                .unwrap();
            let id = BigMapKeyspaceId(0);
            copy.big_map_mut(&id).unwrap().set(&key, b"value").unwrap();
            let in_the_copy = tez_accounts_state_hash(&copy, &bh).unwrap();
            let keyspaces = copy.into_keyspaces().unwrap();
            rk.promote_from(keyspaces).unwrap();
            in_the_copy
        };

        // The hashes of the live roots.
        let mut live = host.store_get_hash(&TEZ_ACCOUNTS_PATH).unwrap().to_vec();
        live.extend(host.store_get_hash(&BIG_MAPS_PATH).unwrap());
        assert_eq!(in_the_copy, runtime_state_hash(&live, &bh));
    }

    /// Makes sure that a change in a big map changes the state hash, and that
    /// the hash of an absent `/tez/big_maps` is the zero one.
    #[cfg(feature = "irmin-compat")]
    #[test]
    fn tez_hash_covers_the_big_maps() {
        let (valid, delayed, michelson, ts) = fixture_inputs();
        let bh = blueprint_hash(&valid, &delayed, &michelson, ts);
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let accounts = rk.tez_accounts().hash();
        let no_big_map = tez_accounts_state_hash(&rk, &bh).unwrap();
        assert_eq!(
            no_big_map,
            runtime_state_hash(&[accounts.as_slice(), &[0; 32]].concat(), &bh)
        );

        let id = BigMapKeyspaceId(3);
        let key = Key::from_static(b"/key");
        rk.big_map_mut(&id).unwrap().set(&key, b"one").unwrap();
        let one = tez_accounts_state_hash(&rk, &bh).unwrap();
        rk.big_map_mut(&id).unwrap().set(&key, b"two").unwrap();
        let two = tez_accounts_state_hash(&rk, &bh).unwrap();
        assert_ne!(no_big_map, one);
        assert_ne!(one, two);
        // The accounts did not change: only the big map moved the hash.
        assert_eq!(rk.tez_accounts().hash(), accounts);
    }

    /// Makes sure that, without `irmin-compat`, the Tez state hash covers the
    /// Tez accounts only: no durable tree holds the big maps.
    #[cfg(not(feature = "irmin-compat"))]
    #[test]
    fn tez_hash_uses_only_the_accounts_without_a_big_map_tree() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        rk.tez_accounts_mut().set(&PROBE, b"tez").unwrap();
        let blueprint = [42; 32];
        assert_eq!(
            tez_accounts_state_hash(&rk, &blueprint).unwrap(),
            runtime_state_hash(&rk.tez_accounts().hash(), &blueprint)
        );
    }
}
