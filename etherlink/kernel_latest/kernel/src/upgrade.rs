// SPDX-FileCopyrightText: 2023 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2023 TriliTech <contact@trili.tech>
// SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

use crate::blueprint_storage;
use crate::configuration::CommonConfig;
use crate::fallback_upgrade::{backup_current_kernel, restore_kernel_backup};
use core::fmt;

use crate::error::{Error, KernelUpgradeError};
use crate::event::Event;
use crate::storage;
use crate::storage::store_sequencer_pool_address;
use anyhow::Context;
use primitive_types::H160;
use rlp::Decodable;
use rlp::DecoderError;
use rlp::Encodable;
use tezos_ethereum::rlp_helpers::append_public_key;
use tezos_ethereum::rlp_helpers::append_timestamp;
use tezos_ethereum::rlp_helpers::decode_field;
use tezos_ethereum::rlp_helpers::decode_public_key;
use tezos_ethereum::rlp_helpers::decode_timestamp;
use tezos_ethereum::rlp_helpers::next;
use tezos_evm_logging::{log, Level::*};
use tezos_evm_runtime::runtime_keyspaces::BlueprintKeyspaces;
use tezos_smart_rollup_core::PREIMAGE_HASH_SIZE;
use tezos_smart_rollup_encoding::public_key::PublicKey;
use tezos_smart_rollup_encoding::timestamp::Timestamp;
use tezos_smart_rollup_host::reveal::HostReveal;
use tezos_smart_rollup_keyspace::extensions::{KeySpaceExtDataReveal, KeySpaceExtRlp};
use tezos_smart_rollup_keyspace::{Key, KeySpace, KeySpaceError};

const KERNEL_UPGRADE_KEY: Key = Key::from_static(b"/kernel_upgrade");
pub const KERNEL_ROOT_HASH_KEY: Key = Key::from_static(b"/kernel_root_hash");

/// Key of the kernel that the rollup boots, in the `/kernel` keyspace.
pub const KERNEL_BOOT_KEY: Key = Key::from_static(b"/boot.wasm");
use revm_etherlink::storage::sequencer_key_change::increment_sequencer_change_counter;
use revm_etherlink::storage::sequencer_key_change::remove_sequencer_key_change;
use revm_etherlink::storage::world_state_handler::store_sequencer;
use revm_etherlink::storage::world_state_handler::GOVERNANCE_SEQUENCER_UPGRADE_KEY;

#[derive(Debug, PartialEq, Clone)]
pub struct KernelUpgrade {
    pub preimage_hash: [u8; PREIMAGE_HASH_SIZE],
    pub activation_timestamp: Timestamp,
}

impl KernelUpgrade {
    const RLP_LIST_SIZE: usize = 2;
}

impl Decodable for KernelUpgrade {
    fn decode(decoder: &rlp::Rlp) -> Result<Self, DecoderError> {
        if !decoder.is_list() {
            return Err(DecoderError::RlpExpectedToBeList);
        }
        if decoder.item_count()? != KernelUpgrade::RLP_LIST_SIZE {
            return Err(DecoderError::RlpIncorrectListLen);
        }

        let mut it = decoder.iter();
        let preimage_hash: Vec<u8> = decode_field(&next(&mut it)?, "preimage_hash")?;
        let preimage_hash: [u8; PREIMAGE_HASH_SIZE] = preimage_hash
            .try_into()
            .map_err(|_| DecoderError::RlpInvalidLength)?;
        let activation_timestamp = decode_timestamp(&next(&mut it)?)?;

        Ok(Self {
            preimage_hash,
            activation_timestamp,
        })
    }
}

impl Encodable for KernelUpgrade {
    fn rlp_append(&self, stream: &mut rlp::RlpStream) {
        stream.begin_list(KernelUpgrade::RLP_LIST_SIZE);
        stream.append_iter(self.preimage_hash);
        append_timestamp(stream, self.activation_timestamp);
    }
}

pub fn store_kernel_upgrade(
    base: &mut impl KeySpace,
    kernel_upgrade: &KernelUpgrade,
    common: &CommonConfig,
) -> anyhow::Result<()> {
    log!(
        Info,
        "An upgrade to {} is planned for {}",
        hex::encode(kernel_upgrade.preimage_hash),
        kernel_upgrade.activation_timestamp
    );
    Event::Upgrade(kernel_upgrade.clone()).store(base, common)?;
    base.store_rlp(&KERNEL_UPGRADE_KEY, kernel_upgrade)
        .context("Failed to store kernel upgrade")
}

/// Reads the pending kernel upgrade from `/base`. Returns `None` when it is
/// absent, and errors when it does not decode.
pub fn read_kernel_upgrade(
    base: &impl KeySpace,
) -> Result<Option<KernelUpgrade>, KeySpaceError> {
    base.read_rlp(&KERNEL_UPGRADE_KEY)
}

/// Installs the kernel whose preimage tree has root `root_hash`: backs up the
/// current kernel with [`backup_current_kernel`], writes the revealed kernel at
/// [`KERNEL_BOOT_KEY`] of the `/kernel` keyspace, records `root_hash` in
/// `/base` and deletes the pending kernel upgrade.
///
/// When the new kernel fails to reveal or to be written, restores the kernel
/// from its backup and errors with [`KernelUpgradeError::Reveal`], or with
/// [`KernelUpgradeError::Restore`] when the restore fails too. Errors with
/// [`KernelUpgradeError::KeySpace`] when a write of the backup or to `/base`
/// fails.
pub fn upgrade(
    host: &mut impl HostReveal,
    base: &mut impl KeySpace,
    kernel: &mut impl KeySpace,
    root_hash: [u8; PREIMAGE_HASH_SIZE],
) -> Result<(), KernelUpgradeError> {
    log!(Info, "Kernel upgrade initialisation.");

    backup_current_kernel(base, kernel)?;
    if let Err(reveal) = kernel.reveal_to_key(host, &root_hash, &KERNEL_BOOT_KEY) {
        return Err(match restore_kernel_backup(base, kernel) {
            Ok(()) => reveal.into(),
            Err(restore) => KernelUpgradeError::Restore { reveal, restore },
        });
    }

    base.set(&KERNEL_ROOT_HASH_KEY, root_hash)?;
    base.delete(&KERNEL_UPGRADE_KEY);

    log!(Info, "Kernel is ready to be upgraded.");
    Ok(())
}

#[derive(Debug, PartialEq, Clone)]
pub struct SequencerUpgrade {
    pub sequencer: PublicKey,
    pub pool_address: H160,
    pub activation_timestamp: Timestamp,
}

impl SequencerUpgrade {
    const RLP_LIST_SIZE: usize = 3;
}

impl fmt::Display for SequencerUpgrade {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "sequencer: {}, pool_address: {}, activation_timestamp: {}",
            self.sequencer, self.pool_address, self.activation_timestamp
        )
    }
}

impl Decodable for SequencerUpgrade {
    fn decode(decoder: &rlp::Rlp) -> Result<Self, DecoderError> {
        if !decoder.is_list() {
            return Err(DecoderError::RlpExpectedToBeList);
        }
        if decoder.item_count()? != SequencerUpgrade::RLP_LIST_SIZE {
            return Err(DecoderError::RlpIncorrectListLen);
        }

        let mut it = decoder.iter();
        let sequencer = decode_public_key(&next(&mut it)?)?;
        // Reject keys that are not valid points on their curve, so an unusable
        // key cannot become the sequencer key.
        sequencer
            .check_validity()
            .map_err(|_| DecoderError::Custom("invalid sequencer public key"))?;
        let pool_address: H160 = decode_field(&next(&mut it)?, "sequencer_pool_address")?;
        let activation_timestamp = decode_timestamp(&next(&mut it)?)?;

        Ok(Self {
            sequencer,
            pool_address,
            activation_timestamp,
        })
    }
}

impl Encodable for SequencerUpgrade {
    fn rlp_append(&self, stream: &mut rlp::RlpStream) {
        stream.begin_list(SequencerUpgrade::RLP_LIST_SIZE);
        append_public_key(stream, &self.sequencer);
        stream.append(&self.pool_address);
        append_timestamp(stream, self.activation_timestamp);
    }
}

/// Stores the sequencer upgrade event in `/base` and the upgrade itself in
/// the live `/common_world_state` keyspace. Errors when either write fails.
pub fn store_sequencer_upgrade(
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    sequencer_upgrade: SequencerUpgrade,
    common: &CommonConfig,
) -> anyhow::Result<()> {
    log!(
        Info,
        "A sequencer upgrade to {} is planned for {}",
        sequencer_upgrade.sequencer.to_b58check(),
        sequencer_upgrade.activation_timestamp
    );
    Event::SequencerUpgrade(sequencer_upgrade.clone()).store(bk.base_mut(), common)?;
    bk.common_world_state_mut()
        .store_rlp(&GOVERNANCE_SEQUENCER_UPGRADE_KEY, &sequencer_upgrade)
        .context("Failed to store sequencer upgrade")
}

/// Reads the waiting sequencer upgrade from the `/common_world_state`
/// keyspace. Returns `None` when it is absent, and errors when it does not
/// decode.
pub fn read_sequencer_upgrade(
    common_world_state: &impl KeySpace,
) -> Result<Option<SequencerUpgrade>, KeySpaceError> {
    common_world_state.read_rlp(&GOVERNANCE_SEQUENCER_UPGRADE_KEY)
}

fn delete_sequencer_upgrade(common_world_state: &mut impl KeySpace) {
    common_world_state.delete(&GOVERNANCE_SEQUENCER_UPGRADE_KEY);
}

fn sequencer_upgrade(
    common_world_state: &mut impl KeySpace,
    pool_address: H160,
    sequencer: &PublicKey,
) -> Result<(), KeySpaceError> {
    log!(Info, "sequencer upgrade initialisation.");

    store_sequencer(common_world_state, sequencer)?;
    // Governance changes bump the counter at apply-time. Unlike the precompile
    // path -- whose signed calldata could otherwise be replayed and so must be
    // invalidated as soon as a change is *stored* -- a governance upgrade carries
    // no replayable signature, and the pending upgrade can be re-scheduled from
    // L1 before activation. Bumping here (rather than at store-time) thus keeps
    // the counter at exactly +1 per applied governance change.
    increment_sequencer_change_counter(common_world_state)?;
    store_sequencer_pool_address(common_world_state, pool_address)?;
    delete_sequencer_upgrade(common_world_state);
    remove_sequencer_key_change(common_world_state);
    log!(Info, "Sequencer has been updated.");
    Ok(())
}

/// Applies the pending sequencer upgrade once the timestamp of the last info
/// per level reaches its activation timestamp.
///
/// Does nothing when no upgrade is pending or when it is not active yet. The
/// pending upgrade is read from and deleted in `common_world_state`, the new
/// sequencer and pool address are written there, and the blueprints of `base`
/// are cleared. Errors when the pending upgrade does not decode, when the
/// timestamp of the last info per level is missing or does not decode, or
/// when a write fails.
pub fn possible_sequencer_upgrade(
    common_world_state: &mut impl KeySpace,
    base: &mut impl KeySpace,
) -> Result<(), Error> {
    let upgrade = read_sequencer_upgrade(common_world_state)?;
    if let Some(upgrade) = upgrade {
        let ipl_timestamp = storage::read_last_info_per_level_timestamp(base)?;
        if ipl_timestamp >= upgrade.activation_timestamp {
            sequencer_upgrade(
                common_world_state,
                upgrade.pool_address,
                &upgrade.sequencer,
            )?;
            blueprint_storage::clear_all_blueprints(base)?;
        }
    }
    Ok(())
}

pub use revm_etherlink::storage::sequencer_key_change::{
    read_sequencer_key_change, SequencerKeyChange as EVMBasedSequencerKeyChange,
};

fn sequencer_key_change(
    common_world_state: &mut impl KeySpace,
    key_change: EVMBasedSequencerKeyChange,
) -> Result<(), KeySpaceError> {
    log!(Info, "EVM based sequencer key change initialisation.");

    store_sequencer(common_world_state, key_change.sequencer_key())?;
    remove_sequencer_key_change(common_world_state);

    log!(Info, "Sequencer key has been updated.");
    Ok(())
}

/// Applies the pending sequencer key change once `evm_timestamp` reaches its
/// activation timestamp. Does nothing when no change is pending or when it is
/// not active yet.
///
/// The pending change is read from and deleted in `common_world_state`, the
/// new key is written there, and the blueprints of `base` are cleared.
/// Errors when the pending change does not decode or when a write fails.
pub fn apply_active_sequencer_key_change(
    common_world_state: &mut impl KeySpace,
    base: &mut impl KeySpace,
    evm_timestamp: Timestamp,
) -> Result<(), Error> {
    let upgrade = read_sequencer_key_change(common_world_state)?;
    if let Some(upgrade) = upgrade {
        if evm_timestamp >= upgrade.activation_timestamp() {
            sequencer_key_change(common_world_state, upgrade)?;
            blueprint_storage::clear_all_blueprints(base)?;
        }
    }
    Ok(())
}

/// Applies the pending sequencer key change once `evm_timestamp` reaches its
/// activation timestamp.
///
/// Does nothing when no change is pending or when it is not active yet.
/// The pending change is read from and deleted in `common_world_state`, the
/// new key is written there, and the blueprints of `base` are cleared.
/// Errors when the pending change does not decode or when a write fails, and
/// logs the error.
pub fn possible_sequencer_key_change(
    common_world_state: &mut impl KeySpace,
    base: &mut impl KeySpace,
    evm_timestamp: Timestamp,
) -> Result<(), Error> {
    apply_active_sequencer_key_change(common_world_state, base, evm_timestamp)
        .inspect_err(|err| {
            log!(Error, "Failed to apply the sequencer key change: {err:?}")
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::load_base;
    use primitive_types::U256 as PrimitiveU256;
    use revm::primitives::U256;
    use revm_etherlink::helpers::storage::u256_to_le_bytes;
    use revm_etherlink::storage::sequencer_key_change::read_sequencer_change_counter;
    use revm_etherlink::storage::sequencer_key_change::store_sequencer_key_change;
    use revm_etherlink::storage::world_state_handler::read_sequencer;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::{
        RuntimeKeyspaces, COMMON_WORLD_STATE_KEYSPACE_NAME,
    };
    use tezos_smart_rollup_encoding::dac::pages::{RevealLoopError, SlicePageError};
    use tezos_smart_rollup_encoding::dac::prepare_preimages;
    use tezos_smart_rollup_host::{path::RefPath, storage::StorageV1};
    use tezos_smart_rollup_keyspace::extensions::DataRevealError;
    use tezos_smart_rollup_keyspace::KeySpaceLoader;

    fn test_public_key() -> PublicKey {
        PublicKey::from_b58check("edpkuSLWfVU1Vq7Jg9FucPyKmma6otcMHac9zG4oU1KMHSTBpJuGQ2")
            .unwrap()
    }

    // A governance change advances the change counter by exactly one, and
    // does so when the upgrade is *applied*. Governance carries no replayable
    // signed calldata (and its pending upgrade can be re-scheduled from L1
    // before activation), so there is nothing to invalidate at store-time.
    #[test]
    fn governance_change_increments_counter_once_on_apply() {
        let mut host = MockKernelHost::default();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        let pool_address = H160::from_low_u64_be(42);

        assert_eq!(
            read_sequencer_change_counter(bk.common_world_state()),
            U256::ZERO
        );

        store_sequencer_upgrade(
            &mut bk,
            SequencerUpgrade {
                sequencer: test_public_key(),
                pool_address,
                activation_timestamp: Timestamp::from(100i64),
            },
            &CommonConfig::default(),
        )
        .unwrap();
        assert!(host
            .store_has(&RefPath::assert_from(
                b"/common_world_state/sequencer_upgrade"
            ))
            .unwrap()
            .is_some());
        store_sequencer_key_change(
            bk.common_world_state_mut(),
            EVMBasedSequencerKeyChange::new(test_public_key(), Timestamp::from(200i64)),
        )
        .unwrap();

        // Merely scheduling the upgrade must not move the counter.
        assert_eq!(
            read_sequencer_change_counter(bk.common_world_state()),
            U256::ZERO
        );

        // The upgrade applies on the live keyspaces, as in `produce`.
        drop(bk);
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // Before activation nothing applies, so the counter stays put.
        storage::store_last_info_per_level_timestamp(&mut base, Timestamp::from(50i64))
            .unwrap();
        possible_sequencer_upgrade(rk.common_world_state_mut(), &mut base).unwrap();
        assert_eq!(
            read_sequencer_change_counter(rk.common_world_state()),
            U256::ZERO
        );
        assert_eq!(read_sequencer(rk.common_world_state()).unwrap(), None);
        for pool_path in [
            &b"/common_world_state/sequencer_pool_address"[..],
            b"/evm/world_state/sequencer_pool_address",
        ] {
            assert!(rk
                .host()
                .store_has(&RefPath::assert_from(pool_path))
                .unwrap()
                .is_none());
        }

        // At/after activation the upgrade applies exactly once: counter is +1.
        storage::store_last_info_per_level_timestamp(&mut base, Timestamp::from(100i64))
            .unwrap();
        possible_sequencer_upgrade(rk.common_world_state_mut(), &mut base).unwrap();
        assert_eq!(
            read_sequencer_change_counter(rk.common_world_state()),
            U256::ONE
        );
        assert_eq!(
            read_sequencer(rk.common_world_state()).unwrap(),
            Some(test_public_key())
        );

        // The applied upgrade is in `/common_world_state`.
        assert_eq!(
            rk.host()
                .store_read_all(&RefPath::assert_from(b"/common_world_state/sequencer"))
                .unwrap(),
            test_public_key().to_b58check().as_bytes()
        );
        assert_eq!(
            rk.host()
                .store_read_all(&RefPath::assert_from(
                    b"/common_world_state/sequencer_change_counter"
                ))
                .unwrap(),
            u256_to_le_bytes(PrimitiveU256::one())
        );
        for deleted in [
            &b"/common_world_state/sequencer_upgrade"[..],
            b"/common_world_state/sequencer_key_change",
            b"/evm/world_state/sequencer",
            b"/evm/world_state/sequencer_change_counter",
            b"/evm/world_state/sequencer_pool_address",
        ] {
            assert!(rk
                .host()
                .store_has(&RefPath::assert_from(deleted))
                .unwrap()
                .is_none());
        }
        assert_eq!(
            rk.host()
                .store_read_all(&RefPath::assert_from(
                    b"/common_world_state/sequencer_pool_address"
                ))
                .unwrap(),
            pool_address.as_bytes()
        );

        // The applied upgrade is deleted, so a later call applies nothing.
        assert!(read_sequencer_upgrade(rk.common_world_state())
            .unwrap()
            .is_none());
        possible_sequencer_upgrade(rk.common_world_state_mut(), &mut base).unwrap();
        assert_eq!(
            read_sequencer_change_counter(rk.common_world_state()),
            U256::ONE
        );
    }

    // The precompile path bumps the counter at store-time (in
    // `EtherlinkVMDB::commit`). Applying the pending change later must *not* bump
    // it again -- otherwise a single change advances the counter by two and a
    // legitimately pre-signed next change would verify against a stale value.
    #[test]
    fn precompile_change_apply_does_not_increment_counter() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut common_world_state = host
            .load_or_create(COMMON_WORLD_STATE_KEYSPACE_NAME)
            .unwrap();

        // Simulate the precompile store-time effects: the pending change is
        // stored and the counter is bumped exactly once.
        store_sequencer_key_change(
            &mut common_world_state,
            EVMBasedSequencerKeyChange::new(test_public_key(), Timestamp::from(100i64)),
        )
        .unwrap();
        increment_sequencer_change_counter(&mut common_world_state).unwrap();
        assert_eq!(
            read_sequencer_change_counter(&common_world_state),
            U256::ONE
        );

        // Before activation nothing applies.
        possible_sequencer_key_change(
            &mut common_world_state,
            &mut base,
            Timestamp::from(50i64),
        )
        .unwrap();
        assert_eq!(
            read_sequencer_change_counter(&common_world_state),
            U256::ONE
        );
        assert!(read_sequencer_key_change(&common_world_state)
            .unwrap()
            .is_some());
        assert_eq!(read_sequencer(&common_world_state).unwrap(), None);

        // At/after activation the change applies but the counter is unchanged.
        possible_sequencer_key_change(
            &mut common_world_state,
            &mut base,
            Timestamp::from(100i64),
        )
        .unwrap();
        assert_eq!(
            read_sequencer_change_counter(&common_world_state),
            U256::ONE
        );
        // The new key is stored and the pending change is deleted.
        assert_eq!(
            read_sequencer(&common_world_state).unwrap(),
            Some(test_public_key())
        );
        assert!(read_sequencer_key_change(&common_world_state)
            .unwrap()
            .is_none());
    }

    fn upgrade_with(sequencer: PublicKey) -> SequencerUpgrade {
        SequencerUpgrade {
            sequencer,
            pool_address: H160::zero(),
            activation_timestamp: Timestamp::from(0i64),
        }
    }

    #[test]
    fn sequencer_upgrade_decode_rejects_off_curve_key() {
        // A secp256k1 key that decodes (length-only) but is not a point on the
        // curve must be rejected so it cannot become the sequencer key.
        let invalid = PublicKey::from_b58check(
            "sppk7bFP2oW86SDDFzqiDCMtbm8j4obhJ9AVYkG1XFzwz4ik6kGmM5V",
        )
        .unwrap();
        let encoded = rlp::encode(&upgrade_with(invalid));
        assert!(rlp::decode::<SequencerUpgrade>(&encoded).is_err());
    }

    #[test]
    fn sequencer_upgrade_decode_accepts_valid_key() {
        let valid = PublicKey::from_b58check(
            "edpkuSLWfVU1Vq7Jg9FucPyKmma6otcMHac9zG4oU1KMHSTBpJuGQ2",
        )
        .unwrap();
        let encoded = rlp::encode(&upgrade_with(valid));
        assert!(rlp::decode::<SequencerUpgrade>(&encoded).is_ok());
    }

    #[test]
    fn sequencer_upgrade_decode_rejects_invalid_ed25519() {
        // Unlike Michelson `key` literals, the sequencer key is fully
        // validated: an Ed25519 key that decodes (length-only) but is not a
        // valid point is rejected.
        let invalid = PublicKey::from_b58check(
            "edpktf7DydMTKVxjkGzpoCefNuUuSdTa7YVquqoVs2uTjNJ5iCqxLn",
        )
        .unwrap();
        let encoded = rlp::encode(&upgrade_with(invalid));
        assert!(rlp::decode::<SequencerUpgrade>(&encoded).is_err());
    }

    const KERNEL_BOOT_PATH: RefPath = RefPath::assert_from(b"/kernel/boot.wasm");

    #[test]
    fn upgrade_writes_the_revealed_kernel_at_its_absolute_path() {
        let mut host = MockKernelHost::default();
        // Several content pages, under a hash page.
        let kernel = vec![1u8; 10_000];
        let root_hash = prepare_preimages(&kernel, |_, preimage| {
            host.host.set_preimage(preimage);
        })
        .unwrap();
        let root_hash = *root_hash.as_ref();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        // Longer than the new kernel: none of its bytes must stay.
        host.store_write_all(&KERNEL_BOOT_PATH, &[2; 20_000])
            .unwrap();

        let (base, kernel_ks) = bk.base_and_kernel_mut();
        upgrade(&mut host, base, kernel_ks, root_hash).unwrap();

        assert_eq!(host.store_read_all(&KERNEL_BOOT_PATH).unwrap(), kernel);
        assert_eq!(
            bk.base().get(&KERNEL_ROOT_HASH_KEY),
            Some(root_hash.to_vec())
        );
    }

    /// Sets the preimages of a hash page over a content page, then a
    /// preimage that is not a page, and returns the root hash: a reveal of it
    /// writes the content page, then stops.
    fn tree_that_fails_after_a_page(
        host: &mut MockKernelHost,
    ) -> [u8; PREIMAGE_HASH_SIZE] {
        let content = host
            .host
            .set_preimage([&[0, 0, 0, 0, 4][..], b"page"].concat());
        let not_a_page = host.host.set_preimage(vec![0xff; 8]);
        let hashes = [content, not_a_page].concat();
        host.host.set_preimage(
            [&[1][..], &(hashes.len() as u32).to_be_bytes(), &hashes].concat(),
        )
    }

    #[test]
    fn upgrade_that_fails_after_a_page_restores_the_kernel() {
        let mut host = MockKernelHost::default();
        let root_hash = tree_that_fails_after_a_page(&mut host);
        let mut bk = crate::load_keyspaces(&mut host).unwrap();
        host.store_write_all(&KERNEL_BOOT_PATH, b"current kernel")
            .unwrap();

        let (base, kernel_ks) = bk.base_and_kernel_mut();
        assert!(matches!(
            upgrade(&mut host, base, kernel_ks, root_hash),
            Err(KernelUpgradeError::Reveal(DataRevealError::Reveal(
                RevealLoopError::Page {
                    error: SlicePageError::InvalidTag(Some(0xff)),
                    ..
                }
            )))
        ));
        assert_eq!(
            host.store_read_all(&KERNEL_BOOT_PATH).unwrap(),
            b"current kernel"
        );
        assert_eq!(bk.base().get(&KERNEL_ROOT_HASH_KEY), None);
    }

    #[test]
    fn upgrade_without_a_current_kernel_writes_the_new_kernel() {
        let mut host = MockKernelHost::default();
        let kernel = vec![1u8; 10_000];
        let root_hash = prepare_preimages(&kernel, |_, preimage| {
            host.host.set_preimage(preimage);
        })
        .unwrap();
        let root_hash = *root_hash.as_ref();
        let mut bk = crate::load_keyspaces(&mut host).unwrap();

        let (base, kernel_ks) = bk.base_and_kernel_mut();
        upgrade(&mut host, base, kernel_ks, root_hash).unwrap();

        assert_eq!(host.store_read_all(&KERNEL_BOOT_PATH).unwrap(), kernel);
    }
}
