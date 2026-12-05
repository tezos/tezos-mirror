// SPDX-FileCopyrightText: 2025 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2025 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

use revm::primitives::U256;
use tezos_ethereum::keyspace::KeySpaceExtU256;
use tezos_evm_logging::{log, Level::Info};
use tezos_smart_rollup_keyspace::extensions::KeySpaceExtRlp;
use tezos_smart_rollup_keyspace::{Key, KeySpace, KeySpaceError};

pub use evm_types::SequencerKeyChange;

/// Key of the pending sequencer key change that the `change_sequencer_key`
/// precompile stores, inside the `/common_world_state` keyspace.
pub const SEQUENCER_KEY_CHANGE_KEY: Key = Key::from_static(b"/sequencer_key_change");

/// Monotonic counter incremented on every sequencer key change (whether it
/// went through the [`change_sequencer_key`] precompile or a governance
/// upgrade). It is folded into the payload signed by the current sequencer when
/// rotating, so a captured `(publicKey, signature)` calldata is bound to one
/// specific counter value and cannot be replayed once the key has rotated again
/// (e.g. after cycling back to a previously-used key). The key is inside the
/// `/common_world_state` keyspace.
pub const SEQUENCER_KEY_CHANGE_COUNTER_KEY: Key =
    Key::from_static(b"/sequencer_change_counter");

pub fn store_sequencer_key_change<Host>(
    common_world_state: &mut Host,
    sequencer_key_change: SequencerKeyChange,
) -> Result<(), KeySpaceError>
where
    Host: KeySpace,
{
    log!(
        Info,
        "An L2 based sequencer key change is planned: {}",
        sequencer_key_change
    );
    common_world_state.store_rlp(&SEQUENCER_KEY_CHANGE_KEY, &sequencer_key_change)
}

/// Reads the pending sequencer key change. Returns `None` when no change is
/// pending. Errors when the stored value does not decode.
pub fn read_sequencer_key_change(
    common_world_state: &impl KeySpace,
) -> Result<Option<SequencerKeyChange>, KeySpaceError> {
    common_world_state.read_rlp(&SEQUENCER_KEY_CHANGE_KEY)
}

/// Removes the pending sequencer key change. Does nothing when no change is
/// pending.
pub fn remove_sequencer_key_change(common_world_state: &mut impl KeySpace) {
    common_world_state.delete(&SEQUENCER_KEY_CHANGE_KEY);
}

/// Reads the sequencer key change counter from the `/common_world_state`
/// keyspace. Returns zero when the key is absent or holds fewer than 32 bytes,
/// which every caller treats as "no change yet". This is the counter value the
/// *next* change must be signed against.
pub fn read_sequencer_change_counter(common_world_state: &impl KeySpace) -> U256 {
    common_world_state.get_evm_u256_le_or(&SEQUENCER_KEY_CHANGE_COUNTER_KEY, U256::ZERO)
}

/// Writes the sequencer key change counter to the `/common_world_state` keyspace.
/// Errors when the write fails.
pub fn write_sequencer_change_counter(
    common_world_state: &mut impl KeySpace,
    value: &U256,
) -> Result<(), KeySpaceError> {
    common_world_state.store_evm_u256_le(&SEQUENCER_KEY_CHANGE_COUNTER_KEY, value)
}

/// Increments the sequencer key change counter, so that the calldata of past
/// changes cannot be replayed. Signed (precompile) changes bump at store-time
/// — as soon as the change is stored, invalidating the captured signature —
/// through the layered state (see `LayeredState::store_sequencer_key_change`).
/// This helper is used by unsigned governance changes, which carry no
/// replayable signature and bump at apply-time. Either way a single change
/// advances the counter by exactly one. Errors when the write fails.
pub fn increment_sequencer_change_counter(
    common_world_state: &mut impl KeySpace,
) -> Result<(), KeySpaceError> {
    let next =
        read_sequencer_change_counter(common_world_state).saturating_add(U256::ONE);
    write_sequencer_change_counter(common_world_state, &next)
}
