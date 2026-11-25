// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

mod error;
mod evm_journal;
mod layered_state;
mod michelson_journal;
mod tezosx_journal;

pub use error::LayeredStateError;
pub use evm_journal::{CracTransactionInfo, EvmJournal};
pub use layered_state::LayeredState;
pub use michelson_journal::{
    DispatchSlotError, MichelsonJournal, TemporaryBigMapIdAllocator,
};
pub use tezosx_journal::{
    CracId, GlobalCheckpointDepths, HttpTrace, TezosXHashes, TezosXJournal,
};
// Re-exported for callers that reach the originator through the journal;
// the type itself is runtime-agnostic and defined in `tezosx-types`.
pub use tezosx_types::OriginalSource;
// Re-exported because [`CracId::mock`] / [`TezosXJournal::mock`] take a
// `RuntimeId`: callers building a journal can name the origin runtime without
// taking a separate dependency on `tezosx-types`.
pub use tezosx_types::RuntimeId;
