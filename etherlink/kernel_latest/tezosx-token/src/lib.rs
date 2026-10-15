// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The kernel's native-token module.
//!
//! Every kernel-authored move of native tez is a [`Token`] call. A
//! [`Token`] entry point takes a giver and a receiver, so each move
//! names where the value comes from and where it goes: between two
//! holders, from a typed [`Source`] (a mint), or to a typed [`Sink`] (a
//! burn). One call performs both legs and returns the pair of
//! [`BalanceUpdate`]s describing them, so no code path can perform one
//! and forget the other. Undoing a move that failed halfway is not this
//! crate's job: it belongs to the rollback frame the caller holds.
//!
//! The crate owns the vocabulary and the policy, not the storage: the
//! primitive mutators are the [`EvmLedger`] and [`TezosLedger`] methods,
//! each implemented by the crate that physically holds the balances and
//! sealed off from everybody else (see the traits). So `grep "Token::"`
//! enumerates every native-token flow the kernel authors.

mod ledger;
mod token;

pub use ledger::{EvmLedger, TezosLedger, TokenError};
pub use token::{
    AccountRef, BalanceUpdate, Change, EvmHolder, Giver, Receiver, Sink, Source,
    TezosHolder, Token, TransferUpdates,
};
