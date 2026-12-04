// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The ledger interface: the primitive mutators [`Token`] is built on,
//! and the errors they raise.
//!
//! [`Token`]: crate::Token

use tezosx_types::{Mutez, Wei};
use thiserror::Error;

use crate::token::{AccountRef, EvmHolder, Sink, Source, TezosHolder};

/// Why a native-token move failed. Generic over the amount unit, so
/// both ledgers report failures in their own denomination without
/// either one's unit appearing in a variant meant for both, and over
/// the error a ledger implementation reports for its own failures.
#[derive(Debug, PartialEq, Eq, Error)]
pub enum TokenError<A: core::fmt::Debug, E = String> {
    /// The giver does not hold `amount`.
    #[error("balance of {holder:?} is {balance:?}, less than {amount:?}")]
    BalanceTooLow {
        holder: AccountRef,
        balance: A,
        amount: A,
    },
    /// Crediting `amount` would take the receiver past the largest
    /// representable balance.
    #[error("crediting {amount:?} to {holder:?} overflows its balance {balance:?}")]
    BalanceOverflow {
        holder: AccountRef,
        balance: A,
        amount: A,
    },
    /// A container still holds `balance` after the drain that should
    /// have emptied it: what was put in it and what was taken out
    /// disagree.
    #[error("{holder:?} still holds {balance:?} after its drain")]
    NotDrained { holder: AccountRef, balance: A },
    /// The ledger implementation failed for a reason of its own — a
    /// storage error, a decoding error — reported as it described it.
    /// The description is built on the failing path only.
    #[error("ledger backend failed: {0}")]
    Backend(E),
}

/// Primitive mutators of the wei-denominated ledger, implemented by the
/// crate that owns the balances.
///
/// The four methods are the complete set: nothing else may move value on
/// this ledger. They are on the workspace `disallowed-methods` list, so
/// calling one outside [`Token`] fails the clippy run CI performs with
/// `--deny warnings`. Implementing them is not calling them.
///
/// [`Token`]: crate::Token
pub trait EvmLedger {
    /// Add `amount` to `holder`'s balance.
    fn credit(&mut self, holder: &EvmHolder, amount: Wei) -> Result<(), TokenError<Wei>>;

    /// Take `amount` off `holder`'s balance.
    fn debit(&mut self, holder: &EvmHolder, amount: Wei) -> Result<(), TokenError<Wei>>;

    /// Account for `amount` entering this ledger from `source`.
    fn record_mint(
        &mut self,
        source: &Source,
        amount: Wei,
    ) -> Result<(), TokenError<Wei>>;

    /// Account for `amount` leaving this ledger into `sink`.
    fn record_burn(&mut self, sink: &Sink, amount: Wei) -> Result<(), TokenError<Wei>>;
}

/// Primitive mutators of the mutez-denominated ledger, implemented by
/// the crate that owns the balances.
///
/// The four methods are the complete set: nothing else may move value on
/// this ledger. They are sealed: only [`Token`] calls them.
///
/// [`Token`]: crate::Token
pub trait TezosLedger {
    /// What the implementation reports when it fails for a reason of its
    /// own.
    type Error: core::fmt::Debug;

    /// Add `amount` to `holder`'s balance.
    fn credit(
        &mut self,
        holder: &TezosHolder,
        amount: Mutez,
    ) -> Result<(), TokenError<Mutez, Self::Error>>;

    /// Take `amount` off `holder`'s balance.
    fn debit(
        &mut self,
        holder: &TezosHolder,
        amount: Mutez,
    ) -> Result<(), TokenError<Mutez, Self::Error>>;

    /// Account for `amount` entering this ledger from `source`.
    fn record_mint(
        &mut self,
        source: &Source,
        amount: Mutez,
    ) -> Result<(), TokenError<Mutez, Self::Error>>;

    /// Account for `amount` leaving this ledger into `sink`.
    fn record_burn(
        &mut self,
        sink: &Sink,
        amount: Mutez,
    ) -> Result<(), TokenError<Mutez, Self::Error>>;
}
