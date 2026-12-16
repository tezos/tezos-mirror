// SPDX-FileCopyrightText: [2023] Serokell <hi@serokell.io>
//
// SPDX-License-Identifier: MIT

//! The "outer context" required for typechecking and interpreting Michelson.

#![allow(clippy::type_complexity)]
use crate::ast::big_map::{BigMapId, InMemoryLazyStorage, LazyStorage, LazyStorageError};
use crate::ast::micheline::IntoMicheline;
use crate::ast::michelson_address::AddressHash;
use crate::ast::Entrypoints;
use crate::ast::{Micheline, View};
use crate::ast::{Type, TypedValue};
use crate::gas::{Gas, OutOfGas};
use crate::typechecker::MichelineView;
use num_bigint::{BigInt, BigUint};
use std::collections::HashMap;
use tezos_crypto_rs::hash::ContractKt1Hash;
use tezos_crypto_rs::{hash::OperationHash, public_key_hash::PublicKeyHash};
use tezos_smart_rollup_keyspace::{KeyError, KeySpaceError};
use typed_arena::Arena;

/// Errors that can surface from
/// [`CtxTrait::lookup_view_storage_balance`]. "View does not exist on
/// this contract" is **not** an error variant — that case is signalled
/// by `Ok(None)`. Any `Err` here means the lookup itself could not be
/// fulfilled (corruption, I/O failure, serialization failure), and the
/// caller should surface it as a hard runtime failure rather than
/// collapsing it back to `V::Option(None)`.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum LookupViewError {
    /// Encoding the view's storage bytes failed. **Test-only in
    /// practice**: only reachable from the in-memory [`Ctx`] (which
    /// encodes a stored `Micheline` value on demand). The production
    /// `Ctx` in `etherlink_tezos_execution::mir_ctx` reads
    /// already-encoded bytes directly from durable storage and never
    /// re-encodes, so this variant is unreachable on the hot path.
    /// Kept on the trait so test contexts that synthesize Micheline
    /// can surface zarith encode failures faithfully.
    ///
    /// `Rc` because [`tezos_data_encoding::enc::BinError`] is not
    /// `Clone` (its `IOError` variant carries a non-`Clone`
    /// `std::io::Error`).
    #[error("encoding view storage failed: {0}")]
    Encode(std::rc::Rc<tezos_data_encoding::enc::BinError>),
    /// Decoding the contract's serialized code from durable storage
    /// failed.
    #[error("decoding contract code failed: {0}")]
    Decode(#[from] crate::serializer::DecodeError),
    /// The decoded code does not split into a valid script shape.
    #[error("splitting contract script failed: {0}")]
    SplitScript(#[from] crate::typechecker::TcError),
    /// Host-layer error: durable storage read or path failure on
    /// behalf of the originated contract being looked up. Stringified
    /// at the trait boundary because MIR is host-agnostic.
    #[error("host error during view lookup: {0}")]
    HostError(String),
    /// Gas exhaustion.
    #[error("{0}")]
    OutOfGas(#[from] OutOfGas),
}

impl LookupViewError {
    /// Whether this error is a resource exhaustion, see
    /// [crate::typechecker::TcError::is_out_of_gas], including an
    /// exhaustion while splitting the script of the contract.
    pub fn is_out_of_gas(&self) -> bool {
        match self {
            LookupViewError::OutOfGas(_) => true,
            LookupViewError::SplitScript(e) => e.is_out_of_gas(),
            _ => false,
        }
    }
}

impl From<tezos_data_encoding::enc::BinError> for LookupViewError {
    fn from(err: tezos_data_encoding::enc::BinError) -> Self {
        LookupViewError::Encode(std::rc::Rc::new(err))
    }
}

/// Errors from address registry I/O. The in-memory [Ctx] never produces them.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum AddressRegistryError {
    /// A read or a write of the registry failed. Aborts execution.
    #[error(transparent)]
    KeySpace(#[from] KeySpaceError),
    /// The key of a registry entry is not a valid key. Aborts execution.
    #[error(transparent)]
    Key(#[from] KeyError),
    /// The registry holds no counter, so it is not set up. Aborts execution.
    #[error("address registry has no counter")]
    MissingCounter,
    /// Gas exhausted charging a registry access; routed to `OutOfGas`.
    #[error(transparent)]
    OutOfGas(#[from] crate::gas::OutOfGas),
    /// The registry was already seeded with a nonzero counter.
    #[error("address registry already seeded with counter {0}")]
    AlreadySeeded(BigUint),
}

/// Whether the features of stateful accounts are enabled. A distinct type (not
/// a bare `bool`) so it cannot be transposed with an adjacent flag.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StatefulAccounts {
    /// Scripts can use SLH-DSA keys, key hashes and signatures.
    Enabled,
    /// They are refused, and so is `CHECK_SIGNATURE` on them.
    Disabled,
}

#[allow(missing_docs)]
pub trait TypecheckingCtx<'a> {
    fn gas(&mut self) -> &mut Gas;

    /// Whether the features of stateful accounts are enabled.
    fn stateful_accounts(&self) -> StatefulAccounts;

    /// Entrypoints of the contract at `address`, `None` when there is none.
    /// Fallible because a host-backed context reads the contract's code to
    /// answer and charges for it, so it must be able to report out of gas.
    fn lookup_entrypoints(
        &mut self,
        address: &AddressHash,
    ) -> Result<Option<HashMap<crate::ast::Entrypoint, crate::ast::Type>>, OutOfGas>;

    /// Get key and value types of the map.
    /// This returns None if the map with such ID is not present in the storage.
    fn big_map_get_type(
        &mut self,
        id: &BigMapId,
    ) -> Result<Option<(Type, Type)>, LazyStorageError>;
}

/// Typechecking context used to typecheck pushable values during the
/// typechecking of the PUSH instruction. Since neither contracts nor
/// big_maps are pushable, the lookup_contract and big_map_get_type
/// methods have trivial implementations.
pub struct PushableTypecheckingContext<'a> {
    /// Gas counter
    pub gas: &'a mut Gas,
    /// Whether the features of stateful accounts are enabled.
    pub stateful_accounts: StatefulAccounts,
}

impl<'a, 'b> TypecheckingCtx<'a> for PushableTypecheckingContext<'b> {
    fn gas(&mut self) -> &mut Gas {
        self.gas
    }

    fn stateful_accounts(&self) -> StatefulAccounts {
        self.stateful_accounts
    }

    fn lookup_entrypoints(
        &mut self,
        _address: &AddressHash,
    ) -> Result<Option<HashMap<crate::ast::Entrypoint, crate::ast::Type>>, OutOfGas> {
        Ok(None)
    }

    fn big_map_get_type(
        &mut self,
        _id: &BigMapId,
    ) -> Result<Option<(Type, Type)>, LazyStorageError> {
        Ok(None)
    }
}

#[allow(missing_docs)]
pub trait CtxTrait<'a>: TypecheckingCtx<'a> {
    fn amount(&self) -> i64;

    fn balance(&self) -> i64;

    fn level(&self) -> BigUint;

    fn sender(&self) -> AddressHash;

    fn source(&self) -> PublicKeyHash;

    fn min_block_time(&self) -> BigUint;

    fn chain_id(&self) -> tezos_crypto_rs::hash::ChainId;

    fn self_address(&self) -> AddressHash;

    fn voting_power(&self, pkh: &PublicKeyHash) -> BigUint;

    fn now(&self) -> BigInt;

    fn total_voting_power(&self) -> BigUint;

    fn operation_group_hash(&self) -> &OperationHash;

    fn origination_counter(&mut self) -> u32;

    fn operation_counter(&mut self) -> u128;

    fn lazy_storage(&mut self) -> Box<&mut dyn LazyStorage<'a>>;

    /// Looks up a view definition together with the contract's storage and balance.
    ///
    /// Returns the view named `name` from `contract`, along with:
    /// - the Micheline storage type,
    /// - the packed (serialized) storage,
    /// - the contract balance in mutez.
    ///
    /// Returns [`Ok(None)`] iff the contract is not originated, or it
    /// is originated but does not declare a view named `name`. Both
    /// cases match L1 VIEW semantics, which pushes `V::Option(None)`
    /// on the stack so the caller can `IF_NONE` over it. Every other
    /// failure mode — host I/O, corrupted contract code/storage,
    /// balance overflow, encoding failure — surfaces as a typed
    /// [`LookupViewError`]; implementations must not collapse those
    /// into [`Ok(None)`], as that would silently impersonate a
    /// missing view.
    fn lookup_view_storage_balance(
        &mut self,
        contract: &ContractKt1Hash,
        name: &str,
        arena: &'a Arena<Micheline<'a>>,
    ) -> Result<
        Option<(MichelineView<Micheline<'a>>, Micheline<'a>, Vec<u8>, i64)>,
        LookupViewError,
    >;

    /// Override the execution context for a view call.
    /// Sets `self_address`, `sender`, `amount`, and `balance`.
    fn set_view_context(
        &mut self,
        self_address: AddressHash,
        sender: AddressHash,
        amount: i64,
        balance: i64,
    );

    /// Hook called by `VIEW` before the standard view-code dispatch,
    /// so the embedder can expose runtime-defined synthetic views.
    /// `None` falls through to the standard dispatch;
    /// `Some(Ok(Some(_)))` pushes `Some value`; `Some(Ok(None))`
    /// pushes `None` (caller-visible failure); `Some(Err(_))`
    /// propagates as an interpret error.
    ///
    /// **Type soundness:** the value the embedder returns in the
    /// `Some(Ok(Some(_)))` branch must be of the declared
    /// `return_type` — the typechecker has already inferred the
    /// caller's post-stack as `option return_type`, so a mismatch
    /// would violate the typed-stack invariant. On any declared-type
    /// mismatch the embedder must choose between `None`
    /// (fall through to the standard dispatch, in case some
    /// on-chain view with the same name exists) and `Some(Ok(None))`
    /// (short-circuit to a `None` push). Choose `Some(Ok(None))`
    /// only when the synthetic-view target is guaranteed to have no
    /// on-chain views (e.g. an enshrined contract with no real
    /// storage).
    fn try_dispatch_enshrined_view(
        &mut self,
        _kt1: &ContractKt1Hash,
        _name: &str,
        _input: &TypedValue<'a>,
        _return_type: &Type,
        _arena: &'a Arena<Micheline<'a>>,
    ) -> Option<Result<Option<TypedValue<'a>>, crate::interpreter::InterpretError>> {
        None
    }

    /// Runs the view `name` of the implicit account `account` on `input`, of
    /// type `arg_type`. `Ok(None)` makes `VIEW` push `None`: the account has
    /// no such view, or not of these types.
    ///
    /// The result must be of type `return_type`. The implementation charges
    /// the lookup and the view.
    fn run_implicit_view(
        &mut self,
        _account: &PublicKeyHash,
        _name: &str,
        _input: &TypedValue<'a>,
        _arg_type: &Type,
        _return_type: &Type,
    ) -> Result<Option<TypedValue<'a>>, crate::interpreter::InterpretError> {
        Ok(None)
    }

    /// Register an address and return its unique index, or return the existing
    /// index if already registered.
    fn index_address(
        &mut self,
        address: &AddressHash,
    ) -> Result<BigUint, AddressRegistryError>;

    /// Look up the index of a registered address. `&mut self` lets host
    /// implementations charge gas for the storage read.
    fn get_address_index(
        &mut self,
        address: &AddressHash,
    ) -> Result<Option<BigUint>, AddressRegistryError>;
}

/// Standalone implementation of the MIR execution context, used for tests,
/// examples, and the TZT runner. For the real Etherlink kernel context, see
/// `tezos_execution::mir_ctx::Ctx`.
pub struct Ctx<'a> {
    /// [Gas] counter. Defaults to [`Gas::default()`]
    pub gas: Gas,
    /// Whether the features of stateful accounts are enabled. Defaults to [`StatefulAccounts::Enabled`].
    pub stateful_accounts: StatefulAccounts,
    /// Transfer amount that initiated this execution. Defaults to `0`
    pub amount: i64,
    /// Contract balance. Defaults to `0`.
    pub balance: i64,
    /// Current blockchain level. Defaults to `0`.
    pub level: BigUint,
    /// Transfer sender, i.e. the contract that initiated the current internal
    /// transaction. The result of the `SENDER` instruction. Defaults to
    /// `KT1BEqzn5Wx8uJrZNvuS9DVHmLvG9td3fDLi`.
    pub sender: AddressHash,
    /// Transfer source, i.e. the contract that initiated and signed the current
    /// transaction. The result of the `SOURCE` instruction. Note that in a
    /// regular blockchain, this is necessarily an implicit account. Defaults to
    /// `tz1TSbthBCECxmnABv73icw7yyyvUWFLAoSP`.
    pub source: PublicKeyHash,
    /// Minimal block time in seconds. The result of the `MIN_BLOCK_TIME`
    /// instruciton. Defaults to `1`.
    pub min_block_time: BigUint,
    /// Identifier of the chain where the script is being executed. The result
    /// of the `CHAIN_ID` instruction. Defaults to `NetXynUjJNZm7wi`.
    pub chain_id: tezos_crypto_rs::hash::ChainId,
    /// Address of the contract being executed. The result of the `SELF_ADDRESS`
    /// instruction. Defaults to `KT1BEqzn5Wx8uJrZNvuS9DVHmLvG9td3fDLi`.
    pub self_address: AddressHash,
    /// A map of contract addresses to their entrypoints. It only needs to
    /// work with smart contract and smart rollup addresses, as implicit
    /// accounts don't really have entrypoints. For a given address, the map
    /// returns either [None], meaning the contract doesn't exist, or
    /// [`Some(entrypoints)`] with the map of its entrypoints. See also
    /// [Self::set_known_contracts]. Defaults to empty.
    lookup_entrypoints: HashMap<AddressHash, Entrypoints>,
    /// A map of contract addresses to their views. It only
    /// needs to work with smart contract, defaulting to [None] otherwise.
    pub views: HashMap<AddressHash, HashMap<String, View<'a>>>,
    /// A map of contract addresses to their storage. It only
    /// needs to work with smart contract, defaulting to [None] otherwise.
    pub storage: HashMap<AddressHash, (Type, TypedValue<'a>)>,
    /// A map of public key hashes (i.e. effectively implicit account
    /// addresses) to their corresponding voting powers. If a given key hash
    /// is absent, its voting power is assumed to be `0`. See also
    /// [Self::set_voting_powers], which also sets [Self::total_voting_power]
    /// consistently. Defaults to empty.
    voting_powers: HashMap<PublicKeyHash, BigUint>,
    /// The minimal injection time for the current block, as a unix timestamp
    /// (in seconds). Defaults to `0`.
    pub now: BigInt,
    /// Total voting power. Automatically set by [Self::set_voting_powers] to
    /// the sum of all values in [Self::voting_powers]. Defaults to `0`.
    total_voting_power: BigUint,
    /// Hash for the current operation group. This will be used to generate
    /// contract addresses for newly-created contracts (via `CREATE_CONTRACT`
    /// instruction). Defaults to
    /// `onvsLP3JFZia2mzZKWaFuFkWg2L5p3BDUhzh5Kr6CiDDN3rtQ1D`.
    pub operation_group_hash: OperationHash,
    // NB: lifetime is mandatory if we want to use types implementing with
    // references inside for LazyStorage, and we do due to how Runtime is passed
    // as &mut
    /// Storage for `big_map`s. By default uses [InMemoryLazyStorage], but can
    /// admit a custom implementation of [LazyStorage] trait. Defaults to a new,
    /// empty, [InMemoryLazyStorage].
    pub big_map_storage: InMemoryLazyStorage<'a>,
    /// Index of the next contract to originate. Returned then incremented
    /// for each `CREATE_CONTRACT` (use-then-increment). Defaults to `0`.
    origination_counter: u32,
    /// Operation counter used as a nonce for operations. Defaults to `0`.
    operation_counter: u128,
    /// A map of contract KT1 addresses to their balances (in mutez).
    /// Used by [`lookup_view_storage_balance`](CtxTrait::lookup_view_storage_balance) to
    /// return the target contract's balance during view execution. Defaults to empty.
    pub balances: HashMap<ContractKt1Hash, i64>,
    /// Maps each `AddressHash` to its unique index. The null address is
    /// pre-registered at index 0, as on L1.
    address_registry: HashMap<AddressHash, BigUint>,
}

impl<'a> Ctx<'a> {
    /// Forcibly set the operation counter. This is mostly useful for testing purposes.
    pub fn set_operation_counter(&mut self, v: u128) {
        self.operation_counter = v;
    }

    /// Set [Self::lookup_entrypoints] by providing something that can convert
    /// to [`HashMap<AddressHash, Entrypoints>`].
    pub fn set_known_contracts(
        &mut self,
        v: impl Into<HashMap<AddressHash, Entrypoints>>,
    ) {
        self.lookup_entrypoints = v.into();
    }

    /// Set [Self::big_map_storage] by providing an [InMemoryLazyStorage].
    pub fn set_big_map_storage(&mut self, v: InMemoryLazyStorage<'a>) {
        self.big_map_storage = v;
    }

    /// Set [Self::voting_powers] and a consistent value for
    /// [Self::total_voting_power] by providing something that converts into
    /// [`HashMap<PublicKeyHash, BigUint>`]. [Self::total_voting_power] is set
    /// to the sum of all values.
    pub fn set_voting_powers(&mut self, v: impl Into<HashMap<PublicKeyHash, BigUint>>) {
        let map: HashMap<PublicKeyHash, BigUint> = v.into();
        self.total_voting_power = map.values().sum();
        self.voting_powers = map;
    }

    /// Forcibly set [Self::total_voting_power], overriding the value derived
    /// from [Self::set_voting_powers]. In a real chain the total voting power
    /// is the network-wide total, which need not equal the sum of the
    /// individually specified voting powers.
    pub fn set_total_voting_power(&mut self, v: BigUint) {
        self.total_voting_power = v;
    }

    /// Forcibly set an origination counter. Mostly useful in tests.
    pub fn set_origination_counter(&mut self, v: u32) {
        self.origination_counter = v;
    }
}

impl Default for Ctx<'_> {
    fn default() -> Self {
        Ctx {
            gas: Gas::default(),
            stateful_accounts: StatefulAccounts::Enabled,
            balance: 0,
            amount: 0,
            level: 0u32.into(),
            now: 0i32.into(),
            min_block_time: 1u32.into(),
            // the default chain id is NetXynUjJNZm7wi, which is also the default chain id of octez-client in mockup mode
            chain_id: tezos_crypto_rs::hash::ChainId::try_from(vec![
                0xf3, 0xd4, 0x85, 0x54,
            ])
            .unwrap(),
            self_address: "KT1BEqzn5Wx8uJrZNvuS9DVHmLvG9td3fDLi".try_into().unwrap(),
            sender: "KT1BEqzn5Wx8uJrZNvuS9DVHmLvG9td3fDLi".try_into().unwrap(),
            source: "tz1TSbthBCECxmnABv73icw7yyyvUWFLAoSP".try_into().unwrap(),
            lookup_entrypoints: HashMap::new(),
            voting_powers: HashMap::new(),
            total_voting_power: 0u32.into(),
            big_map_storage: InMemoryLazyStorage::new(),
            views: HashMap::new(),
            storage: HashMap::new(),
            operation_counter: 0,
            operation_group_hash: OperationHash::from_base58_check(
                "onvsLP3JFZia2mzZKWaFuFkWg2L5p3BDUhzh5Kr6CiDDN3rtQ1D",
                // "2EouXpxkPGxAvVKCpdCJnfp2wEMWR7Up5DERRZ1Yo99xCLjkCVuq",
            )
            .unwrap(),
            origination_counter: 0,
            balances: HashMap::new(),
            address_registry: HashMap::from([(
                AddressHash::default(),
                BigUint::from(0u32),
            )]),
        }
    }
}

impl<'a> TypecheckingCtx<'a> for Ctx<'a> {
    fn gas(&mut self) -> &mut Gas {
        &mut self.gas
    }

    fn stateful_accounts(&self) -> StatefulAccounts {
        self.stateful_accounts
    }

    fn lookup_entrypoints(
        &mut self,
        address: &AddressHash,
    ) -> Result<Option<HashMap<crate::ast::Entrypoint, crate::ast::Type>>, OutOfGas> {
        Ok(self.lookup_entrypoints.get(address).cloned())
    }

    fn big_map_get_type(
        &mut self,
        id: &BigMapId,
    ) -> Result<Option<(Type, Type)>, LazyStorageError> {
        self.big_map_storage.big_map_get_type(id)
    }
}

impl<'a> CtxTrait<'a> for Ctx<'a> {
    fn amount(&self) -> i64 {
        self.amount
    }

    fn balance(&self) -> i64 {
        self.balance
    }

    fn level(&self) -> BigUint {
        self.level.clone()
    }

    fn sender(&self) -> AddressHash {
        self.sender.clone()
    }

    fn source(&self) -> PublicKeyHash {
        self.source.clone()
    }

    fn min_block_time(&self) -> BigUint {
        self.min_block_time.clone()
    }

    fn chain_id(&self) -> tezos_crypto_rs::hash::ChainId {
        self.chain_id.clone()
    }

    fn self_address(&self) -> AddressHash {
        self.self_address.clone()
    }

    fn voting_power(&self, pkh: &PublicKeyHash) -> BigUint {
        self.voting_powers
            .get(pkh)
            .cloned()
            .unwrap_or(BigUint::ZERO)
    }

    fn now(&self) -> BigInt {
        self.now.clone()
    }

    fn total_voting_power(&self) -> BigUint {
        self.total_voting_power.clone()
    }

    fn operation_group_hash(&self) -> &OperationHash {
        &self.operation_group_hash
    }

    fn origination_counter(&mut self) -> u32 {
        // Use-then-increment like Tezos L1: first CREATE_CONTRACT uses index 0.
        let current = self.origination_counter;
        self.origination_counter += 1;
        current
    }

    fn operation_counter(&mut self) -> u128 {
        let current = self.operation_counter;
        self.operation_counter += 1;
        current
    }

    fn lazy_storage(&mut self) -> Box<&mut dyn LazyStorage<'a>> {
        Box::new(&mut self.big_map_storage)
    }

    fn lookup_view_storage_balance(
        &mut self,
        contract: &ContractKt1Hash,
        view_name: &str,
        arena: &'a Arena<Micheline<'a>>,
    ) -> Result<
        Option<(MichelineView<Micheline<'a>>, Micheline<'a>, Vec<u8>, i64)>,
        LookupViewError,
    > {
        let addr = AddressHash::Kt1(contract.clone());
        let Some(contract_view) = self.views.get(&addr).and_then(|m| m.get(view_name))
        else {
            return Ok(None);
        };
        let view = MichelineView {
            input_type: contract_view
                .input_type
                .into_micheline_optimized_legacy(arena, &mut self.gas)?,
            output_type: contract_view
                .output_type
                .into_micheline_optimized_legacy(arena, &mut self.gas)?,
            code: contract_view.code.clone(),
        };
        let Some((storage_ty, storage)) = self.storage.get(&addr) else {
            return Ok(None);
        };
        let mich_storage_ty =
            storage_ty.into_micheline_optimized_legacy(arena, &mut self.gas)?;
        let mich_storage = storage
            .clone()
            .into_micheline_optimized_legacy(arena, &mut self.gas)?;
        let view_balance = self.balances.get(contract).cloned().unwrap_or(0);
        let encoded = mich_storage.encode(&mut self.gas)??;
        Ok(Some((view, mich_storage_ty, encoded, view_balance)))
    }

    fn set_view_context(
        &mut self,
        self_address: AddressHash,
        sender: AddressHash,
        amount: i64,
        balance: i64,
    ) {
        self.self_address = self_address;
        self.sender = sender;
        self.amount = amount;
        self.balance = balance;
    }

    fn index_address(
        &mut self,
        address: &AddressHash,
    ) -> Result<BigUint, AddressRegistryError> {
        if let Some(index) = self.address_registry.get(address) {
            return Ok(index.clone());
        }
        // Indices are contiguous from 0, so the next free index is the map length.
        let index = BigUint::from(self.address_registry.len());
        self.address_registry.insert(address.clone(), index.clone());
        Ok(index)
    }

    fn get_address_index(
        &mut self,
        address: &AddressHash,
    ) -> Result<Option<BigUint>, AddressRegistryError> {
        Ok(self.address_registry.get(address).cloned())
    }
}
