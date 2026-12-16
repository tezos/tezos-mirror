// SPDX-FileCopyrightText: [2023] Serokell <hi@serokell.io>
//
// SPDX-License-Identifier: MIT

//! Michelson interpreter definitions. Most functions are defined on
//! [Instruction] and [ContractScript], see there for more.

use checked::Checked;
use cryptoxide::hashing::{blake2b_256, keccak256, sha256, sha3_256, sha512};
use num_bigint::{BigInt, BigUint, Sign};
use num_integer::Integer;
use num_traits::{Signed, ToPrimitive, Zero};
use rpds::{RedBlackTreeMap, RedBlackTreeSet};
use std::cmp::min;
use std::collections::BTreeSet;
use std::ops::{Shl, Shr};
use std::rc::Rc;
use tezos_crypto_rs::hash::OperationHash;
use tezos_crypto_rs::{
    blake2b::digest_160, hash::ContractKt1Hash, CryptoError, PublicKeySignatureVerifier,
    PublicKeyWithHash,
};
use typed_arena::Arena;

use crate::ast::big_map::{
    apply_deferred_big_map_updates, dump_big_map_walk, dump_big_map_walk_shared,
    remove_unreferenced_big_maps, BigMap, LazyStorageError,
};
use crate::ast::*;
#[cfg(feature = "bls")]
use crate::bls;
use crate::context::{CtxTrait, TypecheckingCtx};
use crate::gas::{interpret_cost, CompareError, CostOverflow, OutOfGas};
use crate::lexer::Prim;
use crate::serializer::DecodeError;
use crate::stack::*;
use crate::typechecker::{
    type_props::TypeProperty, typecheck_contract_address, typecheck_value,
    typecheck_value_with_views, AllowForgedLazyStorageId, TcError, TypecheckViews,
};

/// Errors possible during interpretation.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum InterpretError {
    /// Interpreter ran out of gas.
    #[error("Gas_exhaustion")]
    OutOfGas,
    /// Cryptographic error.
    #[error(transparent)]
    CryptoError(#[from] CryptoError),
    /// Interpreter reached a `FAILWITH` instruction. Carries the type of the
    /// failed value and its binary Micheline, unparsed in optimized legacy
    /// mode. L1 unparses it in `Optimized` mode instead, so combs of 4 or
    /// more elements differ (see https://linear.app/tezos/issue/L2-2260).
    #[error("script reached FAILWITH instruction")]
    FailedWith {
        /// Type of the value raised by FAILWITH
        ty: MichelineBytes,
        /// Value raised by FAILWITH
        with: MichelineBytes,
    },
    /// Encountered an argument outside of the bounds defined in the documentation. We keep the message prompted by the octez implementaiton.
    #[error("Overflow")]
    Overflow,
    /// An error occurred when working with `big_map` storage.
    #[error("lazy storage error: {0}")]
    LazyStorageError(#[from] LazyStorageError),
    /// Looking up a contract's view (for `VIEW`) failed because the
    /// surrounding context could not produce the view's storage —
    /// host I/O, decoded-code corruption, balance overflow, or an
    /// in-memory encoding failure. Distinct from "view not found",
    /// which is signalled by `Ok(None)` and pushed as `V::Option(None)`
    /// without raising an error.
    #[error("view lookup error: {0}")]
    ViewLookupError(#[from] crate::context::LookupViewError),
    /// Error when encoding serialized data
    #[error("encoding error: {0}")]
    EncodeError(#[from] tezos_data_encoding::enc::BinError),
    /// Error when decoding serialized data
    #[error(transparent)]
    DecodeError(#[from] DecodeError),
    /// Error when typechecking unserialized data
    #[error(transparent)]
    TcError(#[from] TcError),
    /// A cost-helper overflowed while computing a gas cost (the helpers do
    /// pure cost arithmetic; gas is charged separately at the call site).
    /// Distinct from [`InterpretError::OutOfGas`] (a direct `Gas::consume`
    /// exhaustion) and kept structure-preserving rather than flattened.
    #[error(transparent)]
    CostOverflow(#[from] CostOverflow),
    /// Comparison-cost failure (cost computation, or an attempt to compare
    /// incomparable values).
    #[error(transparent)]
    CompareError(#[from] CompareError),
    /// A stack access went out of bounds inside the interpreter. Stays a
    /// structured variant resolved at the right depth: stack errors that
    /// spawn in the interpreter propagate directly via `?` instead of
    /// detouring through `TcError`.
    #[error(transparent)]
    StackOob(#[from] StackOob),
    #[allow(missing_docs)]
    #[error(transparent)]
    EnshrinedViewDispatch(#[from] EnshrinedViewDispatchError),
    /// A single execution produced more than L1's 65,535 internal
    /// operations (matching L1's `Too_many_internal_operations`).
    #[error("too many internal operations")]
    TooManyInternalOperations,
    /// No account can have this address (tz6).
    #[error("{0} cannot be the address of an account")]
    ForbiddenImplicitAccount(PublicKeyHash),
    /// Internal invariant violation reachable only on a typechecker bug or
    /// malformed input — analogous to [`TcError::InternalError`] but raised
    /// from the interpreter side, so the value lands directly in
    /// `InterpretError` without detouring through `TcError`.
    #[error("internal interpreter error: {0}")]
    InternalError(InterpretInvariant),
    /// Non-recoverable kernel storage failure from the address registry;
    /// aborts contract execution. Carries the abort-worthy variants
    /// (`KeySpace`, `Key`, `MissingCounter`, `AlreadySeeded`). The `From`
    /// impl below routes `OutOfGas` to [`InterpretError::OutOfGas`].
    #[error("address registry error: {0}")]
    AddressRegistryError(crate::context::AddressRegistryError),
}

impl From<crate::context::AddressRegistryError> for InterpretError {
    fn from(e: crate::context::AddressRegistryError) -> Self {
        use crate::context::AddressRegistryError;
        match e {
            AddressRegistryError::OutOfGas(_) => InterpretError::OutOfGas,
            e @ (AddressRegistryError::KeySpace(_)
            | AddressRegistryError::Key(_)
            | AddressRegistryError::MissingCounter
            | AddressRegistryError::AlreadySeeded(_)) => {
                InterpretError::AddressRegistryError(e)
            }
        }
    }
}

/// The binary Micheline of a value. Its `Display` and `Debug` both render it
/// as hex, one byte at a time, so that a bounded sink (see
/// [`crate::bounded_fmt`]) stops the render early.
#[derive(Clone, PartialEq, Eq)]
pub struct MichelineBytes(pub Vec<u8>);

impl std::fmt::Display for MichelineBytes {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("0x")?;
        for byte in &self.0 {
            write!(f, "{byte:02x}")?;
        }
        Ok(())
    }
}

impl std::fmt::Debug for MichelineBytes {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(self, f)
    }
}

/// The string "FAILWITH value too large" in binary Micheline: the string tag,
/// the 4-byte length (24), then the UTF-8 bytes. A `FAILWITH` reports it in
/// place of its value when the binary Micheline of the value and of its type
/// takes more than [`crate::bounded_fmt::MAX_INTERPRET_ERROR_RENDER_BYTES`].
pub const FAILWITH_PLACEHOLDER_BYTES: &[u8] =
    b"\x01\x00\x00\x00\x18FAILWITH value too large";

/// The binary Micheline of the type `string`: the tag of a primitive without
/// arguments, then the code of `string`.
pub const FAILWITH_PLACEHOLDER_TYPE_BYTES: &[u8] = &[0x03, 0x68];

/// Categorises invariant violations reachable only on a typechecker bug or
/// malformed Micheline that bypassed typechecking. Mirrors
/// [`crate::typechecker::TcInvariant`] on the interpreter side: variants
/// either have no payload (single-site invariants where the tag alone
/// identifies the broken precondition) or carry typed, equality-stable
/// fields (`&'static str`) that preserve forensic context without the
/// brittleness of formatted strings.
#[allow(missing_docs)]
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum InterpretInvariant {
    #[error("attempted to pop from an empty value stack")]
    EmptyValueStackPop,
    #[error("type mismatch when popping the value stack: expected {expected}")]
    TypeMismatchOnPop { expected: &'static str },
    #[error("type mismatch on the top of the value stack: expected {expected}")]
    TypeMismatchOnTop { expected: &'static str },
    #[error("type mismatch on a typed value: expected {expected}")]
    TypeMismatch { expected: &'static str },
    #[error("unreachable interpreter state reached")]
    UnreachableState,
    #[error("script result was not a `pair operation_list storage`")]
    ExpectedPairResult,
    #[error("script result's operation field was not `list operation`")]
    ExpectedListOperation,
    #[error("script result's operation list contained a non-operation element")]
    ExpectedOperationElement,
    #[error("borrowed unparser reached a value it does not unparse")]
    UnsupportedUnparsing,
    #[error("borrowed unparser reached a value that is not {0}")]
    UnparsedValueLacksProperty(TypeProperty),
}

#[allow(missing_docs)]
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum EnshrinedViewDispatchError {
    #[error(
        "enshrined view dispatch: could not resolve caller alias in the peer runtime"
    )]
    AliasResolution,
    /// Destination string supplied by the Michelson caller could not be
    /// parsed into a valid URL. Caller-side mistake — routes to 400.
    #[error("enshrined view dispatch: invalid destination {destination:?}")]
    InvalidDestination { destination: String },
    /// Kernel-side request construction failure (header assembly, body
    /// construction). Routes to 500.
    #[error("enshrined view dispatch: could not build dispatch request")]
    DispatchSetup,
    #[error(
        "enshrined view dispatch: unclassifiable peer-runtime response: status {status}"
    )]
    UnclassifiableResponse { status: u16 },
}

impl InterpretError {
    /// Whether this error is a resource exhaustion, see
    /// [TcError::is_out_of_gas], including the exhaustions nested in a
    /// typechecking, lazy storage or view lookup error.
    pub fn is_out_of_gas(&self) -> bool {
        match self {
            InterpretError::OutOfGas
            | InterpretError::CostOverflow(_)
            | InterpretError::CompareError(CompareError::Cost(_))
            | InterpretError::CompareError(CompareError::OutOfGas(_)) => true,
            InterpretError::TcError(e) => e.is_out_of_gas(),
            InterpretError::LazyStorageError(e) => e.is_out_of_gas(),
            InterpretError::ViewLookupError(e) => e.is_out_of_gas(),
            _ => false,
        }
    }

    /// Returns the error of a `FAILWITH` of the string `s`.
    pub fn failed_with_string(s: &str) -> Self {
        let mut with = Vec::new();
        crate::serializer::put_string(s, &mut with);
        InterpretError::FailedWith {
            ty: MichelineBytes(FAILWITH_PLACEHOLDER_TYPE_BYTES.to_vec()),
            with: MichelineBytes(with),
        }
    }
}

impl ContractInterpretError {
    /// Whether this error is a resource exhaustion, see
    /// [TcError::is_out_of_gas].
    pub fn is_out_of_gas(&self) -> bool {
        match self {
            ContractInterpretError::TcError(e) => e.is_out_of_gas(),
            ContractInterpretError::InterpretError(e) => e.is_out_of_gas(),
            ContractInterpretError::LazyStorageError(e) => e.is_out_of_gas(),
        }
    }
}

impl From<OutOfGas> for InterpretError {
    fn from(_: OutOfGas) -> Self {
        InterpretError::OutOfGas
    }
}

impl From<BorrowedUnparseError> for InterpretError {
    fn from(error: BorrowedUnparseError) -> Self {
        match error {
            BorrowedUnparseError::OutOfGas => InterpretError::OutOfGas,
            BorrowedUnparseError::UnsupportedUnparsing => {
                InterpretError::InternalError(InterpretInvariant::UnsupportedUnparsing)
            }
            // The typechecker already rejected such a value; reaching it here
            // is an internal invariant break, not a script error.
            BorrowedUnparseError::UnsatisfiedProperty(prop) => {
                InterpretError::InternalError(
                    InterpretInvariant::UnparsedValueLacksProperty(prop),
                )
            }
        }
    }
}

/// Errors possible when interpreting a full contract script.
#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum ContractInterpretError {
    /// Failed to typecheck the provided input as the type expected by the
    /// script.
    #[error("failed typechecking input: {0}")]
    TcError(#[from] crate::typechecker::TcError),
    /// Failed during the interpretation of the script code.
    #[error("runtime failure while running the script: {0}")]
    InterpretError(InterpretError),
    /// Failed during lazy storage manipulation
    #[error(transparent)]
    LazyStorageError(#[from] LazyStorageError),
}

impl From<InterpretError> for ContractInterpretError {
    fn from(x: InterpretError) -> Self {
        Self::InterpretError(x)
    }
}

impl<'a> ContractScript<'a> {
    /// Interpret a typechecked contract script using the provided parameter and
    /// storage. Parameter and storage are given as `Micheline`, as this
    /// allows ensuring they satisfy the types expected by the script.
    pub fn interpret(
        &self,
        ctx: &mut impl CtxTrait<'a>,
        arena: &'a Arena<Micheline<'a>>,
        parameter: Micheline<'a>,
        entrypoint: &Entrypoint,
        storage_in: &Micheline<'a>,
        // Policy for the *parameter* only: a forged big_map id is acceptable
        // there for an internal call but not for an external/cross-runtime one.
        // The storage is the contract's own committed state, so it is always
        // typechecked with forged ids allowed.
        parameter_allow_forged_lazy_storage_id: AllowForgedLazyStorageId,
    ) -> Result<
        (impl Iterator<Item = OperationInfo<'a>>, RcTypedValue<'a>),
        ContractInterpretError,
    > {
        let wrapped_parameter = self.wrap_parameter(
            arena,
            parameter,
            entrypoint,
            ctx,
            parameter_allow_forged_lazy_storage_id,
        )?;
        // The contract's own committed storage may reference big_maps it owns.
        let storage =
            self.typecheck_storage(ctx, storage_in, AllowForgedLazyStorageId::Yes)?;
        let mut started_with_map_ids = vec![];
        storage.view_big_map_ids(&mut started_with_map_ids);

        let tc_val = TypedValue::new_pair(wrapped_parameter, storage);
        let mut stack = stk![tc_val];
        // The interpreter has already drained the restored caller stack on
        // the error path (see `fn interpret`), and the `FailedWith` payload
        // holds bytes, so the `?` propagation here is safe regardless of how
        // deep the runtime-built values were (L2-1446).
        self.code.interpret(ctx, arena, &mut stack)?;

        use TypedValue as V;

        let mut result = stack
            .pop()
            .ok_or(InterpretError::InternalError(
                InterpretInvariant::EmptyValueStackPop,
            ))?
            .unwrap_or_clone();
        let (operation_list, mut storage) = match &mut result {
            V::Pair(operation_list, storage) => {
                (std::mem::take(operation_list), std::mem::take(storage))
            }
            _ => {
                return Err(InterpretError::InternalError(
                    InterpretInvariant::ExpectedPairResult,
                )
                .into())
            }
        };
        let mut operation_list = operation_list.unwrap_or_clone();
        let lazy_storage = *ctx.lazy_storage();
        // Dump the contract result in two walks that share a single
        // removal decision. A big map can be moved out of the
        // parent storage into an outgoing operation while the returned
        // storage no longer references it: the returned-storage walk
        // would then drop the started id, and the operation walk would
        // fail trying to copy from the just-removed source. We therefore
        // record reachability from the returned storage, run the
        // operation walk (which copies any moved-out big map into the
        // temporary range while the source still exists), and only then
        // remove started ids no longer reachable from the returned
        // storage.
        let mut seen_in_storage = BTreeSet::new();
        // Handle storage big_maps (those big_maps are definitive and will be stored in the durable_storage)
        let (updated_storage, deferred_storage) = dump_big_map_walk_shared(
            lazy_storage,
            &storage,
            false,
            &mut seen_in_storage,
        )?;
        if let Some(updated_storage) = updated_storage {
            storage = updated_storage;
        }
        // Handle big_maps that appears in the operation list, those big_maps are temporary and it depends to
        // the internal operation to determine what to do with it
        let mut seen_in_operations = BTreeSet::new();
        let deferred_operations = dump_big_map_walk(
            lazy_storage,
            &mut operation_list,
            true,
            &mut seen_in_operations,
        )?;
        // Remove started ids no longer owned by the returned storage. Run
        // after the operation walk so a big map moved into an operation
        // has already been copied out of its (about-to-be-removed) source.
        remove_unreferenced_big_maps(
            lazy_storage,
            &started_with_map_ids,
            &seen_in_storage,
        )?;
        // Apply deferred updates only now, after the operation walk copied from
        // the pre-update source, mirroring L1's `op_diffs @ [storage_diff]`
        // (L2-1761).
        apply_deferred_big_map_updates(lazy_storage, deferred_operations)?;
        apply_deferred_big_map_updates(lazy_storage, deferred_storage)?;

        let vec = match &mut operation_list {
            V::List(vec) => std::mem::take(vec),
            _ => {
                return Err(InterpretError::InternalError(
                    InterpretInvariant::ExpectedListOperation,
                )
                .into())
            }
        };

        let mut ops = Vec::with_capacity(vec.len());
        for op in vec {
            let mut op = op.unwrap_or_clone();
            match &mut op {
                V::Operation(op) => ops.push(*std::mem::take(op)),
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::ExpectedOperationElement,
                    )
                    .into())
                }
            }
        }
        Ok((ops.into_iter(), storage))
    }

    /// Wrap the input in the entrypoint with the given name.
    pub fn wrap_parameter(
        &self,
        arena: &'a Arena<Micheline<'a>>,
        parameter: Micheline<'a>,
        entrypoint: &Entrypoint,
        ctx: &mut impl CtxTrait<'a>,
        allow_forged_lazy_storage_id: AllowForgedLazyStorageId,
    ) -> Result<TypedValue<'a>, TcError> {
        let parsed_annotation = FieldAnnotation::from_string(entrypoint.to_string());
        if let Some((annotation_path, annotation_type)) =
            self.annotations.get(&parsed_annotation)
        {
            // Validate child views in a parameter lambda like L1: parse_data
            // elaborates an embedded CREATE_CONTRACT and runs parse_views. The
            // Left/Right-wrapped re-typecheck below stays Disabled (already
            // validated here, so the views are not metered twice).
            typecheck_value_with_views(
                &parameter,
                ctx,
                annotation_type,
                TypecheckViews::Enabled,
                allow_forged_lazy_storage_id,
            )?;
            let mut result = parameter;
            for direction in annotation_path.iter().rev() {
                match direction {
                    Direction::Left => {
                        result = Micheline::prim1(arena, Prim::Left, result, ctx.gas())?;
                    }
                    Direction::Right => {
                        result = Micheline::prim1(arena, Prim::Right, result, ctx.gas())?;
                    }
                }
            }
            Ok(typecheck_value(
                &result,
                ctx,
                &self.parameter,
                allow_forged_lazy_storage_id,
            )?)
        } else {
            Err(TcError::NoSuchEntrypoint(entrypoint.clone()))
        }
    }

    /// Typechecks the given storage value against the expected storage type of the contract.
    ///
    /// # Arguments
    ///
    /// * `ctx` - The context in which the typechecking is performed.
    /// * `storage` - The storage value to be typechecked.
    /// * `allow_forged_lazy_storage_id` - Whether a forged lazy-storage id
    ///   (a bare `big_map` id) is accepted. Use [AllowForgedLazyStorageId::Yes]
    ///   for a contract's own committed storage and [AllowForgedLazyStorageId::No]
    ///   for user-supplied origination storage (mirrors L1's
    ///   `allow_forged_lazy_storage_id_in_storage`).
    ///
    /// # Returns
    ///
    /// Returns a `Result` containing the typechecked `TypedValue` if successful, or a `TcError` if the typechecking fails.
    pub fn typecheck_storage(
        &self,
        ctx: &mut impl TypecheckingCtx<'a>,
        storage: &Micheline<'a>,
        allow_forged_lazy_storage_id: AllowForgedLazyStorageId,
    ) -> Result<TypedValue<'a>, TcError> {
        self.typecheck_storage_with_views(
            ctx,
            storage,
            TypecheckViews::Disabled,
            allow_forged_lazy_storage_id,
        )
    }

    /// [Self::typecheck_storage] threading `typecheck_views`: validates a
    /// CREATE_CONTRACT in a storage-value lambda at origination (`true` only).
    pub fn typecheck_storage_with_views(
        &self,
        ctx: &mut impl TypecheckingCtx<'a>,
        storage: &Micheline<'a>,
        typecheck_views: TypecheckViews,
        allow_forged_lazy_storage_id: AllowForgedLazyStorageId,
    ) -> Result<TypedValue<'a>, TcError> {
        crate::typechecker::typecheck_value_with_views(
            storage,
            ctx,
            &self.storage,
            typecheck_views,
            allow_forged_lazy_storage_id,
        )
    }
}

impl<'a> Instruction<'a> {
    /// Interpret the instruction with the given `Ctx` and input stack. Note the
    /// interpreter assumes the instruction can execute on the provided stack,
    /// otherwise this function will panic.
    ///
    /// # Panics
    ///
    /// When the instruction can't be executed on the provided stack.
    pub fn interpret(
        &self,
        ctx: &mut impl CtxTrait<'a>,
        arena: &'a Arena<Micheline<'a>>,
        stack: &mut IStack<'a>,
    ) -> Result<(), InterpretError> {
        // Unwrap a top-level `Seq` so its body forms the outermost block,
        // matching the recursive `interpret_one(Seq) -> interpret(body)`:
        // both charge exactly one `INTERPRET_RET` (L1 `KNil`). Wrapping the
        // `Seq` in a one-element slice would charge a second `INTERPRET_RET`
        // for the synthetic outer block, over-charging every contract call.
        match self {
            Self::Seq(body) => interpret(body, ctx, arena, stack),
            _ => interpret(std::slice::from_ref(self), ctx, arena, stack),
        }
    }
}

/// Block of instructions the driver walks, always a borrowed slice.
/// `'a` is the arena lifetime; `'b` the lifetime of a single worklist
/// run. Contract code is borrowed from the (arena-lived) AST; a runtime
/// (`EXEC`/`VIEW`) body is borrowed from its `Rc`, kept alive in a side
/// arena (see `body_arena` in [`interpret`]).
type CodeRef<'a, 'b> = &'b [Instruction<'a>];

/// Worklist frame for the iterative interpreter driver. Each variant
/// either kicks the next instruction in a block or finalizes the side
/// effects of a previously opened control flow shape.
enum InterpFrame<'a, 'b> {
    NextInstr {
        block: CodeRef<'a, 'b>,
        idx: usize,
    },
    AfterDip {
        protected: crate::stack::Stack<RcTypedValue<'a>>,
        opt_height: Option<u16>,
    },
    LoopBody {
        body: CodeRef<'a, 'b>,
    },
    LoopLeftBody {
        body: CodeRef<'a, 'b>,
    },
    IterList {
        body: CodeRef<'a, 'b>,
        remaining: michelson_list::IntoIter<'a>,
    },
    IterSet {
        body: CodeRef<'a, 'b>,
        remaining: std::vec::IntoIter<RcTypedValue<'a>>,
    },
    IterMap {
        body: CodeRef<'a, 'b>,
        remaining: std::vec::IntoIter<(RcTypedValue<'a>, RcTypedValue<'a>)>,
    },
    MapListAccum {
        body: CodeRef<'a, 'b>,
        remaining: michelson_list::IntoIter<'a>,
        acc: Vec<RcTypedValue<'a>>,
    },
    MapOptionAfter,
    MapMapAccum {
        body: CodeRef<'a, 'b>,
        remaining: std::vec::IntoIter<(RcTypedValue<'a>, RcTypedValue<'a>)>,
        acc: RedBlackTreeMap<RcTypedValue<'a>, RcTypedValue<'a>>,
        current_key: Option<RcTypedValue<'a>>,
    },
    /// EXEC body just finished on the top sub stack; pop sub stack,
    /// take its single result, push to the new top stack.
    AfterExec,
    AfterView {
        saved_self_address: AddressHash,
        saved_sender: AddressHash,
        saved_amount: i64,
        saved_balance: i64,
    },
}

/// What a per instruction step yields. Non recursive arms produce Done;
/// control flow arms produce Open variants that the driver expands.
/// Nested bodies are [CodeRef] sub-slices of the block being walked;
/// `OpenExec`/`OpenView` carry the runtime body `Rc` itself, which the
/// driver parks in the keep-alive arena (see [`interpret`]).
enum StepResult<'a, 'b> {
    Done,
    OpenBlock(CodeRef<'a, 'b>),
    OpenDip {
        body: CodeRef<'a, 'b>,
        protected: crate::stack::Stack<RcTypedValue<'a>>,
        opt_height: Option<u16>,
    },
    OpenLoop(CodeRef<'a, 'b>),
    OpenLoopLeft(CodeRef<'a, 'b>),
    OpenIterList {
        body: CodeRef<'a, 'b>,
        iter: michelson_list::IntoIter<'a>,
    },
    OpenIterSet {
        body: CodeRef<'a, 'b>,
        iter: std::vec::IntoIter<RcTypedValue<'a>>,
    },
    OpenIterMap {
        body: CodeRef<'a, 'b>,
        iter: std::vec::IntoIter<(RcTypedValue<'a>, RcTypedValue<'a>)>,
    },
    OpenMapList {
        body: CodeRef<'a, 'b>,
        iter: michelson_list::IntoIter<'a>,
    },
    OpenMapOption(CodeRef<'a, 'b>),
    OpenMapMap {
        body: CodeRef<'a, 'b>,
        iter: std::vec::IntoIter<(RcTypedValue<'a>, RcTypedValue<'a>)>,
        first_key: RcTypedValue<'a>,
    },
    /// EXEC: enter a lambda body on a fresh sub stack containing args.
    OpenExec {
        code: Rc<[Instruction<'a>]>,
        initial: IStack<'a>,
    },
    /// View: enter a typechecked view body on a fresh sub stack plus the
    /// view context to install (the driver restores the saved one on exit).
    OpenView {
        code: Rc<[Instruction<'a>]>,
        initial: IStack<'a>,
        new_self_address: AddressHash,
        new_sender: AddressHash,
        new_amount: i64,
        new_balance: i64,
    },
}

/// Iterative driver: walks every nested block from one explicit worklist
/// and a stack of active IStacks instead of recursing through
/// `interpret_one`. Each call uses the caller's stack as the bottom of
/// the stack of stacks (moved in via `mem::take`, restored on exit).
fn interpret<'a, 'b>(
    ast: &'b [Instruction<'a>],
    ctx: &mut impl CtxTrait<'a>,
    arena: &'a Arena<Micheline<'a>>,
    stack: &mut IStack<'a>,
) -> Result<(), InterpretError> {
    // Keep-alive storage for runtime (`EXEC`/`VIEW`) lambda bodies: holding
    // each body `Rc` for the whole run lets the driver borrow every nested
    // sub-block as a plain sub-slice. Deep-cloning sub-blocks instead
    // recursed through `Instruction`'s derived `Clone` — overflowing the
    // kernel stack on a deeply nested body — and was O(D^2) work for O(D)
    // gas (L2-1790). Bodies are retained until end of run, bounded by the
    // per-frame gas charge; the final drop of a deep body goes through the
    // iterative `Instruction::drop`. Declared before `frames` so it
    // outlives their borrows.
    let body_arena: Arena<Rc<[Instruction<'a>]>> = Arena::new();
    let initial = std::mem::take(stack);
    let mut stacks: Vec<IStack<'a>> = vec![initial];
    let mut frames = vec![InterpFrame::NextInstr { block: ast, idx: 0 }];

    let outcome = run_interp_driver(ctx, arena, &body_arena, &mut stacks, &mut frames);

    // On error the driver `?`-returned before any pending `AfterView`
    // frame could restore the saved view context. The recursive
    // interpreter restored the context unconditionally before
    // propagating a view-body error, so mirror that here. See
    // `restore_pending_view_context`.
    if outcome.is_err() {
        restore_pending_view_context(ctx, &frames);
        // A pending control-flow frame may itself hold a deep runtime-built
        // value (a `DIP`-protected comb, or the not-yet-consumed elements /
        // accumulator of an `ITER`/`MAP` over a deep collection). Drain those
        // before `frames` is dropped, for the same reason the sub-stacks below
        // are drained. On success `frames` is empty, so this never runs.
        drain_value_frames(frames);
    }

    // Restore the caller's stack from the bottom of the stack of stacks, and
    // drain any EXEC/View sub-stacks left above it on the error path before
    // they are dropped. `pop()` would hand the caller an inner sub-stack, so
    // take the bottom (the caller's own) explicitly. A leftover sub-stack may
    // hold a deep runtime-built value (e.g. a LOOP-built PAIR comb); draining
    // it iteratively keeps the recursive `RcTypedValue` destructor from
    // overflowing the kernel's ~1 MiB Rust stack (L2-1446). On success there is
    // exactly one entry, so the drain loop is a no-op.
    let mut stacks = stacks.into_iter();
    let mut bottom = stacks.next().ok_or(InterpretError::InternalError(
        InterpretInvariant::UnreachableState,
    ))?;
    for mut sub in stacks {
        drain_value_stack(&mut sub);
    }
    // On the error-unwind path the caller's restored stack may still carry a
    // deep value pushed before the error (e.g. `PUSH int 0 ; LOOP { PAIR } ;
    // DUP ; FAILWITH` — DUP leaves a deep comb on the stack, FAILWITH pops
    // the other copy). Drain in place here so every caller of
    // `Instruction::interpret` / `fn interpret` (including the EVM gateway's
    // per-instruction view loop in `tezosx-tezos-runtime/src/view.rs`) is
    // protected without needing per-call-site boilerplate, AND the stack
    // shape the caller observes (length and atomic values) is preserved —
    // only the deep composite spine inside any leftover value is severed.
    if outcome.is_err() {
        drain_value_stack_in_place(&mut bottom);
    }
    *stack = bottom;
    outcome
}

/// Reinstall the view context saved by the outermost pending `AfterView`
/// frame, used on the error-unwind path. Frames are pushed innermost-last,
/// so the *first* `AfterView` in `frames` carries the context that was
/// live before any view was entered — restoring it returns the context to
/// its pre-view state, matching the recursive interpreter which restored
/// each level as it unwound. A no-op when no view is pending.
fn restore_pending_view_context<'a>(
    ctx: &mut impl CtxTrait<'a>,
    frames: &[InterpFrame<'a, '_>],
) {
    if let Some(InterpFrame::AfterView {
        saved_self_address,
        saved_sender,
        saved_amount,
        saved_balance,
    }) = frames
        .iter()
        .find(|f| matches!(f, InterpFrame::AfterView { .. }))
    {
        ctx.set_view_context(
            saved_self_address.clone(),
            saved_sender.clone(),
            *saved_amount,
            *saved_balance,
        );
    }
}

/// Drain every value left on a value stack iteratively before it is dropped,
/// so a deep runtime-built value (e.g. a `LOOP`-built `PAIR` comb) does not
/// overflow the kernel's ~1 MiB Rust stack via the recursive `RcTypedValue`
/// destructor. Uniquely-owned values are flattened with
/// [`crate::ast::drain_deep_typed_value`]; shared values are left to their
/// other owners -- only their `Rc` refcount is decremented, which does not
/// recurse. L2-1446.
fn drain_value_stack(stack: &mut IStack<'_>) {
    while let Some(mut rc) = stack.pop() {
        rc.drain_if_unique();
    }
}

/// In-place sibling of [`drain_value_stack`] for value stacks that the
/// caller still observes after the drain runs. Walks the stack twice:
///
/// 1. First pass: every `RcTypedValue` that is *aliased* on the same
///    stack (e.g. via `DUP` on a runtime-built deep value, leaving two
///    `Rc::clone` siblings of the same inner tree at refcount ≥ 2) is
///    replaced in place by a shallow `Unit` sentinel.
///    Each replacement decrements the original `Rc`'s strong count; once
///    only one alias remains on the stack the surviving slot becomes
///    uniquely-owned.
/// 2. Second pass: every now-uniquely-owned `RcTypedValue` is drained
///    in place via [`crate::ast::drain_deep_typed_value`], flattening the
///    deep composite spine while preserving the variant tag.
///
/// Atomic variants (`Int`, `Nat`, `Unit`, …) survive both passes
/// untouched — `drain_deep_typed_value` is a no-op on them, and they are
/// never aliased deeply enough to trigger the sentinel replacement (the
/// recursive `RcTypedValue` destructor only overflows on deep
/// composites). The first-pass sentinel replacement loses the original
/// value at *aliased* slots; this is the documented in-place-drain
/// contract for error-path teardown: callers on the Err path must not
/// rely on aliased slots preserving their original deep content. The
/// existing `error_inside_exec_preserves_caller_stack` test (which uses
/// distinct atomic markers, never aliased deep values) is unaffected.
fn drain_value_stack_in_place(stack: &mut IStack<'_>) {
    // Pass 1: sentinel-replace every aliased Rc so the survivor becomes
    // unique. Atomic values are sometimes aliased too (e.g. a constant
    // pushed via `DUP`), but their shared destructor is shallow — the
    // replacement is harmless on them and necessary on the deep case
    // because we cannot distinguish "shared atom" from "shared deep" at
    // this layer without a recursive walk.
    for i in 0..stack.len() {
        if let Ok(rc) = stack.get_mut(i) {
            if rc.strong_count() > 1 {
                *rc = RcTypedValue::default();
            }
        }
    }
    // Pass 2: every Rc is now uniquely-owned on this stack (modulo
    // external aliases the kernel cannot enumerate, which the caller's
    // own Drop will handle). Drain the composite spine.
    for i in 0..stack.len() {
        if let Ok(rc) = stack.get_mut(i) {
            rc.drain_if_unique();
        }
    }
}

/// Drain every `RcTypedValue` still held by the control-flow worklist before
/// the frames are dropped, mirroring [`drain_value_stack`]. On the error-unwind
/// path a frame may carry a deep runtime-built value -- a `DIP`-protected comb,
/// or the not-yet-consumed elements / accumulator of an `ITER`/`MAP` over a
/// deep collection -- whose recursive `RcTypedValue` destructor would
/// overflow the kernel's ~1 MiB Rust stack. Control-only frames (`NextInstr`,
/// `LoopBody`, `AfterExec`, `AfterView`, ...) hold no values and are skipped.
/// L2-1446.
fn drain_value_frames(frames: Vec<InterpFrame<'_, '_>>) {
    let mut pending: Vec<RcTypedValue<'_>> = Vec::new();
    for frame in frames {
        match frame {
            InterpFrame::AfterDip { protected, .. } => pending.extend(protected),
            InterpFrame::IterList { remaining, .. } => pending.extend(remaining),
            InterpFrame::IterSet { remaining, .. } => pending.extend(remaining),
            InterpFrame::IterMap { remaining, .. } => {
                for (k, v) in remaining {
                    pending.push(k);
                    pending.push(v);
                }
            }
            InterpFrame::MapListAccum { remaining, acc, .. } => {
                pending.extend(remaining);
                pending.extend(acc);
            }
            InterpFrame::MapMapAccum {
                remaining,
                acc,
                current_key,
                ..
            } => {
                for (k, v) in remaining {
                    pending.push(k);
                    pending.push(v);
                }
                for (k, v) in crate::ast::rb_map_into_vec(acc) {
                    pending.push(k);
                    pending.push(v);
                }
                pending.extend(current_key);
            }
            InterpFrame::NextInstr { .. }
            | InterpFrame::LoopBody { .. }
            | InterpFrame::LoopLeftBody { .. }
            | InterpFrame::MapOptionAfter
            | InterpFrame::AfterExec
            | InterpFrame::AfterView { .. } => {}
        }
    }
    for mut rc in pending {
        rc.drain_if_unique();
    }
}

/// Borrow the active (top) sub stack. The stack of stacks always has at
/// least the caller stack at the bottom, so an empty stack of stacks is a
/// driver invariant violation rather than a Michelson-level error.
fn active_stack_mut<'a, 'c>(
    stacks: &'c mut [IStack<'a>],
) -> Result<&'c mut IStack<'a>, InterpretError> {
    stacks.last_mut().ok_or(InterpretError::InternalError(
        InterpretInvariant::UnreachableState,
    ))
}

/// Pop a value off a sub stack, turning an empty stack into the structured
/// `EmptyValueStackPop` invariant (the recursive interpreter relied on
/// typechecking having ensured the value was present).
fn pop_value<'a>(stk: &mut IStack<'a>) -> Result<RcTypedValue<'a>, InterpretError> {
    stk.pop().ok_or(InterpretError::InternalError(
        InterpretInvariant::EmptyValueStackPop,
    ))
}

/// Gas-charging wrapper for [`Vec::push`] on the interpreter's frame
/// worklist. Replaces every `frames.push(...)` site in the iterative
/// driver so each pending control-flow frame is paid for in Michelson
/// gas. MIR holds the worklist on the heap; L1's OCaml interpreter holds
/// the equivalent on the runtime stack and benefits from automatic
/// tail-call elimination — for L1 the per-frame cost is ≈ 0, for MIR it
/// is `O(InterpFrame size)`. Charging here converts that latent host-
/// memory consumption into a gas-priced resource so a divergent
/// `LAMBDA_REC int int { EXEC }` (or any other unbounded recursion
/// through `IF`/`LOOP`/`ITER`/`MAP`/`VIEW`/`DIP`) hits a clean
/// `OutOfGas` instead of allocating gigabytes and aborting the WASM
/// module with `unreachable`.
fn push_frame<'a, 'b>(
    frames: &mut Vec<InterpFrame<'a, 'b>>,
    ctx: &mut impl CtxTrait<'a>,
    frame: InterpFrame<'a, 'b>,
) -> Result<(), OutOfGas> {
    ctx.gas().consume(interpret_cost::FRAME_PUSH)?;
    frames.push(frame);
    Ok(())
}

/// Gas-charging wrapper for [`Vec::push`] on the per-EXEC/per-VIEW
/// substack worklist. Each push materializes a fresh `IStack`
/// (`Vec<TypedValue>` with its initial entries — lambda+arg for
/// `EXEC`, view-arg for `VIEW`), so the per-push memory footprint is
/// larger than a single [`InterpFrame`]; the gas charge is sized
/// accordingly via [`interpret_cost::STACK_PUSH`]. Together with
/// [`push_frame`] this bounds the iterative driver's heap by the
/// caller's Michelson gas budget.
fn push_stack<'a>(
    stacks: &mut Vec<IStack<'a>>,
    ctx: &mut impl CtxTrait<'a>,
    stack: IStack<'a>,
) -> Result<(), OutOfGas> {
    ctx.gas().consume(interpret_cost::STACK_PUSH)?;
    stacks.push(stack);
    Ok(())
}

/// Run consecutive `StepResult::Done` instructions of `instrs` in place,
/// advancing `*idx` until either the block is exhausted (charging
/// `INTERPRET_RET`) or a non-`Done` step breaks the run.
///
/// Returns `Some(step)` for the breaking step — the caller re-pushes the
/// parent `NextInstr` at the advanced `idx` and dispatches `step` through
/// `handle_step` — or `None` when the block ran out.
fn run_done_until<'a, 'b>(
    instrs: &'b [Instruction<'a>],
    idx: &mut usize,
    stack: &mut IStack<'a>,
    ctx: &mut impl CtxTrait<'a>,
    arena: &'a Arena<Micheline<'a>>,
) -> Result<Option<StepResult<'a, 'b>>, InterpretError> {
    loop {
        if *idx >= instrs.len() {
            ctx.gas().consume(interpret_cost::INTERPRET_RET)?;
            return Ok(None);
        }
        let step = interpret_step(&instrs[*idx], ctx, arena, stack)?;
        *idx += 1;
        match step {
            StepResult::Done => continue,
            other => return Ok(Some(other)),
        }
    }
}

fn run_interp_driver<'a, 'b>(
    ctx: &mut impl CtxTrait<'a>,
    arena: &'a Arena<Micheline<'a>>,
    body_arena: &'b Arena<Rc<[Instruction<'a>]>>,
    stacks: &mut Vec<IStack<'a>>,
    frames: &mut Vec<InterpFrame<'a, 'b>>,
) -> Result<(), InterpretError> {
    while let Some(frame) = frames.pop() {
        match frame {
            InterpFrame::NextInstr { block, mut idx } => {
                // Fast path: stay in this frame while consecutive
                // instructions return `StepResult::Done` (the common
                // case — `PUSH`, `DROP`, `DUP`, `INT`, `NAT`, `ADD`,
                // arithmetic, comparisons, etc.). Only push/pop a new
                // worklist frame when control flow actually opens a
                // sub-block (`Open*` arms). The active sub-stack is
                // hoisted once per block — it only changes when
                // `OpenExec` / `OpenView` runs, and those `break` out
                // of the inner loop before `handle_step` mutates
                // `stacks`.
                //
                // L2-1579: pre-fix, the driver popped + re-pushed the
                // parent `NextInstr` every instruction and called
                // `handle_step` to dispatch `StepResult::Done` into a
                // no-op match arm. For arithmetic-heavy blocks (the
                // int/nat benchmark profile) the per-instruction
                // worklist + sub-stack lookup + `StepResult` round
                // trip dominated the actual instruction work, which
                // is what !21984 regressed. The inner-loop form
                // (`run_done_until`) pays worklist + `handle_step`
                // cost only once per control-flow event.
                let stack = active_stack_mut(stacks)?;
                let pending = run_done_until(block, &mut idx, stack, ctx, arena)?;
                if let Some(step) = pending {
                    frames.push(InterpFrame::NextInstr { block, idx });
                    handle_step(step, ctx, stacks, frames, body_arena)?;
                }
            }
            InterpFrame::AfterDip {
                protected,
                opt_height,
            } => {
                let stk = active_stack_mut(stacks)?;
                ctx.gas()
                    .consume(interpret_cost::undip(opt_height.unwrap_or(1))?)?;
                let mut protected = protected;
                stk.append(&mut protected);
            }
            InterpFrame::LoopBody { body } => {
                let stk = active_stack_mut(stacks)?;
                ctx.gas().consume(interpret_cost::LOOP)?;
                let cond = match pop_value(stk)?.unwrap_or_clone() {
                    TypedValue::Bool(b) => b,
                    _ => {
                        return Err(InterpretError::InternalError(
                            InterpretInvariant::TypeMismatchOnPop {
                                expected: "TypedValue::Bool",
                            },
                        ))
                    }
                };
                if cond {
                    frames.push(InterpFrame::LoopBody { body });
                    frames.push(InterpFrame::NextInstr {
                        block: body,
                        idx: 0,
                    });
                } else {
                    ctx.gas().consume(interpret_cost::LOOP_EXIT)?;
                }
            }
            InterpFrame::LoopLeftBody { body } => {
                let stk = active_stack_mut(stacks)?;
                ctx.gas().consume(interpret_cost::LOOP)?;
                let mut or_v = pop_value(stk)?.unwrap_or_clone();
                let or = match &mut or_v {
                    TypedValue::Or(or) => std::mem::take(or),
                    _ => {
                        return Err(InterpretError::InternalError(
                            InterpretInvariant::TypeMismatchOnPop {
                                expected: "TypedValue::Or",
                            },
                        ))
                    }
                };
                match or {
                    Or::Left(x) => {
                        stk.push(x);
                        frames.push(InterpFrame::LoopLeftBody { body });
                        frames.push(InterpFrame::NextInstr {
                            block: body,
                            idx: 0,
                        });
                    }
                    Or::Right(x) => {
                        stk.push(x);
                        ctx.gas().consume(interpret_cost::LOOP_EXIT)?;
                    }
                }
            }
            InterpFrame::IterList {
                body,
                mut remaining,
            } => {
                if let Some(elem) = remaining.next() {
                    ctx.gas().consume(interpret_cost::PUSH)?;
                    active_stack_mut(stacks)?.push(elem);
                    frames.push(InterpFrame::IterList { body, remaining });
                    frames.push(InterpFrame::NextInstr {
                        block: body,
                        idx: 0,
                    });
                }
            }
            InterpFrame::IterSet {
                body,
                mut remaining,
            } => {
                if let Some(elem) = remaining.next() {
                    ctx.gas().consume(interpret_cost::PUSH)?;
                    active_stack_mut(stacks)?.push(elem);
                    frames.push(InterpFrame::IterSet { body, remaining });
                    frames.push(InterpFrame::NextInstr {
                        block: body,
                        idx: 0,
                    });
                }
            }
            InterpFrame::IterMap {
                body,
                mut remaining,
            } => {
                if let Some((k, v)) = remaining.next() {
                    ctx.gas().consume(interpret_cost::PUSH)?;
                    active_stack_mut(stacks)?.push(TypedValue::Pair(k, v));
                    frames.push(InterpFrame::IterMap { body, remaining });
                    frames.push(InterpFrame::NextInstr {
                        block: body,
                        idx: 0,
                    });
                }
            }
            InterpFrame::MapListAccum {
                body,
                mut remaining,
                mut acc,
            } => {
                // The body just finished; its result is on top of the stack.
                let stk = active_stack_mut(stacks)?;
                let result = pop_value(stk)?;
                acc.push(result);
                if let Some(elem) = remaining.next() {
                    ctx.gas().consume(interpret_cost::PUSH)?;
                    stk.push(elem);
                    frames.push(InterpFrame::MapListAccum {
                        body,
                        remaining,
                        acc,
                    });
                    frames.push(InterpFrame::NextInstr {
                        block: body,
                        idx: 0,
                    });
                } else {
                    stk.push(TypedValue::List(crate::ast::MichelsonList::from(acc)));
                }
            }
            InterpFrame::MapOptionAfter => {
                let stk = active_stack_mut(stacks)?;
                let result = pop_value(stk)?;
                stk.push(TypedValue::new_option_rc(Some(result)));
            }
            InterpFrame::MapMapAccum {
                body,
                mut remaining,
                mut acc,
                current_key,
            } => {
                // Body just finished; pop the resulting value and pair it
                // with the key we pushed.
                let stk = active_stack_mut(stacks)?;
                let new_val = pop_value(stk)?;
                let prev_key = current_key.ok_or(InterpretError::InternalError(
                    InterpretInvariant::UnreachableState,
                ))?;
                ctx.gas()
                    .consume(interpret_cost::map_update(&prev_key, acc.size())?)?;
                acc.insert_mut(prev_key, new_val);
                if let Some((k, v)) = remaining.next() {
                    ctx.gas().consume(interpret_cost::PUSH)?;
                    stk.push(TypedValue::Pair(k.clone(), v));
                    frames.push(InterpFrame::MapMapAccum {
                        body,
                        remaining,
                        acc,
                        current_key: Some(k),
                    });
                    frames.push(InterpFrame::NextInstr {
                        block: body,
                        idx: 0,
                    });
                } else {
                    stk.push(TypedValue::Map(acc));
                }
            }
            InterpFrame::AfterExec => {
                let mut sub = stacks.pop().ok_or(InterpretError::InternalError(
                    InterpretInvariant::UnreachableState,
                ))?;
                let result = pop_value(&mut sub)?;
                active_stack_mut(stacks)?.push(result);
            }
            InterpFrame::AfterView {
                saved_self_address,
                saved_sender,
                saved_amount,
                saved_balance,
            } => {
                let mut sub = stacks.pop().ok_or(InterpretError::InternalError(
                    InterpretInvariant::UnreachableState,
                ))?;
                ctx.set_view_context(
                    saved_self_address,
                    saved_sender,
                    saved_amount,
                    saved_balance,
                );
                let result = pop_value(&mut sub)?;
                active_stack_mut(stacks)?.push(TypedValue::new_option_rc(Some(result)));
            }
        }
    }
    Ok(())
}

fn handle_step<'a, 'b>(
    step: StepResult<'a, 'b>,
    ctx: &mut impl CtxTrait<'a>,
    stacks: &mut Vec<IStack<'a>>,
    frames: &mut Vec<InterpFrame<'a, 'b>>,
    body_arena: &'b Arena<Rc<[Instruction<'a>]>>,
) -> Result<(), InterpretError> {
    match step {
        StepResult::Done => {}
        StepResult::OpenBlock(body) => {
            push_frame(
                frames,
                ctx,
                InterpFrame::NextInstr {
                    block: body,
                    idx: 0,
                },
            )?;
        }
        StepResult::OpenDip {
            body,
            protected,
            opt_height,
        } => {
            push_frame(
                frames,
                ctx,
                InterpFrame::AfterDip {
                    protected,
                    opt_height,
                },
            )?;
            push_frame(
                frames,
                ctx,
                InterpFrame::NextInstr {
                    block: body,
                    idx: 0,
                },
            )?;
        }
        StepResult::OpenLoop(body) => {
            push_frame(frames, ctx, InterpFrame::LoopBody { body })?;
        }
        StepResult::OpenLoopLeft(body) => {
            push_frame(frames, ctx, InterpFrame::LoopLeftBody { body })?;
        }
        StepResult::OpenIterList { body, iter } => {
            push_frame(
                frames,
                ctx,
                InterpFrame::IterList {
                    body,
                    remaining: iter,
                },
            )?;
        }
        StepResult::OpenIterSet { body, iter } => {
            push_frame(
                frames,
                ctx,
                InterpFrame::IterSet {
                    body,
                    remaining: iter,
                },
            )?;
        }
        StepResult::OpenIterMap { body, iter } => {
            push_frame(
                frames,
                ctx,
                InterpFrame::IterMap {
                    body,
                    remaining: iter,
                },
            )?;
        }
        StepResult::OpenMapList { body, iter } => {
            // First element was already pushed by interpret_step; run the
            // body and then collect from MapListAccum.
            push_frame(
                frames,
                ctx,
                InterpFrame::MapListAccum {
                    body,
                    remaining: iter,
                    acc: Vec::new(),
                },
            )?;
            push_frame(
                frames,
                ctx,
                InterpFrame::NextInstr {
                    block: body,
                    idx: 0,
                },
            )?;
        }
        StepResult::OpenMapOption(body) => {
            push_frame(frames, ctx, InterpFrame::MapOptionAfter)?;
            push_frame(
                frames,
                ctx,
                InterpFrame::NextInstr {
                    block: body,
                    idx: 0,
                },
            )?;
        }
        StepResult::OpenMapMap {
            body,
            iter,
            first_key,
        } => {
            push_frame(
                frames,
                ctx,
                InterpFrame::MapMapAccum {
                    body,
                    remaining: iter,
                    acc: RedBlackTreeMap::new(),
                    current_key: Some(first_key),
                },
            )?;
            push_frame(
                frames,
                ctx,
                InterpFrame::NextInstr {
                    block: body,
                    idx: 0,
                },
            )?;
        }
        StepResult::OpenExec { code, initial } => {
            push_stack(stacks, ctx, initial)?;
            push_frame(frames, ctx, InterpFrame::AfterExec)?;
            // Park the body `Rc` in the keep-alive arena and walk it
            // borrowed; see `body_arena` in [`interpret`].
            let block: &[Instruction<'a>] = body_arena.alloc(code);
            push_frame(frames, ctx, InterpFrame::NextInstr { block, idx: 0 })?;
        }
        StepResult::OpenView {
            code,
            initial,
            new_self_address,
            new_sender,
            new_amount,
            new_balance,
        } => {
            let saved_self_address = ctx.self_address();
            let saved_sender = ctx.sender();
            let saved_amount = ctx.amount();
            let saved_balance = ctx.balance();
            // Queue the `AfterView` restore frame first so that, if any
            // subsequent `push_*` returns `OutOfGas`, the unwind path's
            // `restore_pending_view_context` (which scans `frames` for the
            // first `AfterView`) sees the pre-VIEW save and rolls `ctx`
            // back to it. Mutating `ctx` first and then pushing would
            // leave a window where `ctx` is in the inner-view state
            // without any restore frame on the worklist.
            push_frame(
                frames,
                ctx,
                InterpFrame::AfterView {
                    saved_self_address,
                    saved_sender,
                    saved_amount,
                    saved_balance,
                },
            )?;
            ctx.set_view_context(new_self_address, new_sender, new_amount, new_balance);
            push_stack(stacks, ctx, initial)?;
            // Borrow the view body from the keep-alive arena; see `OpenExec`.
            let block: &[Instruction<'a>] = body_arena.alloc(code);
            push_frame(frames, ctx, InterpFrame::NextInstr { block, idx: 0 })?;
        }
    }
    Ok(())
}

/// Replays an L1 VIEW-callsite `ty_eq` (script_interpreter.ml `iview`):
/// charges gas and compares two types. Returns `Ok(true)` on equality,
/// `Ok(false)` on a genuine type mismatch (the caller pushes `None`, like
/// L1's `return_none`), and `Err` for gas exhaustion / cost overflow, which
/// abort the operation like L1 rather than collapsing into a `None` push.
pub fn view_ty_eq(
    gas: &mut crate::gas::Gas,
    ty1: &Type,
    ty2: &Type,
) -> Result<bool, InterpretError> {
    use crate::typechecker::TcError;
    match crate::typechecker::ensure_ty_eq(gas, ty1, ty2) {
        Ok(()) => Ok(true),
        Err(TcError::TypesNotEqual(..)) => Ok(false),
        Err(TcError::OutOfGas(e)) => Err(e.into()),
        Err(TcError::CostOverflow(e)) => Err(e.into()),
        Err(e) => Err(e.into()),
    }
}

/// Per instruction dispatcher used by the iterative driver. Recursive
/// instructions return an `Open` variant carrying the body and any state
/// the driver needs; everything else delegates to `interpret_one` for
/// the side effects on the active stack.
fn interpret_step<'a, 'b>(
    i: &'b Instruction<'a>,
    ctx: &mut impl CtxTrait<'a>,
    arena: &'a Arena<Micheline<'a>>,
    stack: &mut IStack<'a>,
) -> Result<StepResult<'a, 'b>, InterpretError> {
    use Instruction as I;
    use TypedValue as V;

    // Panic-free counterparts of the `pop!`/`top_mut!` macros used in
    // `interpret_one`: invariant violations (typechecking should have
    // ruled them out) surface as `InterpretError::InternalError` rather
    // than panicking.
    macro_rules! pop_v {
        ($p:path) => {{
            // `TypedValue`'s iterative `Drop` forbids moving a payload out by
            // pattern match (E0509); borrow the field and `take_out` it,
            // leaving the drained value to drop trivially at end of block.
            let mut v = pop_value(stack)?.unwrap_or_clone();
            match &mut v {
                #[allow(unused_parens)]
                $p(i) => $crate::ast::TakeOut::take_out(i),
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatchOnPop {
                            expected: stringify!($p),
                        },
                    ))
                }
            }
        }};
    }

    match i {
        I::Seq(body) => Ok(StepResult::OpenBlock(body)),
        I::Dip(opt_height, body) => {
            ctx.gas().consume(interpret_cost::dip(*opt_height)?)?;
            let protected_height: u16 = opt_height.unwrap_or(1);
            // Cannot fail on a well-typed script (the typechecker's `DIP` case
            // calls `ensure_stack_len`), but the interpreter does not re-check
            // it and a panic here would trap the kernel.
            let protected = stack.split_off_checked(protected_height as usize)?;
            Ok(StepResult::OpenDip {
                body,
                protected,
                opt_height: *opt_height,
            })
        }
        I::If(t, f) => {
            ctx.gas().consume(interpret_cost::IF)?;
            let body = if pop_v!(V::Bool) { t } else { f };
            Ok(StepResult::OpenBlock(body))
        }
        I::IfNone(when_none, when_some) => {
            ctx.gas().consume(interpret_cost::IF_NONE)?;
            let body = match pop_v!(V::Option) {
                Some(x) => {
                    stack.push(x);
                    when_some
                }
                None => when_none,
            };
            Ok(StepResult::OpenBlock(body))
        }
        I::IfCons(when_cons, when_nil) => {
            // Flat cost, mirror of the argument at `I::Cons` below: `uncons`
            // is O(log32 n) on the backing `rpds::Vector`, copying at most one
            // trie node per level when the list is shared and mutating in
            // place when it is not.
            ctx.gas().consume(interpret_cost::IF_CONS)?;
            let lst = match stack.get_mut(0)?.make_mut() {
                V::List(lst) => lst,
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatchOnTop {
                            expected: "V::List",
                        },
                    ))
                }
            };
            let body = match lst.uncons() {
                Some(x) => {
                    stack.push(x);
                    when_cons
                }
                None => {
                    let _ = pop_value(stack)?;
                    when_nil
                }
            };
            Ok(StepResult::OpenBlock(body))
        }
        I::IfLeft(when_left, when_right) => {
            ctx.gas().consume(interpret_cost::IF_LEFT)?;
            let or = pop_v!(V::Or);
            let body = match or {
                Or::Left(x) => {
                    stack.push(x);
                    when_left
                }
                Or::Right(x) => {
                    stack.push(x);
                    when_right
                }
            };
            Ok(StepResult::OpenBlock(body))
        }
        I::Loop(body) => {
            ctx.gas().consume(interpret_cost::LOOP_ENTER)?;
            Ok(StepResult::OpenLoop(body))
        }
        I::LoopLeft(body) => {
            ctx.gas().consume(interpret_cost::LOOP_LEFT_ENTER)?;
            Ok(StepResult::OpenLoopLeft(body))
        }
        I::Iter(overload, body) => {
            ctx.gas().consume(interpret_cost::ITER)?;
            match overload {
                overloads::Iter::List => {
                    let lst = pop_v!(V::List);
                    Ok(StepResult::OpenIterList {
                        body,
                        iter: lst.into_iter(),
                    })
                }
                overloads::Iter::Set => {
                    let set = pop_v!(V::Set);
                    Ok(StepResult::OpenIterSet {
                        body,
                        iter: crate::ast::rb_set_into_vec(set).into_iter(),
                    })
                }
                overloads::Iter::Map => {
                    let map = pop_v!(V::Map);
                    Ok(StepResult::OpenIterMap {
                        body,
                        iter: crate::ast::rb_map_into_vec(map).into_iter(),
                    })
                }
            }
        }
        I::Map(overload, body) => match overload {
            overloads::Map::List => {
                ctx.gas().consume(interpret_cost::MAP_LIST)?;
                let list = pop_v!(V::List);
                let mut iter = list.into_iter();
                if let Some(first) = iter.next() {
                    ctx.gas().consume(interpret_cost::PUSH)?;
                    stack.push(first);
                    Ok(StepResult::OpenMapList { body, iter })
                } else {
                    stack.push(V::List(crate::ast::MichelsonList::default()));
                    Ok(StepResult::Done)
                }
            }
            overloads::Map::Option => {
                let option = pop_v!(V::Option);
                match option {
                    Some(elem) => {
                        ctx.gas().consume(interpret_cost::MAP_OPTION_SOME)?;
                        ctx.gas().consume(interpret_cost::PUSH)?;
                        stack.push(elem);
                        Ok(StepResult::OpenMapOption(body))
                    }
                    None => {
                        ctx.gas().consume(interpret_cost::MAP_OPTION_NONE)?;
                        stack.push(V::new_option(None));
                        Ok(StepResult::Done)
                    }
                }
            }
            overloads::Map::Map => {
                ctx.gas().consume(interpret_cost::MAP_MAP)?;
                let map = pop_v!(V::Map);
                // Iterate the map's entries by materialising them first: rpds
                // exposes no owning iterator, so [crate::ast::rb_map_into_vec]
                // collects the (cheap) entry handles up front.
                let mut iter = crate::ast::rb_map_into_vec(map).into_iter();
                if let Some((k, v)) = iter.next() {
                    ctx.gas().consume(interpret_cost::PUSH)?;
                    stack.push(TypedValue::Pair(k.clone(), v));
                    Ok(StepResult::OpenMapMap {
                        body,
                        iter,
                        first_key: k,
                    })
                } else {
                    stack.push(V::Map(RedBlackTreeMap::new()));
                    Ok(StepResult::Done)
                }
            }
        },
        I::Exec => {
            ctx.gas().consume(interpret_cost::EXEC)?;
            let mut arg = pop_value(stack)?;
            let mut closure = pop_v!(V::Lambda);
            // Inline APPLY unwrapping (constant work, not stack recursive).
            loop {
                match closure {
                    Closure::Lambda(lam) => match lam {
                        Lambda::LambdaRec {
                            in_ty,
                            out_ty,
                            micheline_code,
                            code,
                        } => {
                            let code_clone = Rc::clone(&code);
                            // Recursive lambdas put themselves on top of
                            // the body's stack so the body can EXEC again.
                            let mut initial = IStack::new();
                            initial.push(V::Lambda(Closure::Lambda(Lambda::LambdaRec {
                                in_ty,
                                out_ty,
                                micheline_code,
                                code,
                            })));
                            initial.push(arg);
                            return Ok(StepResult::OpenExec {
                                code: code_clone,
                                initial,
                            });
                        }
                        Lambda::Lambda { code, .. } => {
                            let mut initial = IStack::new();
                            initial.push(arg);
                            return Ok(StepResult::OpenExec { code, initial });
                        }
                    },
                    Closure::Apply {
                        capture,
                        closure: inner,
                    } => {
                        // L1 materializes each applied capture as the code
                        // `PUSH ty val ; PAIR`, so its EXEC pays `IPush +
                        // ICons_pair` per captured level. Mirror that here: the
                        // closure's typed `arg_val` is reused directly (no
                        // re-push), only the gas is brought in line.
                        ctx.gas().consume(interpret_cost::PUSH)?;
                        ctx.gas().consume(interpret_cost::PAIR)?;
                        arg = RcTypedValue::new(V::new_pair_rc(
                            capture.arg_val().clone(),
                            arg,
                        ));
                        closure = Closure::unwrap_rc(inner);
                    }
                }
            }
        }
        I::IView {
            name,
            arg_type,
            return_type,
        } => {
            let input = pop_value(stack)?;
            let Address {
                hash,
                entrypoint: _,
            } = pop_v!(V::Address);

            ctx.gas().consume(interpret_cost::VIEW)?;

            let kt1 = match hash {
                AddressHash::Kt1(kt1) => kt1,
                AddressHash::Implicit(account) => {
                    let result = ctx.run_implicit_view(
                        &account,
                        name,
                        &input,
                        arg_type,
                        return_type,
                    )?;
                    stack.push(V::new_option(result));
                    return Ok(StepResult::Done);
                }
                _ => {
                    stack.push(V::Option(None));
                    return Ok(StepResult::Done);
                }
            };

            if let Some(result) =
                ctx.try_dispatch_enshrined_view(&kt1, name, &input, return_type, arena)
            {
                stack.push(V::new_option(result?));
                return Ok(StepResult::Done);
            }

            let Some((view, view_storage_ty, view_storage, view_balance)) =
                ctx.lookup_view_storage_balance(&kt1, name, arena)?
            else {
                stack.push(V::Option(None));
                return Ok(StepResult::Done);
            };

            let storage_ty = view_storage_ty.parse_ty(ctx.gas())?;
            let storage_value = Micheline::decode_raw(arena, &view_storage, ctx.gas())??;
            // The view's storage is the callee's committed storage and may
            // legitimately reference big_maps it owns.
            let storage = typecheck_value(
                &storage_value,
                ctx,
                &storage_ty,
                AllowForgedLazyStorageId::Yes,
            )?;
            let input_type = view.input_type.parse_ty(ctx.gas())?;
            let output_type = view.output_type.parse_ty(ctx.gas())?;

            // L1 (script_interpreter.ml `iview`) typechecks the view body
            // first (`parse_view`), then gates execution on two gas-metered
            // `ty_eq` checks, returning None on mismatch: the callee's declared
            // output type against the caller-requested return type, then the
            // caller's argument type against the callee's declared input type.
            // We mirror that order, so the body typecheck is charged even when
            // a `ty_eq` later fails. The `||` short-circuits so the input
            // check's gas is not charged on an output mismatch, like L1's
            // gas-monad; gas exhaustion propagates (it does not collapse to
            // None).
            let Micheline::Seq(instrs) = view.code else {
                stack.push(V::Option(None));
                return Ok(StepResult::Done);
            };
            let stateful_accounts = ctx.stateful_accounts();
            let code = match crate::typechecker::typecheck_view(
                instrs,
                ctx.gas(),
                Type::Pair(PairBox::new(input_type.clone(), storage_ty)),
                output_type.clone(),
                stateful_accounts,
            ) {
                Ok(code) => code,
                // Gas exhaustion / cost overflow must abort like L1, not
                // collapse to None. An ill-typed view body keeps the existing
                // None behaviour (tracked separately by L2-1635).
                Err(crate::typechecker::TcError::OutOfGas(e)) => return Err(e.into()),
                Err(crate::typechecker::TcError::CostOverflow(e)) => return Err(e.into()),
                Err(_) => {
                    stack.push(V::Option(None));
                    return Ok(StepResult::Done);
                }
            };

            if !view_ty_eq(ctx.gas(), &output_type, return_type)?
                || !view_ty_eq(ctx.gas(), arg_type, &input_type)?
            {
                stack.push(V::Option(None));
                return Ok(StepResult::Done);
            }

            let initial =
                stk![TypedValue::new_pair_rc(input, RcTypedValue::new(storage))];
            Ok(StepResult::OpenView {
                code,
                initial,
                new_self_address: AddressHash::Kt1(kt1),
                new_sender: ctx.self_address(),
                new_amount: 0,
                new_balance: view_balance,
            })
        }
        // Non recursive arms: delegate to the side effect only function.
        _ => {
            interpret_one(i, ctx, arena, stack)?;
            Ok(StepResult::Done)
        }
    }
}

/// L1 caps internal operations at 65,535 (`raw_context.fresh_internal_nonce`):
/// the first allocates nonce 0 and allocating nonce 65,535 fails with
/// `Too_many_internal_operations`. Mirror that bound at production.
///
/// Exposed so the block-finalization backstop (`renumber_nonces`) rejects at
/// exactly the same boundary instead of redefining the literal.
pub const MAX_INTERNAL_OPERATIONS: u128 = 65_535;

/// Allocate the counter of a new internal operation, failing with
/// [`InterpretError::TooManyInternalOperations`] at
/// [`MAX_INTERNAL_OPERATIONS`]. Every producer of internal operations must go
/// through it, including those outside the interpreter.
pub fn fresh_operation_counter<'a>(
    ctx: &mut impl CtxTrait<'a>,
) -> Result<u128, InterpretError> {
    let counter = ctx.operation_counter();
    if counter >= MAX_INTERNAL_OPERATIONS {
        return Err(InterpretError::TooManyInternalOperations);
    }
    Ok(counter)
}

fn interpret_one<'a>(
    i: &Instruction<'a>,
    ctx: &mut impl CtxTrait<'a>,
    arena: &'a Arena<Micheline<'a>>,
    stack: &mut IStack<'a>,
) -> Result<(), InterpretError> {
    use Instruction as I;
    use TypedValue as V;

    // Two macros: `pop_rc!` keeps the `RcTypedValue`, `pop!` calls
    // `unwrap_or_clone` on it. Prefer `pop_rc!` for read-only / forwarding
    // access (no risk of deep-cloning a shared collection); use `pop!`
    // only when the value is consumed by value.
    //
    // Usage:
    // `pop_rc!()` pops the top element from the stack, propagating
    //   `InterpretError::InternalError(EmptyValueStackPop)` on `?` if empty.
    // `pop!()` pops and `unwrap_or_clone`s the top element, propagating the same
    //   error on `?`.
    // `pop!(T::Foo)` pops, `unwrap_or_clone`s, then matches `T::Foo(x)` returning
    //   `x`; on type mismatch propagates
    //   `InterpretError::InternalError(TypeMismatchOnPop { expected })`.
    // `pop!(T::Bar, x, y, z)` pops, `unwrap_or_clone`s, matches `T::Bar(x, y, z)`
    //   and binds the fields in the surrounding scope (statement form).
    //
    // `top_mut!(T::Foo)` borrows the top of the stack as `&mut Foo`'s inner
    //   payload, propagating `StackOob` on empty and
    //   `InterpretError::InternalError(TypeMismatchOnTop { expected })` on
    //   variant mismatch.
    macro_rules! pop_rc {
        () => {{
            stack.pop().ok_or(InterpretError::InternalError(
                InterpretInvariant::EmptyValueStackPop,
            ))?
        }};
    }

    macro_rules! pop {
        () => {{
            pop_rc!().unwrap_or_clone()
        }};
        ($p:path) => {{
            // `TypedValue`'s iterative `Drop` forbids moving a payload out by
            // pattern match (E0509); borrow the field and `take_out` it.
            let mut v = pop!();
            match &mut v {
                #[allow(unused_parens)]
                $p(i) => $crate::ast::TakeOut::take_out(i),
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatchOnPop {
                            expected: stringify!($p),
                        },
                    ))
                }
            }
        }};
        ($p:path, $( $a:ident ),+) => {
            #[allow(unused_parens)]
            let ($($a),*) = {
                let mut v = pop!();
                match &mut v {
                    $p($($a),*) => ($($crate::ast::TakeOut::take_out($a)),*),
                    _ => {
                        return Err(InterpretError::InternalError(
                            InterpretInvariant::TypeMismatchOnPop {
                                expected: stringify!($p),
                            },
                        ))
                    }
                }
            };
        };
    }

    // `pop_ref!(x, Foo)` pops the stack and binds `x` as a borrow into
    // `V::Foo`'s payload, without cloning. Expands to two `let`s so the
    // intermediate `RcTypedValue` lives in the caller's scope and `x`
    // stays a valid reference.
    macro_rules! pop_ref {
        ($var:ident, $ctor:tt) => {
            let __pop_ref_rc = pop_rc!();
            let $var = match &*__pop_ref_rc {
                V::$ctor(x) => x,
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatchOnPop {
                            expected: concat!("V::", stringify!($ctor)),
                        },
                    ))
                }
            };
        };
    }

    macro_rules! top_mut {
        ($p:path) => {{
            let top_rc = stack.get_mut(0)?;
            match top_rc.make_mut() {
                #[allow(unused_parens)]
                $p(i) => i,
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatchOnTop {
                            expected: stringify!($p),
                        },
                    ))
                }
            }
        }};
    }

    match i {
        I::Add(overload) => match overload {
            overloads::Add::IntInt => {
                let o1 = pop!(V::Int);
                let o2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::add_num(&o1, &o2)?)?;
                let sum = o1 + o2;
                stack.push(V::Int(sum));
            }
            overloads::Add::NatNat => {
                let o1 = pop!(V::Nat);
                let o2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::add_num(&o1, &o2)?)?;
                let sum = o1 + o2;
                stack.push(V::Nat(sum));
            }
            overloads::Add::IntNat => {
                let o1 = pop!(V::Int);
                let o2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::add_num(&o1, &o2)?)?;
                let sum = o1 + BigInt::from(o2);
                stack.push(V::Int(sum));
            }
            overloads::Add::NatInt => {
                let o1 = pop!(V::Nat);
                let o2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::add_num(&o1, &o2)?)?;
                let sum = BigInt::from(o1) + o2;
                stack.push(V::Int(sum));
            }
            overloads::Add::MutezMutez => {
                let o1 = pop!(V::Mutez);
                let o2 = pop!(V::Mutez);
                ctx.gas().consume(interpret_cost::ADD_TEZ)?;
                let sum = o1.checked_add(o2).ok_or(InterpretError::Overflow)?;
                stack.push(V::Mutez(sum));
            }
            #[cfg(feature = "bls")]
            overloads::Add::Bls12381Fr => {
                let o1 = pop!(V::Bls12381Fr);
                let o2 = pop!(V::Bls12381Fr);
                ctx.gas().consume(interpret_cost::ADD_BLS_FR)?;
                stack.push(V::Bls12381Fr(o1 + o2));
            }
            #[cfg(feature = "bls")]
            overloads::Add::Bls12381G1 => {
                let o1 = pop!(V::Bls12381G1);
                let o2 = pop!(V::Bls12381G1);
                ctx.gas().consume(interpret_cost::ADD_BLS_G1)?;
                stack.push(V::new_bls12381_g1(o1.as_ref() + o2.as_ref()));
            }
            #[cfg(feature = "bls")]
            overloads::Add::Bls12381G2 => {
                let o1 = pop!(V::Bls12381G2);
                let o2 = pop!(V::Bls12381G2);
                ctx.gas().consume(interpret_cost::ADD_BLS_G2)?;
                stack.push(V::new_bls12381_g2(o1.as_ref() + o2.as_ref()));
            }
            overloads::Add::IntTimestamp => {
                let o1 = pop!(V::Int);
                let o2 = pop!(V::Timestamp);
                ctx.gas().consume(interpret_cost::add_num(&o1, &o2)?)?;
                stack.push(V::Timestamp(o1 + o2));
            }
            overloads::Add::TimestampInt => {
                let o1 = pop!(V::Timestamp);
                let o2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::add_num(&o1, &o2)?)?;
                stack.push(V::Timestamp(o1 + o2));
            }
        },
        I::Sub(overload) => match overload {
            overloads::Sub::IntInt => {
                let o1 = pop!(V::Int);
                let o2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::sub_num(&o1, &o2)?)?;
                let diff = o1 - o2;
                stack.push(V::Int(diff));
            }
            overloads::Sub::NatNat => {
                let o1 = pop!(V::Nat);
                let o2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::sub_num(&o1, &o2)?)?;
                let diff = BigInt::from(o1) - BigInt::from(o2);
                stack.push(V::Int(diff));
            }
            overloads::Sub::IntNat => {
                let o1 = pop!(V::Int);
                let o2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::sub_num(&o1, &o2)?)?;
                let diff = o1 - BigInt::from(o2);
                stack.push(V::Int(diff));
            }
            overloads::Sub::NatInt => {
                let o1 = pop!(V::Nat);
                let o2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::sub_num(&o1, &o2)?)?;
                let diff = BigInt::from(o1) - o2;
                stack.push(V::Int(diff));
            }
            overloads::Sub::TimestampInt => {
                let o1 = pop!(V::Timestamp);
                let o2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::sub_num(&o1, &o2)?)?;
                stack.push(V::Timestamp(o1 - o2));
            }
            overloads::Sub::TimestampTimestamp => {
                let o1 = pop!(V::Timestamp);
                let o2 = pop!(V::Timestamp);
                ctx.gas().consume(interpret_cost::sub_num(&o1, &o2)?)?;
                stack.push(V::Int(o1 - o2));
            }
        },
        I::Mul(overload) => match overload {
            overloads::Mul::NatNat => {
                let x1 = pop!(V::Nat);
                let x2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::mul_nat(&x1, &x2)?)?;
                let res = x1 * x2;
                stack.push(V::Nat(res));
            }
            overloads::Mul::NatInt => {
                let x1 = pop!(V::Nat);
                let x2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::mul_int(&x1, &x2)?)?;
                let res = BigInt::from(x1) * x2;
                stack.push(V::Int(res));
            }
            overloads::Mul::IntNat => {
                let x1 = pop!(V::Int);
                let x2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::mul_int(&x1, &x2)?)?;
                let res = x1 * BigInt::from(x2);
                stack.push(V::Int(res));
            }
            overloads::Mul::IntInt => {
                let x1 = pop!(V::Int);
                let x2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::mul_int(&x1, &x2)?)?;
                let res = x1 * x2;
                stack.push(V::Int(res));
            }
            overloads::Mul::MutezNat => {
                ctx.gas().consume(interpret_cost::MUL_TEZ_NAT)?;
                let x1 = pop!(V::Mutez);
                let x2 =
                    i64::try_from(pop!(V::Nat)).map_err(|_| InterpretError::Overflow)?;
                let res = x1.checked_mul(x2).ok_or(InterpretError::Overflow)?;
                stack.push(V::Mutez(res));
            }
            overloads::Mul::NatMutez => {
                ctx.gas().consume(interpret_cost::MUL_NAT_TEZ)?;
                let x1 =
                    i64::try_from(pop!(V::Nat)).map_err(|_| InterpretError::Overflow)?;
                let x2 = pop!(V::Mutez);
                let res = x1.checked_mul(x2).ok_or(InterpretError::Overflow)?;
                stack.push(V::Mutez(res));
            }
            #[cfg(feature = "bls")]
            overloads::Mul::Bls12381G1Bls12381Fr => {
                ctx.gas().consume(interpret_cost::MUL_BLS_G1)?;
                let x1 = pop!(V::Bls12381G1);
                let x2 = pop!(V::Bls12381Fr);
                stack.push(V::new_bls12381_g1(x1.as_ref() * x2));
            }
            #[cfg(feature = "bls")]
            overloads::Mul::Bls12381G2Bls12381Fr => {
                ctx.gas().consume(interpret_cost::MUL_BLS_G2)?;
                let x1 = pop!(V::Bls12381G2);
                let x2 = pop!(V::Bls12381Fr);
                stack.push(V::new_bls12381_g2(x1.as_ref() * x2));
            }
            #[cfg(feature = "bls")]
            overloads::Mul::Bls12381FrBls12381Fr => {
                ctx.gas().consume(interpret_cost::MUL_BLS_FR)?;
                let x1 = pop!(V::Bls12381Fr);
                let x2 = pop!(V::Bls12381Fr);
                stack.push(V::Bls12381Fr(x1 * x2));
            }
            #[cfg(feature = "bls")]
            overloads::Mul::NatBls12381Fr => {
                let nat = pop!(V::Nat);
                ctx.gas()
                    .consume(interpret_cost::mul_bls_fr_big_int(&nat)?)?;
                let x1 = bls::Fr::from_big_int(&nat.into());
                let x2 = pop!(V::Bls12381Fr);
                stack.push(V::Bls12381Fr(x1 * x2));
            }
            #[cfg(feature = "bls")]
            overloads::Mul::IntBls12381Fr => {
                let int = pop!(V::Int);
                ctx.gas()
                    .consume(interpret_cost::mul_bls_fr_big_int(&int)?)?;
                let x1 = bls::Fr::from_big_int(&int);
                let x2 = pop!(V::Bls12381Fr);
                stack.push(V::Bls12381Fr(x1 * x2));
            }
            #[cfg(feature = "bls")]
            overloads::Mul::Bls12381FrNat => {
                let x1 = pop!(V::Bls12381Fr);
                let nat = pop!(V::Nat);
                ctx.gas()
                    .consume(interpret_cost::mul_bls_fr_big_int(&nat)?)?;
                let x2 = bls::Fr::from_big_int(&nat.into());
                stack.push(V::Bls12381Fr(x1 * x2));
            }
            #[cfg(feature = "bls")]
            overloads::Mul::Bls12381FrInt => {
                let x1 = pop!(V::Bls12381Fr);
                let int = pop!(V::Int);
                ctx.gas()
                    .consume(interpret_cost::mul_bls_fr_big_int(&int)?)?;
                let x2 = bls::Fr::from_big_int(&int);
                stack.push(V::Bls12381Fr(x1 * x2));
            }
        },
        I::EDiv(overload) => match overload {
            overloads::EDiv::NatNat => {
                let x1 = pop!(V::Nat);
                let x2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::ediv_nat(&x1, &x2)?)?;
                if x2 == BigUint::zero() {
                    stack.push(V::Option(None));
                } else {
                    let (quotient, remainder) = BigUint::div_rem(&x1, &x2);
                    stack.push(V::new_option(Some(V::new_pair(
                        V::Nat(quotient),
                        V::Nat(remainder),
                    ))));
                }
            }
            overloads::EDiv::NatInt => {
                let x1 = pop!(V::Nat);
                let x2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::ediv_int(&x1, &x2)?)?;
                if x2 == BigInt::zero() {
                    stack.push(V::Option(None));
                } else {
                    let (quotient, remainder) = BigUint::div_rem(&x1, x2.magnitude());
                    if x2.sign() == Sign::Plus {
                        stack.push(V::new_option(Some(V::new_pair(
                            V::Int(BigInt::from_biguint(Sign::Plus, quotient)),
                            V::Nat(remainder),
                        ))));
                    } else {
                        stack.push(V::new_option(Some(V::new_pair(
                            V::Int(BigInt::from_biguint(Sign::Minus, quotient)),
                            V::Nat(remainder),
                        ))));
                    }
                }
            }
            overloads::EDiv::IntNat => {
                let x1 = pop!(V::Int);
                let x2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::ediv_int(&x1, &x2)?)?;
                if x2 == BigUint::zero() {
                    stack.push(V::Option(None));
                } else {
                    let (quotient, remainder) = BigUint::div_rem(x1.magnitude(), &x2);
                    if x1.sign() != Sign::Minus {
                        stack.push(V::new_option(Some(V::new_pair(
                            V::Int(BigInt::from_biguint(Sign::Plus, quotient)),
                            V::Nat(remainder),
                        ))));
                    } else {
                        stack.push(V::new_option(Some(if remainder > BigUint::zero() {
                            V::new_pair(
                                V::Int(BigInt::from_biguint(Sign::Minus, quotient) - 1),
                                V::Nat(x2 - remainder),
                            )
                        } else {
                            V::new_pair(
                                V::Int(BigInt::from_biguint(Sign::Minus, quotient)),
                                V::Nat(remainder),
                            )
                        })));
                    }
                }
            }
            overloads::EDiv::IntInt => {
                let x1 = pop!(V::Int);
                let x2 = pop!(V::Int);
                ctx.gas().consume(interpret_cost::ediv_int(&x1, &x2)?)?;
                if x2.sign() == Sign::NoSign {
                    stack.push(V::Option(None));
                } else {
                    // Take the divisor's magnitude by value so a negative
                    // dividend's remainder `|x2| - r` reuses its buffer
                    // instead of allocating a fresh copy, as `IntNat` does.
                    let (sign2, magnitude2) = x2.into_parts();
                    let (quotient, remainder) =
                        BigUint::div_rem(x1.magnitude(), &magnitude2);
                    match (x1.sign(), sign2) {
                        (Sign::Minus, Sign::Minus) => {
                            stack.push(V::new_option(Some(
                                if remainder > BigUint::zero() {
                                    V::new_pair(
                                        V::Int(
                                            BigInt::from_biguint(Sign::Plus, quotient)
                                                + 1,
                                        ),
                                        V::Nat(magnitude2 - remainder),
                                    )
                                } else {
                                    V::new_pair(
                                        V::Int(BigInt::from_biguint(
                                            Sign::Plus,
                                            quotient,
                                        )),
                                        V::Nat(remainder),
                                    )
                                },
                            )));
                        }
                        (Sign::Minus, Sign::Plus) => {
                            stack.push(V::new_option(Some(
                                if remainder > BigUint::zero() {
                                    V::new_pair(
                                        V::Int(
                                            BigInt::from_biguint(Sign::Minus, quotient)
                                                - 1,
                                        ),
                                        V::Nat(magnitude2 - remainder),
                                    )
                                } else {
                                    V::new_pair(
                                        V::Int(BigInt::from_biguint(
                                            Sign::Minus,
                                            quotient,
                                        )),
                                        V::Nat(remainder),
                                    )
                                },
                            )));
                        }
                        (_, Sign::Plus) => {
                            stack.push(V::new_option(Some(V::new_pair(
                                V::Int(BigInt::from_biguint(Sign::Plus, quotient)),
                                V::Nat(remainder),
                            ))));
                        }
                        (_, Sign::Minus) => {
                            stack.push(V::new_option(Some(V::new_pair(
                                V::Int(BigInt::from_biguint(Sign::Minus, quotient)),
                                V::Nat(remainder),
                            ))));
                        }
                        _ => stack.push(V::Option(None)),
                    }
                }
            }
            overloads::EDiv::MutezNat => {
                let x1 = pop!(V::Mutez);
                let x2 = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::EDIV_TEZ_NAT)?;
                if x2 == BigUint::zero() {
                    stack.push(V::Option(None));
                } else {
                    let x2_i64 = x2.to_i64();
                    match x2_i64 {
                        Some(x2_i64) => {
                            let (quotient, remainder) = Integer::div_rem(&x1, &x2_i64);
                            stack.push(V::new_option(Some(V::new_pair(
                                V::Mutez(quotient),
                                V::Mutez(remainder),
                            ))));
                        }
                        _ => {
                            stack.push(V::new_option(Some(V::new_pair(
                                V::Mutez(0),
                                V::Mutez(x1),
                            ))));
                        }
                    }
                }
            }
            overloads::EDiv::MutezMutez => {
                let x1 = pop!(V::Mutez);
                let x2 = pop!(V::Mutez);
                ctx.gas().consume(interpret_cost::EDIV_TEZ_TEZ)?;
                if x2 == 0 {
                    stack.push(V::Option(None));
                } else {
                    let (quotient, remainder) = Integer::div_rem(&x1, &x2);
                    stack.push(V::new_option(Some(V::new_pair(
                        V::Nat(BigUint::try_from(quotient).unwrap()), // cannot fail because `x1` and `x2` are of Mutez type and thus non-negative
                        V::Mutez(remainder),
                    ))));
                }
            }
        },
        I::Neg(overload) => match overload {
            overloads::Neg::Nat => {
                let v = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::neg_int(&v)?)?;
                stack.push(V::Int(BigInt::from_biguint(Sign::Minus, v)));
            }
            overloads::Neg::Int => {
                let v = pop!(V::Int);
                ctx.gas().consume(interpret_cost::neg_int(&v)?)?;
                stack.push(V::Int(-v));
            }
            #[cfg(feature = "bls")]
            overloads::Neg::Bls12381G1 => {
                ctx.gas().consume(interpret_cost::NEG_G1)?;
                let v = top_mut!(V::Bls12381G1).as_mut();
                *v = -(v as &bls::G1);
            }
            #[cfg(feature = "bls")]
            overloads::Neg::Bls12381G2 => {
                ctx.gas().consume(interpret_cost::NEG_G2)?;
                let v = top_mut!(V::Bls12381G2).as_mut();
                *v = -(v as &bls::G2);
            }
            #[cfg(feature = "bls")]
            overloads::Neg::Bls12381Fr => {
                ctx.gas().consume(interpret_cost::NEG_FR)?;
                let v = top_mut!(V::Bls12381Fr);
                *v = -(v as &bls::Fr);
            }
        },
        I::Lsl(overload) => match overload {
            overloads::Lsl::Nat => {
                let o1 = pop!(V::Nat);
                let o2 = pop!(V::Nat);

                if o2 > BigUint::from(256u16) {
                    return Err(InterpretError::Overflow);
                }

                let o2_usize = o2.to_usize().ok_or(InterpretError::Overflow)?;
                ctx.gas().consume(interpret_cost::lsl_nat(&o1)?)?;
                stack.push(V::Nat(o1.shl(o2_usize)));
            }
            overloads::Lsl::Bytes => {
                pop_ref!(o1, Bytes);
                let o2 = pop!(V::Nat);

                if o2 > BigUint::from(64000u16) {
                    return Err(InterpretError::Overflow);
                }

                let o2 = o2.to_u64().ok_or(InterpretError::Overflow)?;
                let byte_shifts = o2 / 8;
                let bit_shifts = o2 % 8;
                ctx.gas()
                    .consume(interpret_cost::lsl_bytes(o1, &o2, &byte_shifts)?)?;

                let left_pad = bit_shifts > 0;
                let mut result: Vec<u8> =
                    vec![
                        0;
                        o1.len() + byte_shifts as usize + if left_pad { 1 } else { 0 }
                    ];
                let mut carry = 0u8;

                for (i, &byte) in o1.iter().enumerate().rev() {
                    result[i + if left_pad { 1 } else { 0 }] =
                        (byte << bit_shifts) | carry;
                    if left_pad {
                        carry = byte >> (8 - bit_shifts);
                    }
                }

                if left_pad {
                    result[0] = carry;
                }

                stack.push(V::Bytes(result));
            }
        },
        I::Lsr(overload) => match overload {
            overloads::Lsr::Nat => {
                let o1 = pop!(V::Nat);
                let o2 = pop!(V::Nat);

                if o2 > BigUint::from(256u16) {
                    return Err(InterpretError::Overflow);
                }

                let o2_usize = o2.to_usize().ok_or(InterpretError::Overflow)?;
                ctx.gas().consume(interpret_cost::lsr_nat(&o1)?)?;
                stack.push(V::Nat(o1.shr(o2_usize)));
            }
            overloads::Lsr::Bytes => {
                pop_ref!(o1, Bytes);
                let o2 = pop!(V::Nat);

                // L1 deliberately leaves `LSR bytes` unbounded on the shift
                // count: any count too large to address the bit width of `o1`
                // shifts the operand out completely and yields empty bytes
                // (see `Script_bytes.bytes_lsr` in
                // `src/proto_alpha/lib_protocol/script_bytes.ml`). Saturating
                // an out-of-`usize` count to `usize::MAX` produces empty bytes
                // the same way L1 does, instead of trapping with `Overflow`:
                // `byte_shifts` below clamps to `o1.len()`, so the result is
                // an empty vector.
                let o2_usize = o2.to_usize().unwrap_or(usize::MAX);
                ctx.gas()
                    .consume(interpret_cost::lsr_bytes(o1, &o2_usize)?)?;

                let byte_shifts = min(o2_usize / 8, o1.len());
                let bit_shifts = o2_usize % 8;

                let need_carry = bit_shifts > 0;
                let mut result: Vec<u8> = vec![0; o1.len() - byte_shifts];
                let mut carry = 0u8;

                for (i, byte) in o1.iter().enumerate() {
                    if i >= o1.len() - byte_shifts {
                        break;
                    }
                    result[i] = (byte >> bit_shifts) | carry;
                    if need_carry {
                        carry = byte << (8 - bit_shifts);
                    }
                }

                stack.push(V::Bytes(result));
            }
        },
        I::SubMutez => {
            ctx.gas().consume(interpret_cost::SUB_MUTEZ)?;
            let v1 = pop!(V::Mutez);
            let v2 = pop!(V::Mutez);
            if v1 >= v2 {
                stack.push(V::new_option(Some(V::Mutez(v1 - v2))));
            } else {
                stack.push(V::Option(None));
            }
        }
        I::And(overload) => match overload {
            overloads::And::Bool => {
                let o1 = pop!(V::Bool);
                let o2 = top_mut!(V::Bool);
                ctx.gas().consume(interpret_cost::AND_BOOL)?;
                *o2 &= o1;
            }
            overloads::And::NatNat => {
                pop_ref!(o1, Nat);
                pop_ref!(o2, Nat);
                ctx.gas().consume(interpret_cost::and_nat(o1, o2)?)?;
                stack.push(V::Nat(o1 & o2));
            }
            overloads::And::IntNat => {
                pop_ref!(o1, Int);
                pop_ref!(o2, Nat);
                ctx.gas().consume(interpret_cost::and_int_nat(o1, o2)?)?;
                let res = if o1.sign() == Sign::Minus {
                    // Negative operand needs an owned signed value
                    BigUint::try_from(BigInt::from(o2.clone()) & o1).unwrap()
                } else {
                    o1.magnitude() & o2
                };
                stack.push(V::Nat(res));
            }
            overloads::And::Bytes => {
                pop_ref!(o1, Bytes);
                pop_ref!(o2, Bytes);
                ctx.gas().consume(interpret_cost::and_bytes(o1, o2)?)?;
                // Result length is the smaller operand's; bytes align at the right.
                let n = min(o1.len(), o2.len());
                let mut res = vec![0u8; n];
                for k in 1..=n {
                    res[n - k] = o1[o1.len() - k] & o2[o2.len() - k];
                }
                stack.push(V::Bytes(res));
            }
        },
        I::Or(overload) => match overload {
            overloads::Or::Bool => {
                let o1 = pop!(V::Bool);
                let o2 = top_mut!(V::Bool);
                ctx.gas().consume(interpret_cost::OR_BOOL)?;
                *o2 |= o1;
            }
            overloads::Or::Nat => {
                pop_ref!(o1, Nat);
                pop_ref!(o2, Nat);
                ctx.gas().consume(interpret_cost::or_num(o1, o2)?)?;
                stack.push(V::Nat(o1 | o2));
            }
            overloads::Or::Bytes => {
                pop_ref!(o1, Bytes);
                pop_ref!(o2, Bytes);
                ctx.gas().consume(interpret_cost::or_bytes(o1, o2)?)?;
                // Result length is the larger operand's; shorter combines at the right.
                let (long, short) = if o1.len() >= o2.len() {
                    (o1, o2)
                } else {
                    (o2, o1)
                };
                let mut res = long.to_vec();
                let off = long.len() - short.len();
                for (k, b) in short.iter().enumerate() {
                    res[off + k] |= b;
                }
                stack.push(V::Bytes(res));
            }
        },
        I::Xor(overloads) => match overloads {
            overloads::Xor::Bool => {
                let o1 = pop!(V::Bool);
                let o2 = top_mut!(V::Bool);
                ctx.gas().consume(interpret_cost::XOR_BOOL)?;
                *o2 ^= o1;
            }
            overloads::Xor::Nat => {
                pop_ref!(o1, Nat);
                pop_ref!(o2, Nat);
                ctx.gas().consume(interpret_cost::xor_nat(o1, o2)?)?;
                stack.push(V::Nat(o1 ^ o2));
            }
            overloads::Xor::Bytes => {
                pop_ref!(o1, Bytes);
                pop_ref!(o2, Bytes);
                ctx.gas().consume(interpret_cost::xor_bytes(o1, o2)?)?;
                // Result length is the larger operand's; shorter combines at the right.
                let (long, short) = if o1.len() >= o2.len() {
                    (o1, o2)
                } else {
                    (o2, o1)
                };
                let mut res = long.to_vec();
                let off = long.len() - short.len();
                for (k, b) in short.iter().enumerate() {
                    res[off + k] ^= b;
                }
                stack.push(V::Bytes(res));
            }
        },
        I::Not(overload) => match overload {
            overloads::Not::Bool => {
                let o = top_mut!(V::Bool);
                ctx.gas().consume(interpret_cost::NOT_BOOL)?;
                *o = !*o;
            }
            overloads::Not::Int => {
                pop_ref!(o, Int);
                ctx.gas().consume(interpret_cost::not_num(o)?)?;
                stack.push(V::Int(!o));
            }
            overloads::Not::Nat => {
                pop_ref!(o, Nat);
                ctx.gas().consume(interpret_cost::not_num(o)?)?;
                // NOT of a nat is `-(n + 1)`, read without owning the operand.
                stack.push(V::Int(BigInt::from_biguint(Sign::Minus, o + 1u32)))
            }
            overloads::Not::Bytes => {
                pop_ref!(o, Bytes);
                ctx.gas().consume(interpret_cost::not_bytes(o)?)?;
                stack.push(V::Bytes(o.iter().map(|b| !b).collect()));
            }
        },
        // Control-flow / sub-stack instructions are handled by the iterative
        // driver (interpret_step returns StepResult::Open*). interpret_one is
        // only reached via the driver's `_` fallthrough for non-control-flow
        // ops, so seeing one here is a driver invariant violation.
        I::Seq(..)
        | I::Dip(..)
        | I::If(..)
        | I::IfNone(..)
        | I::IfCons(..)
        | I::IfLeft(..)
        | I::Loop(..)
        | I::LoopLeft(..)
        | I::Iter(..)
        | I::Map(..)
        | I::Exec
        | I::IView { .. } => Err(InterpretError::InternalError(
            InterpretInvariant::UnreachableState,
        ))?,
        I::Drop(opt_height) => {
            ctx.gas().consume(interpret_cost::drop(*opt_height)?)?;
            let drop_height: usize = opt_height.unwrap_or(1) as usize;
            stack.drop_top(drop_height)?;
        }
        I::Dup(opt_height) => {
            ctx.gas().consume(interpret_cost::dup(*opt_height)?)?;
            let dup_height: usize = opt_height.unwrap_or(1) as usize;
            stack.push(stack.get(dup_height - 1)?.clone());
        }
        I::Dig(dig_height) => {
            ctx.gas().consume(interpret_cost::dig(*dig_height)?)?;
            if *dig_height > 0 {
                let e = stack.remove(*dig_height as usize)?;
                stack.push(e);
            }
        }
        I::Dug(dug_height) => {
            ctx.gas().consume(interpret_cost::dug(*dug_height)?)?;
            if *dug_height > 0 {
                let e = pop_rc!();
                stack.insert(*dug_height as usize, e)?;
            }
        }
        I::Gt => {
            ctx.gas().consume(interpret_cost::GT)?;
            pop_ref!(i, Int);
            stack.push(V::Bool(i.is_positive()));
        }
        I::Ge => {
            ctx.gas().consume(interpret_cost::GE)?;
            pop_ref!(i, Int);
            stack.push(V::Bool(!i.is_negative()));
        }
        I::Eq => {
            ctx.gas().consume(interpret_cost::EQ)?;
            pop_ref!(i, Int);
            stack.push(V::Bool(i.is_zero()));
        }
        I::Neq => {
            ctx.gas().consume(interpret_cost::NEQ)?;
            pop_ref!(i, Int);
            stack.push(V::Bool(!i.is_zero()));
        }
        I::Le => {
            ctx.gas().consume(interpret_cost::LE)?;
            pop_ref!(i, Int);
            stack.push(V::Bool(!i.is_positive()));
        }
        I::Lt => {
            ctx.gas().consume(interpret_cost::LT)?;
            pop_ref!(i, Int);
            stack.push(V::Bool(i.is_negative()));
        }
        I::Abs => {
            let i = pop!(V::Int);
            ctx.gas().consume(interpret_cost::abs(&i)?)?;
            stack.push(V::Nat(i.into_parts().1));
        }
        I::IsNat => {
            let i = pop!(V::Int);
            ctx.gas().consume(interpret_cost::isnat(&i)?)?;
            stack.push(V::new_option(i.try_into().ok().map(V::Nat)));
        }
        I::Int(overload) => match overload {
            overloads::Int::Nat => {
                let i = pop!(V::Nat);
                ctx.gas().consume(interpret_cost::int_nat(&i)?)?;
                stack.push(V::Int(i.into()));
            }
            #[cfg(feature = "bls")]
            overloads::Int::Bls12381Fr => {
                pop_ref!(i, Bls12381Fr);
                ctx.gas().consume(interpret_cost::INT_BLS_FR)?;
                stack.push(V::Int(i.to_big_int()))
            }
            overloads::Int::Bytes => {
                pop_ref!(i, Bytes);
                ctx.gas().consume(interpret_cost::int_bytes(i.len())?)?;
                stack.push(V::Int(BigInt::from_signed_bytes_be(i)))
            }
        },
        I::Nat => {
            pop_ref!(i, Bytes);
            ctx.gas().consume(interpret_cost::nat_bytes(i.len())?)?;
            stack.push(V::Nat(BigUint::from_bytes_be(i)))
        }
        I::Bytes(overload) => match overload {
            overloads::Bytes::Nat => {
                pop_ref!(i, Nat);
                ctx.gas().consume(interpret_cost::bytes_nat(i)?)?;
                stack.push(V::Bytes(if i.is_zero() {
                    Vec::new() // empty
                } else {
                    i.to_bytes_be()
                }));
            }
            overloads::Bytes::Int => {
                pop_ref!(i, Int);
                ctx.gas().consume(interpret_cost::bytes_int(i)?)?;
                stack.push(V::Bytes(if i.is_zero() {
                    Vec::new() // empty
                } else {
                    i.to_signed_bytes_be()
                }));
            }
        },
        I::Push(v) => {
            ctx.gas().consume(interpret_cost::PUSH)?;
            stack.push(v.clone());
        }
        I::Swap => {
            ctx.gas().consume(interpret_cost::SWAP)?;
            stack.swap(0, 1)?;
        }
        I::Failwith(ty) => {
            // The failed value is unparsed and encoded at the expense of the
            // operation gas, as L1 does. `pop_rc!` + borrowed unparse: read
            // the value through its shared `Rc` instead of deep-copying it.
            let with = pop_rc!()
                .clone_into_micheline_optimized_legacy(arena, ctx.gas(), None)?
                .encode(ctx.gas())??;
            let ty = ty
                .into_micheline_optimized_legacy(arena, ctx.gas())?
                .encode(ctx.gas())??;
            // Above the cap, the error carries a small placeholder of type
            // `string` instead, so that a large value does not make a large
            // receipt. L1 has no such cap, see the `FAILWITH` divergence in
            // `DESIGN.md`.
            if with.len().saturating_add(ty.len())
                > crate::bounded_fmt::MAX_INTERPRET_ERROR_RENDER_BYTES
            {
                return Err(InterpretError::FailedWith {
                    ty: MichelineBytes(FAILWITH_PLACEHOLDER_TYPE_BYTES.to_vec()),
                    with: MichelineBytes(FAILWITH_PLACEHOLDER_BYTES.to_vec()),
                });
            }
            return Err(InterpretError::FailedWith {
                ty: MichelineBytes(ty),
                with: MichelineBytes(with),
            });
        }
        I::Never => {
            return Err(InterpretError::InternalError(
                InterpretInvariant::UnreachableState,
            ))
        }
        I::Unit => {
            ctx.gas().consume(interpret_cost::UNIT)?;
            stack.push(V::Unit);
        }
        I::Car => {
            ctx.gas().consume(interpret_cost::CAR)?;
            pop!(V::Pair, l, _r);
            stack.push(l);
        }
        I::Cdr => {
            ctx.gas().consume(interpret_cost::CDR)?;
            pop!(V::Pair, _l, r);
            stack.push(r);
        }
        I::Pair => {
            ctx.gas().consume(interpret_cost::PAIR)?;
            let l = pop_rc!();
            let r = pop_rc!();
            stack.push(V::new_pair_rc(l, r));
        }
        I::PairN(n) => {
            ctx.gas().consume(interpret_cost::pair_n(*n as usize)?)?;
            let res = stack
                .drain_top(*n as usize)?
                .rev()
                .reduce(|acc, e| V::new_pair_rc(e, acc).into())
                .ok_or(InterpretError::InternalError(
                    InterpretInvariant::UnreachableState,
                ))?;
            stack.push(res);
        }
        I::Unpair => {
            ctx.gas().consume(interpret_cost::UNPAIR)?;
            pop!(V::Pair, l, r);
            stack.push(r);
            stack.push(l);
        }
        I::UnpairN(n) => {
            ctx.gas().consume(interpret_cost::unpair_n(*n as usize)?)?;
            // Iterative descent: walk the right-comb spine, recording each
            // `l` in `lefts` (post-order push: deepest pair value goes first,
            // then `lefts` in reverse so `l_0` ends on top). Mirrors the
            // recursive `fn fill` behaviour bit-for-bit but does not grow a
            // Rust frame per nesting level -- a depth-N right-comb on the
            // stack with `UNPAIR (N+1)` would otherwise overflow the kernel's
            // ~1 MiB Rust stack around N ≈ 100. L2-1434 in-scope item.
            let mut cur = pop_rc!();
            let total = *n as usize;
            stack.reserve(total);
            let mut lefts: Vec<RcTypedValue<'a>> =
                Vec::with_capacity(total.saturating_sub(1));
            for _ in 0..(n - 1) {
                let next = match cur.as_ref() {
                    V::Pair(l, r) => {
                        lefts.push(l.clone());
                        r.clone()
                    }
                    _ => {
                        return Err(InterpretError::InternalError(
                            InterpretInvariant::TypeMismatch {
                                expected: "V::Pair",
                            },
                        ))
                    }
                };
                cur = next;
            }
            stack.push(cur);
            for l in lefts.into_iter().rev() {
                stack.push(l);
            }
        }
        I::ISome => {
            ctx.gas().consume(interpret_cost::SOME)?;
            let v = pop_rc!();
            stack.push(V::new_option_rc(Some(v)));
        }
        I::None => {
            ctx.gas().consume(interpret_cost::NONE)?;
            stack.push(V::new_option(None));
        }
        I::Compare => {
            let l = pop_rc!();
            let r = pop_rc!();
            interpret_cost::compare(ctx.gas(), &l, &r)?;
            let cmp = l
                .partial_cmp(&r)
                .ok_or(InterpretError::CompareError(CompareError::Incomparable))?
                as i8;
            stack.push(V::Int(cmp.into()));
        }
        I::Amount => {
            ctx.gas().consume(interpret_cost::AMOUNT)?;
            stack.push(V::Mutez(ctx.amount()));
        }
        I::Nil => {
            ctx.gas().consume(interpret_cost::NIL)?;
            stack.push(V::List(MichelsonList::new()));
        }
        I::Cons => {
            // Flat cost. `cons` on the backing `rpds::Vector` is O(log32 n)
            // -- it copies one trie node per level when the list is shared,
            // and mutates in place when it is not. No case is O(n).
            //
            // The height is in turn pinned in the low single digits by the
            // gas cap: at 845 gas a `CONS`, ~1M elements (height 3) costs
            // ~886M gas.
            ctx.gas().consume(interpret_cost::CONS)?;
            let elt = pop_rc!();
            let mut lst = pop!(V::List);
            lst.cons(elt);
            stack.push(V::List(lst));
        }
        I::Concat(overload) => match overload {
            overloads::Concat::TwoStrings => {
                pop_ref!(s1, String);
                pop_ref!(s2, String);
                ctx.gas()
                    .consume(interpret_cost::concat_string_pair(s1.len(), s2.len())?)?;
                let total = s1
                    .len()
                    .checked_add(s2.len())
                    .ok_or(InterpretError::Overflow)?;
                let mut result = String::new();
                result
                    .try_reserve_exact(total)
                    .map_err(|_| InterpretError::Overflow)?;
                result.push_str(s1);
                result.push_str(s2);
                stack.push(V::String(result));
            }
            overloads::Concat::TwoBytes => {
                pop_ref!(bs1, Bytes);
                pop_ref!(bs2, Bytes);
                ctx.gas()
                    .consume(interpret_cost::concat_bytes_pair(bs1.len(), bs2.len())?)?;
                let total = bs1
                    .len()
                    .checked_add(bs2.len())
                    .ok_or(InterpretError::Overflow)?;
                let mut result = Vec::new();
                result
                    .try_reserve_exact(total)
                    .map_err(|_| InterpretError::Overflow)?;
                result.extend_from_slice(bs1);
                result.extend_from_slice(bs2);
                stack.push(V::Bytes(result))
            }
            overloads::Concat::ListOfStrings => {
                pop_ref!(list, List);
                ctx.gas()
                    .consume(interpret_cost::concat_list_precheck(list.len())?)?;

                let mut total_len = Checked::zero();
                for val in list {
                    let s = match val.as_ref() {
                        V::String(s) => s,
                        _ => {
                            return Err(InterpretError::InternalError(
                                InterpretInvariant::TypeMismatch {
                                    expected: "V::String",
                                },
                            ))
                        }
                    };
                    total_len += s.len() as u64
                }
                ctx.gas()
                    .consume(interpret_cost::concat_string_list(total_len)?)?;

                let total_len: usize = total_len
                    .ok_or(InterpretError::Overflow)?
                    .try_into()
                    .map_err(|_| InterpretError::Overflow)?;
                let mut result = String::new();
                result
                    .try_reserve_exact(total_len)
                    .map_err(|_| InterpretError::Overflow)?;
                for val in list {
                    let s = match val.as_ref() {
                        V::String(s) => s,
                        _ => {
                            return Err(InterpretError::InternalError(
                                InterpretInvariant::TypeMismatch {
                                    expected: "V::String",
                                },
                            ))
                        }
                    };
                    result.push_str(s);
                }
                stack.push(V::String(result))
            }
            overloads::Concat::ListOfBytes => {
                pop_ref!(list, List);
                ctx.gas()
                    .consume(interpret_cost::concat_list_precheck(list.len())?)?;

                let mut total_len = Checked::zero();
                for val in list {
                    let bs = match val.as_ref() {
                        V::Bytes(bs) => bs,
                        _ => {
                            return Err(InterpretError::InternalError(
                                InterpretInvariant::TypeMismatch {
                                    expected: "V::Bytes",
                                },
                            ))
                        }
                    };
                    total_len += bs.len() as u64
                }
                ctx.gas()
                    .consume(interpret_cost::concat_bytes_list(total_len)?)?;

                let total_len: usize = total_len
                    .ok_or(InterpretError::Overflow)?
                    .try_into()
                    .map_err(|_| InterpretError::Overflow)?;
                let mut result = Vec::new();
                result
                    .try_reserve_exact(total_len)
                    .map_err(|_| InterpretError::Overflow)?;
                for val in list {
                    let bs = match val.as_ref() {
                        V::Bytes(bs) => bs,
                        _ => {
                            return Err(InterpretError::InternalError(
                                InterpretInvariant::TypeMismatch {
                                    expected: "V::Bytes",
                                },
                            ))
                        }
                    };
                    result.extend_from_slice(bs);
                }
                stack.push(V::Bytes(result))
            }
        },
        I::EmptySet => {
            ctx.gas().consume(interpret_cost::EMPTY_SET)?;
            stack.push(V::Set(RedBlackTreeSet::new()))
        }
        I::EmptyMap => {
            ctx.gas().consume(interpret_cost::EMPTY_MAP)?;
            stack.push(V::Map(RedBlackTreeMap::new()))
        }
        I::EmptyBigMap(kty, vty) => {
            ctx.gas().consume(interpret_cost::EMPTY_BIG_MAP)?;
            stack.push(V::BigMap(BigMap::empty(kty.clone(), vty.clone())))
        }
        I::Mem(overload) => match overload {
            overloads::Mem::Set => {
                let key_rc = pop_rc!();
                pop_ref!(set, Set);
                ctx.gas()
                    .consume(interpret_cost::set_mem(&key_rc, set.size())?)?;
                let result = set.contains(&*key_rc);
                stack.push(V::Bool(result));
            }
            overloads::Mem::Map => {
                let key_rc = pop_rc!();
                pop_ref!(map, Map);
                ctx.gas()
                    .consume(interpret_cost::map_mem(&key_rc, map.size())?)?;
                let result = map.contains_key(&*key_rc);
                stack.push(V::Bool(result));
            }
            overloads::Mem::BigMap => {
                let key_rc = pop_rc!();
                pop_ref!(map, BigMap);
                let len = map.len_for_gas();
                // Charged with the map costs, as the protocol deliberately
                // does: the Big_map models include storage carbonations that
                // Tezos X charges separately at the kernel boundary, and the
                // overlay compares real keys (hashing only happens
                // kernel-side).
                ctx.gas().consume(interpret_cost::map_mem(&key_rc, len)?)?;
                let result = map.mem(&key_rc, *ctx.lazy_storage())?;
                stack.push(V::Bool(result));
            }
        },
        I::Get(overload) => match overload {
            overloads::Get::Map => {
                let key_rc = pop_rc!();
                pop_ref!(map, Map);
                ctx.gas()
                    .consume(interpret_cost::map_get(&key_rc, map.size())?)?;
                let result = map.get(&*key_rc);
                stack.push(V::new_option_rc(result.cloned()));
            }
            overloads::Get::BigMap => {
                let key_rc = pop_rc!();
                pop_ref!(map, BigMap);
                let len = map.len_for_gas();
                // the protocol deliberately uses map costs for the overlay
                ctx.gas().consume(interpret_cost::map_get(&key_rc, len)?)?;
                let result = map.get(arena, &key_rc, *ctx.lazy_storage())?;
                stack.push(V::new_option_rc(result));
            }
        },
        I::GetN(n) => {
            ctx.gas().consume(interpret_cost::get_n(*n as usize)?)?;
            let comb_rc = pop_rc!();
            let field = get_nth_field_rc(*n, &comb_rc)?;
            stack.push(field);
        }
        I::Update(overload) => match overload {
            overloads::Update::Set => {
                let key_rc = pop_rc!();
                let new_present = pop!(V::Bool);
                let set = top_mut!(V::Set);
                ctx.gas()
                    .consume(interpret_cost::set_update(&key_rc, set.size())?)?;
                if new_present {
                    set.insert_mut(key_rc);
                } else {
                    set.remove_mut(&*key_rc);
                }
            }
            overloads::Update::Map => {
                let key_rc = pop_rc!();
                let opt_new_val = pop!(V::Option);
                let map = top_mut!(V::Map);
                ctx.gas()
                    .consume(interpret_cost::map_update(&key_rc, map.size())?)?;
                match opt_new_val {
                    None => {
                        map.remove_mut(&*key_rc);
                    }
                    Some(val) => {
                        map.insert_mut(key_rc, val);
                    }
                }
            }
            overloads::Update::BigMap => {
                let key = pop_rc!();
                let opt_new_val = pop!(V::Option);
                let map = top_mut!(V::BigMap);
                let len = map.len_for_gas();
                // the protocol deliberately uses map costs for the overlay
                ctx.gas().consume(interpret_cost::map_update(&key, len)?)?;
                map.update(key, opt_new_val);
            }
        },
        I::GetAndUpdate(overload) => match overload {
            overloads::GetAndUpdate::Map => {
                let key_rc = pop_rc!();
                let opt_new_val = pop!(V::Option);
                let map = top_mut!(V::Map);
                ctx.gas()
                    .consume(interpret_cost::map_get_and_update(&key_rc, map.size())?)?;
                let opt_old_val = map.get(&*key_rc).cloned();
                match opt_new_val {
                    None => {
                        map.remove_mut(&*key_rc);
                    }
                    Some(val) => {
                        map.insert_mut(key_rc, val);
                    }
                }
                stack.push(V::new_option_rc(opt_old_val));
            }
            overloads::GetAndUpdate::BigMap => {
                let key = pop_rc!();
                let opt_new_val = pop!(V::Option);
                let map = top_mut!(V::BigMap);
                let len = map.len_for_gas();
                // the protocol deliberately uses map costs for the overlay
                ctx.gas()
                    .consume(interpret_cost::map_get_and_update(&key, len)?)?;
                let opt_old_val = map.get(arena, &key, *ctx.lazy_storage())?;
                map.update(key, opt_new_val);
                stack.push(V::new_option_rc(opt_old_val));
            }
        },
        I::Size(overload) => {
            macro_rules! run_size {
                ($ctor:tt, $gas:ident, $len:ident) => {{
                    pop_ref!(e, $ctor);
                    ctx.gas().consume(interpret_cost::$gas)?;
                    let res = e.$len();
                    stack.push(V::Nat(res.into()));
                }};
            }
            match overload {
                overloads::Size::String => run_size!(String, SIZE_STRING, len),
                overloads::Size::Bytes => run_size!(Bytes, SIZE_BYTES, len),
                overloads::Size::List => run_size!(List, SIZE_LIST, len),
                overloads::Size::Set => run_size!(Set, SIZE_SET, size),
                overloads::Size::Map => run_size!(Map, SIZE_MAP, size),
            }
        }
        I::UpdateN(n) => {
            ctx.gas().consume(interpret_cost::update_n(*n as usize)?)?;
            let new_val = pop_rc!();
            let slot = get_nth_field_slot_mut(*n, stack.get_mut(0)?)?;
            *slot = new_val;
        }
        I::ChainId => {
            ctx.gas().consume(interpret_cost::CHAIN_ID)?;
            stack.push(V::ChainId(ctx.chain_id()));
        }
        I::ISelf(entrypoint) => {
            ctx.gas().consume(interpret_cost::SELF)?;
            stack.push(V::Contract(Address {
                hash: ctx.self_address(),
                entrypoint: entrypoint.clone(),
            }));
        }
        I::Pack => {
            ctx.gas().consume(interpret_cost::PACK)?;
            // `pop_rc!` + borrowed unparse: read the value through its shared
            // `Rc` instead of deep-copying it, charging gas before cloning any
            // leaf so an oversized value runs out of gas rather than out of heap.
            let v = pop_rc!();
            let mich = v.clone_into_micheline_optimized_legacy(
                arena,
                ctx.gas(),
                Some(TypeProperty::Packable),
            )?;
            let encoded = mich.encode_for_pack()??;
            stack.push(V::Bytes(encoded));
        }
        I::Unpack(ty) => {
            pop_ref!(bytes, Bytes);
            ctx.gas()
                .consume(interpret_cost::unpack(bytes.as_slice())?)?;
            let mut try_unpack = || -> Option<TypedValue> {
                let mich = Micheline::decode_packed(arena, bytes, ctx.gas())
                    .ok()?
                    .ok()?;
                // UNPACK must not accept forged lazy-storage ids (mirrors L1's
                // `allow_forged:false`); big_maps are not packable anyway.
                crate::interpreter::typecheck_value(
                    &mich,
                    ctx,
                    ty,
                    AllowForgedLazyStorageId::No,
                )
                .ok()
            };
            let result = try_unpack();
            // L1 charges Interp_costs.unpack_failed (minus the 0x05 tag) when a
            // packed payload fails to decode or typecheck
            // (script_interpreter_defs.ml `unpack`).
            if result.is_none() && bytes.first() == Some(&0x05) {
                ctx.gas()
                    .consume(interpret_cost::unpack_failed(bytes.len() - 1)?)?;
            }
            stack.push(V::new_option(result));
        }
        I::CheckSignature => {
            let key = pop!(V::Key);
            let sig = pop!(V::Signature);
            pop_ref!(msg, Bytes);
            crate::typechecker::ensure_slh_dsa(
                ctx,
                matches!(key, tezos_crypto_rs::public_key::PublicKey::SlhDsa(_))
                    || matches!(sig, Signature::SlhDsa(_)),
            )?;
            ctx.gas()
                .consume(interpret_cost::check_signature(&key, msg)?)?;
            stack.push(V::Bool(key.verify_signature(&sig, msg).unwrap_or(false)));
        }
        I::TransferTokens => {
            // Forwarded into the operation as-is: `pop_rc!` keeps the
            // parameter shared instead of `unwrap_or_clone`-ing a still-`DUP`ed
            // value into a full copy (L2-1831).
            let param = pop_rc!();
            let mutez_amount = pop!(V::Mutez);
            let contract_address = pop!(V::Contract);
            let counter = fresh_operation_counter(ctx)?;
            ctx.gas().consume(interpret_cost::TRANSFER_TOKENS)?;
            stack.push(V::new_operation(
                Operation::TransferTokens(TransferTokens {
                    param,
                    amount: mutez_amount,
                    destination_address: contract_address,
                }),
                counter,
            ));
        }
        I::SetDelegate => {
            let opt_keyhash = pop!(V::Option)
                .map(|kh| match &mut kh.unwrap_or_clone() {
                    V::KeyHash(k) => Ok(k.take_out()),
                    _ => Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatch {
                            expected: "V::KeyHash",
                        },
                    )),
                })
                .transpose()?;
            let counter = fresh_operation_counter(ctx)?;
            ctx.gas().consume(interpret_cost::SET_DELEGATE)?;
            stack.push(V::new_operation(
                Operation::SetDelegate(SetDelegate(opt_keyhash)),
                counter,
            ))
        }
        I::Address => {
            ctx.gas().consume(interpret_cost::ADDRESS)?;
            let address = pop!(V::Contract);
            stack.push(V::Address(address));
        }
        I::Slice(overload) => {
            fn validate_bounds(
                offset: BigUint,
                length: BigUint,
                actual_length: usize,
            ) -> Option<std::ops::Range<usize>> {
                // If `offset` or `offset + length` are greater than `usize::MAX`, `SLICE` will return `None`.
                // But in reality, slicing a string of length greater than `usize::MAX` would
                // exhaust the gas before execution gets here.
                let start: usize = offset.try_into().ok()?;
                let end: usize = start.checked_add(length.try_into().ok()?)?;

                // `str::get` performs bounds checks, but Michelson's bounds checks
                // are stricter than rust's.
                // E.g. rust allows `String::from("").get(0..0)`, but michelson doesn't.
                // For that reason, we have to perform this additional check here.
                if start >= actual_length {
                    None
                } else {
                    Some(start..end)
                }
            }

            let offset = pop!(V::Nat);
            let length = pop!(V::Nat);
            let result = match overload {
                overloads::Slice::String => {
                    pop_ref!(str, String);
                    ctx.gas()
                        .consume(interpret_cost::slice_string(str.len())?)?;
                    validate_bounds(offset, length, str.len())
                        .and_then(|range| str.get(range))
                        .map(|str| V::String(str.to_string()))
                }
                overloads::Slice::Bytes => {
                    pop_ref!(bytes, Bytes);
                    ctx.gas()
                        .consume(interpret_cost::slice_bytes(bytes.len())?)?;
                    validate_bounds(offset, length, bytes.len())
                        .and_then(|range| bytes.get(range))
                        .map(|bytes| V::Bytes(bytes.to_owned()))
                }
            };
            stack.push(V::new_option(result));
        }
        I::Left => {
            ctx.gas().consume(interpret_cost::LEFT)?;
            let left = pop_rc!();
            stack.push(V::new_or_rc(Or::Left(left)));
        }
        I::Right => {
            ctx.gas().consume(interpret_cost::RIGHT)?;
            let right = pop_rc!();
            stack.push(V::new_or_rc(Or::Right(right)));
        }
        I::Lambda(lam) => {
            ctx.gas().consume(interpret_cost::LAMBDA)?;
            stack.push(V::Lambda(Closure::Lambda(lam.clone())));
        }
        I::Apply { arg_ty } => {
            // Keep the stack's Rc rather than unwrapping it. If the capture
            // was DUP'd, `pop!` would clone a large Bytes/String/Int payload
            // before any size-dependent gas had been charged.
            let arg_val = pop_rc!();
            let closure = pop!(V::Lambda);
            ctx.gas().consume(interpret_cost::APPLY)?;
            // Cache exactly the type and value unparse cost. Each is measured
            // around its own call and the two are summed, so the cached cost is
            // tied to the constructors' gas model (recalibrating it stays in
            // sync) and an unrelated charge inserted between these calls cannot
            // inflate it. The cost avoids a second uncharged Micheline
            // traversal merely to recompute it.
            let before_ty = ctx.gas().milligas().ok_or(OutOfGas)?;
            let arg_ty_micheline =
                arg_ty.into_micheline_optimized_legacy(arena, ctx.gas())?;
            let ty_cost = before_ty - ctx.gas().milligas().ok_or(OutOfGas)?;
            // Retain the typed capture for EXEC while unparsing it by
            // reference. The borrowed unparser walks containers in place and
            // charges size-dependent leaves before cloning them into the
            // cache.
            let before_val = ctx.gas().milligas().ok_or(OutOfGas)?;
            let arg_val_micheline = arg_val.clone_into_micheline_optimized_legacy(
                arena,
                ctx.gas(),
                Some(TypeProperty::Pushable),
            )?;
            let val_cost = before_val - ctx.gas().milligas().ok_or(OutOfGas)?;
            let cached_unparse_cost =
                ty_cost.checked_add(val_cost).ok_or(CostOverflow)?;
            stack.push(V::Lambda(Closure::Apply {
                capture: Rc::new(AppliedCapture::new(
                    arg_ty.clone(),
                    arg_val,
                    arg_ty_micheline,
                    arg_val_micheline,
                    cached_unparse_cost,
                )),
                closure: Rc::new(closure),
            }))
        }
        I::HashKey => {
            ctx.gas().consume(interpret_cost::HASH_KEY)?;
            let key = pop!(V::Key);
            stack.push(TypedValue::KeyHash(key.pk_hash()))
        }
        I::Ticket(content_type) => {
            let content = pop!();
            let amount = pop!(V::Nat);
            ctx.gas().consume(interpret_cost::TICKET)?;
            if amount.is_zero() {
                // If the amount is zero, then we push a None value
                // as per the specified instruction behavior.
                stack.push(V::new_option(None));
            } else {
                let ticket = Ticket {
                    ticketer: ctx.self_address(),
                    content_type: content_type.clone(),
                    content,
                    amount,
                };
                stack.push(V::new_option(Some(V::new_ticket(ticket))));
            }
        }
        I::ReadTicket => {
            ctx.gas().consume(interpret_cost::READ_TICKET)?;
            let top = stack.get(0)?.as_ref();
            let ticket = match top {
                V::Ticket(t) => t,
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatchOnTop {
                            expected: "V::Ticket",
                        },
                    ))
                }
            };
            stack.push(unwrap_ticket(ticket.as_ref().clone()));
        }
        I::SplitTicket => {
            let ticket = *pop!(V::Ticket);
            pop!(V::Pair, amount_left, amount_right);
            let amount_left = match &mut amount_left.unwrap_or_clone() {
                V::Nat(n) => std::mem::take(n),
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatch { expected: "V::Nat" },
                    ))
                }
            };
            let amount_right = match &mut amount_right.unwrap_or_clone() {
                V::Nat(n) => std::mem::take(n),
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatch { expected: "V::Nat" },
                    ))
                }
            };

            ctx.gas()
                .consume(interpret_cost::split_ticket(&amount_left, &amount_right)?)?;
            if amount_left.clone() + amount_right.clone() == ticket.amount
                && amount_left.gt(&BigUint::zero())
                && amount_right.gt(&BigUint::zero())
            {
                stack.push(V::new_option(Some(V::new_pair(
                    V::new_ticket(Ticket {
                        amount: amount_left,
                        ..ticket.clone()
                    }),
                    V::new_ticket(Ticket {
                        amount: amount_right,
                        ..ticket
                    }),
                ))));
            } else {
                stack.push(V::new_option(None));
            }
        }
        I::JoinTickets => {
            pop!(V::Pair, ticket_left, ticket_right);
            let mut ticket_left = match &mut ticket_left.unwrap_or_clone() {
                V::Ticket(t) => std::mem::take(t),
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatch {
                            expected: "V::Ticket",
                        },
                    ))
                }
            };
            let ticket_right = match &mut ticket_right.unwrap_or_clone() {
                V::Ticket(t) => std::mem::take(t),
                _ => {
                    return Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatch {
                            expected: "V::Ticket",
                        },
                    ))
                }
            };
            ctx.gas()
                .consume(interpret_cost::join_tickets(&ticket_left, &ticket_right)?)?;
            if ticket_left.content == ticket_right.content
                && ticket_left.ticketer == ticket_right.ticketer
            {
                ticket_left.amount += ticket_right.amount;
                stack.push(V::new_option(Some(TypedValue::Ticket(ticket_left))));
            } else {
                stack.push(V::new_option(None));
            }
        }
        I::Blake2b => {
            pop_ref!(msg, Bytes);
            ctx.gas().consume(interpret_cost::blake2b(msg)?)?;
            stack.push(V::Bytes(blake2b_256(msg).to_vec()));
        }
        I::Keccak => {
            pop_ref!(msg, Bytes);
            ctx.gas().consume(interpret_cost::keccak(msg)?)?;
            stack.push(V::Bytes(keccak256(msg).to_vec()));
        }
        I::Sha256 => {
            pop_ref!(msg, Bytes);
            ctx.gas().consume(interpret_cost::sha256(msg)?)?;
            stack.push(V::Bytes(sha256(msg).to_vec()));
        }
        I::Sha3 => {
            pop_ref!(msg, Bytes);
            ctx.gas().consume(interpret_cost::sha3(msg)?)?;
            stack.push(V::Bytes(sha3_256(msg).to_vec()));
        }
        I::Sha512 => {
            pop_ref!(msg, Bytes);
            ctx.gas().consume(interpret_cost::sha512(msg)?)?;
            stack.push(V::Bytes(sha512(msg).to_vec()));
        }
        I::Balance => {
            ctx.gas().consume(interpret_cost::BALANCE)?;
            stack.push(V::Mutez(ctx.balance()));
        }
        I::Contract(typ, ep) => {
            ctx.gas().consume(interpret_cost::CONTRACT)?;
            let address = pop!(V::Address);
            stack.push(TypedValue::new_option(
                typecheck_contract_address(ctx, address, ep.clone(), typ)
                    .ok()
                    .map(TypedValue::Contract),
            ));
        }
        I::Level => {
            ctx.gas().consume(interpret_cost::LEVEL)?;
            stack.push(TypedValue::Nat(ctx.level()));
        }
        I::MinBlockTime => {
            ctx.gas().consume(interpret_cost::MIN_BLOCK_TIME)?;
            stack.push(TypedValue::Nat(ctx.min_block_time()));
        }
        I::SelfAddress => {
            ctx.gas().consume(interpret_cost::SELF_ADDRESS)?;
            stack.push(TypedValue::Address(Address {
                hash: ctx.self_address(),
                entrypoint: Entrypoint::default(),
            }));
        }
        I::Sender => {
            ctx.gas().consume(interpret_cost::SENDER)?;
            stack.push(TypedValue::Address(Address {
                hash: ctx.sender(),
                entrypoint: Entrypoint::default(),
            }));
        }
        I::Source => {
            ctx.gas().consume(interpret_cost::SOURCE)?;
            stack.push(TypedValue::Address(Address {
                hash: ctx.source().into(),
                entrypoint: Entrypoint::default(),
            }));
        }
        I::Now => {
            ctx.gas().consume(interpret_cost::NOW)?;
            stack.push(TypedValue::Timestamp(ctx.now()));
        }
        I::ImplicitAccount => {
            ctx.gas().consume(interpret_cost::IMPLICIT_ACCOUNT)?;
            let keyhash = pop!(V::KeyHash);
            if !implicit_account_allowed(&keyhash) {
                return Err(InterpretError::ForbiddenImplicitAccount(keyhash));
            }
            stack.push(TypedValue::Contract(Address {
                hash: AddressHash::Implicit(keyhash),
                entrypoint: Entrypoint::default(),
            }));
        }
        I::IsImplicitAccount => {
            ctx.gas().consume(interpret_cost::IS_IMPLICIT_ACCOUNT)?;
            let addr = pop!(V::Address);
            stack.push(TypedValue::new_option(match addr.hash {
                AddressHash::Implicit(keyhash) => Some(TypedValue::KeyHash(keyhash)),
                _ => None,
            }));
        }
        I::IndexAddress => {
            ctx.gas().consume(interpret_cost::INDEX_ADDRESS)?;
            let addr = pop!(V::Address);
            let index = ctx.index_address(&addr.hash)?;
            stack.push(TypedValue::Nat(index));
        }
        I::GetAddressIndex => {
            ctx.gas().consume(interpret_cost::GET_ADDRESS_INDEX)?;
            let addr = pop!(V::Address);
            let result = ctx.get_address_index(&addr.hash)?;
            stack.push(TypedValue::new_option(result.map(TypedValue::Nat)));
        }
        I::VotingPower => {
            ctx.gas().consume(interpret_cost::VOTING_POWER)?;
            let keyhash = pop!(V::KeyHash);
            stack.push(TypedValue::Nat(ctx.voting_power(&keyhash)))
        }
        I::TotalVotingPower => {
            ctx.gas().consume(interpret_cost::TOTAL_VOTING_POWER)?;
            stack.push(TypedValue::Nat(ctx.total_voting_power()))
        }
        I::Emit { tag, arg_ty } => {
            let counter = fresh_operation_counter(ctx)?;
            let emit_val = pop_rc!();
            ctx.gas().consume(interpret_cost::EMIT)?;
            stack.push(TypedValue::new_operation(
                Operation::Emit(Emit {
                    tag: tag.clone(),
                    value: emit_val,
                    arg_ty: arg_ty.clone(),
                }),
                counter,
            ))
        }
        #[cfg(feature = "bls")]
        I::PairingCheck => {
            pop_ref!(list, List);
            ctx.gas()
                .consume(interpret_cost::pairing_check(list.len())?)?;
            let pairs: Vec<(&bls::G1, &bls::G2)> = list
                .iter()
                .map(|elt| -> Result<_, InterpretError> {
                    let (g1, g2) = match elt.as_ref() {
                        V::Pair(g1, g2) => (g1, g2),
                        _ => {
                            return Err(InterpretError::InternalError(
                                InterpretInvariant::TypeMismatch {
                                    expected: "V::Pair(V::Bls12381G1, V::Bls12381G2)",
                                },
                            ))
                        }
                    };
                    let g1 = match g1.as_ref() {
                        V::Bls12381G1(g) => g.as_ref(),
                        _ => {
                            return Err(InterpretError::InternalError(
                                InterpretInvariant::TypeMismatch {
                                    expected: "V::Bls12381G1",
                                },
                            ))
                        }
                    };
                    let g2 = match g2.as_ref() {
                        V::Bls12381G2(g) => g.as_ref(),
                        _ => {
                            return Err(InterpretError::InternalError(
                                InterpretInvariant::TypeMismatch {
                                    expected: "V::Bls12381G2",
                                },
                            ))
                        }
                    };
                    Ok((g1, g2))
                })
                .collect::<Result<_, _>>()?;
            let res = bls::pairing::pairing_check(pairs);
            stack.push(V::Bool(res));
        }
        I::CreateContract(cs, micheline) => {
            ctx.gas().consume(interpret_cost::CREATE_CONTRACT)?;
            let counter = fresh_operation_counter(ctx)?;
            let opt_keyhash = pop!(V::Option)
                .map(|keyhash| match &mut keyhash.unwrap_or_clone() {
                    V::KeyHash(k) => Ok(k.take_out()),
                    _ => Err(InterpretError::InternalError(
                        InterpretInvariant::TypeMismatch {
                            expected: "V::KeyHash",
                        },
                    )),
                })
                .transpose()?;
            let amount = pop!(V::Mutez);
            let storage = pop_rc!();
            let origination_counter = ctx.origination_counter();
            let address =
                compute_contract_address(ctx.operation_group_hash(), origination_counter);
            stack.push(TypedValue::Address(Address {
                hash: AddressHash::Kt1(address.clone()),
                entrypoint: Entrypoint::default(),
            }));
            stack.push(TypedValue::new_operation(
                Operation::CreateContract(CreateContract {
                    delegate: opt_keyhash,
                    amount,
                    storage,
                    code: cs.clone(), // This clone is cheap since it is an Rc.
                    micheline_code: micheline,
                    address,
                }),
                counter,
            ))
        }
    }
    Ok(())
}

/// Computes the contract address based on the operation group hash and an origination index.
///
/// # Arguments
///
/// * `operation_group_hash` - A 32-byte array representing the hash of the operation group.
/// * `o_index` - A 32-bit unsigned integer representing the origination index.
///
/// # Returns
///
/// Returns a `ContractKt1Hash` struct containing the computed contract address.
pub fn compute_contract_address(
    operation_group_hash: &OperationHash,
    o_index: u32,
) -> ContractKt1Hash {
    let mut input: [u8; 36] = [0; 36];
    input[..32].copy_from_slice(operation_group_hash.as_ref());
    // append bytes representing o_index
    input[32..36].copy_from_slice(&o_index.to_be_bytes());
    ContractKt1Hash::from(digest_160(&input))
}

fn get_nth_field_slot_mut<'a, 'b>(
    mut m: u16,
    mut slot: &'a mut RcTypedValue<'b>,
) -> Result<&'a mut RcTypedValue<'b>, InterpretError> {
    use TypedValue as V;
    loop {
        if m == 0 {
            return Ok(slot);
        }
        match slot.make_mut() {
            V::Pair(l, r) => {
                if m == 1 {
                    return Ok(l);
                }
                slot = r;
                m -= 2;
            }
            _ => {
                return Err(InterpretError::InternalError(
                    InterpretInvariant::TypeMismatch {
                        expected: "V::Pair",
                    },
                ))
            }
        }
    }
}

/// Walk the comb by reference (no `Rc::make_mut`) and return the `Rc`
/// of the nth field. Refcount-only operation: extracting a field from a
/// shared comb no longer deep-clones the whole pair tree.
///
/// The Michelson `GET n` indexing on a right-nested pair tree
/// `Pair(f0, Pair(f1, Pair(f2, ...)))` is:
///   - even `n`: the suffix subtree starting at depth `n/2`
///     (`n=0` is the whole comb, `n=2` is `Pair(f1, ...)`, etc.)
///   - odd  `n`: the field at depth `(n-1)/2`
///     (`n=1` is `f0`, `n=3` is `f1`, etc.)
///
/// Descending into the right child consumes two indices at once: the
/// "suffix at this level" (even) and the "field at this level" (odd),
/// hence `m -= 2`.
fn get_nth_field_rc<'b>(
    mut m: u16,
    mut val: &RcTypedValue<'b>,
) -> Result<RcTypedValue<'b>, InterpretError> {
    use TypedValue as V;
    loop {
        match (m, &**val) {
            (0, _) => return Ok(val.clone()),
            (1, V::Pair(l, _)) => return Ok(l.clone()),
            (_, V::Pair(_, r)) => {
                val = r;
                m -= 2;
            }
            _ => {
                return Err(InterpretError::InternalError(
                    InterpretInvariant::TypeMismatch {
                        expected: "V::Pair",
                    },
                ))
            }
        }
    }
}

#[cfg(test)]
mod interpreter_tests {
    use std::collections::HashMap;
    use std::rc::Rc;

    use super::*;
    use super::{Lambda, Or};
    use crate::ast::big_map::{InMemoryLazyStorage, LazyStorage, LazyStorageBulkUpdate};
    use crate::ast::michelson_address as addr;
    use crate::ast::or::Or::Left;
    #[cfg(feature = "bls")]
    use crate::bls;
    use crate::context::{Ctx, TypecheckingCtx};
    use crate::gas::Gas;
    use chrono::DateTime;
    use num_bigint::BigUint;
    use tezos_crypto_rs::hash::{Ed25519Signature, HashTrait, PublicKeyEd25519};
    use tezos_crypto_rs::public_key::PublicKey;
    use tezos_data_encoding::nom::NomReader;
    use Instruction::*;
    use Option::None;
    use TypedValue as V;

    #[track_caller]
    fn mk_0x(hex: &str) -> TypedValue<'_> {
        V::Bytes(hex::decode(hex).unwrap_or_else(|e| panic!("Invalid hex: {e}")))
    }

    fn interpret<'a>(
        ast: &[Instruction<'a>],
        ctx: &mut impl CtxTrait<'a>,
        stack: &mut IStack<'a>,
    ) -> Result<(), InterpretError> {
        let temp = Box::leak(Box::default());
        super::interpret(ast, ctx, temp, stack)
    }

    fn interpret_one<'a>(
        i: &Instruction<'a>,
        ctx: &mut impl CtxTrait<'a>,
        stack: &mut IStack<'a>,
    ) -> Result<(), InterpretError> {
        let temp = Box::leak(Box::default());
        super::interpret_one(i, ctx, temp, stack)
    }

    fn rc_set<'a, I>(values: I) -> RedBlackTreeSet<RcTypedValue<'a>>
    where
        I: IntoIterator<Item = TypedValue<'a>>,
    {
        values.into_iter().map(RcTypedValue::new).collect()
    }

    fn rc_map<'a, I>(values: I) -> RedBlackTreeMap<RcTypedValue<'a>, RcTypedValue<'a>>
    where
        I: IntoIterator<Item = (TypedValue<'a>, TypedValue<'a>)>,
    {
        values
            .into_iter()
            .map(|(key, value)| (RcTypedValue::new(key), RcTypedValue::new(value)))
            .collect()
    }

    // Global allocator, used in tests only, that counts bytes requested on the
    // current thread, so a measurement is not polluted by other tests running in
    // parallel. The counter is a const-initialised thread-local: the allocation
    // hook then neither allocates nor registers a destructor, so it is safe to
    // run from inside the allocator itself.
    use std::alloc::{GlobalAlloc, Layout, System};
    use std::cell::Cell;

    thread_local! {
        static THREAD_ALLOCATED: Cell<u64> = const { Cell::new(0) };
    }

    struct CountingAllocator;

    unsafe impl GlobalAlloc for CountingAllocator {
        unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
            THREAD_ALLOCATED.with(|b| b.set(b.get().wrapping_add(layout.size() as u64)));
            System.alloc(layout)
        }

        unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
            System.dealloc(ptr, layout)
        }

        unsafe fn realloc(
            &self,
            ptr: *mut u8,
            layout: Layout,
            new_size: usize,
        ) -> *mut u8 {
            if new_size > layout.size() {
                THREAD_ALLOCATED.with(|b| {
                    b.set(b.get().wrapping_add((new_size - layout.size()) as u64))
                });
            }
            System.realloc(ptr, layout, new_size)
        }
    }

    #[global_allocator]
    static GLOBAL_COUNTING_ALLOCATOR: CountingAllocator = CountingAllocator;

    fn thread_allocated_bytes() -> u64 {
        THREAD_ALLOCATED.with(|b| b.get())
    }

    // UPDATE charges gas logarithmic in the set size, so the memory it
    // allocates must be logarithmic too. A DUP shares the operand, forcing
    // UPDATE down the copy-on-write path: a persistent set copies one
    // root-to-leaf path while a `BTreeSet` clones every node. The test fails
    // on the cloning implementation, passes on the structurally shared one.
    #[test]
    fn dup_and_modify_allocates_in_line_with_charged_gas() {
        // (bytes allocated, milligas charged) for DUP; PUSH true; PUSH 0;
        // UPDATE run on a set of n ints built beforehand. The DUP leaves the
        // set shared, so the UPDATE exercises the copy-on-write path.
        fn measure(n: i64) -> (u64, u32) {
            let set = V::Set(rc_set((0..n).map(V::int)));
            let mut stack = stk![set];
            let mut ctx = Ctx::default();
            // Build the program and its pushed literals before measuring, so
            // only the interpretation itself is counted.
            let prog = [
                Dup(None),
                Push(RcTypedValue::new(V::Bool(true))),
                Push(RcTypedValue::new(V::int(0))),
                Update(overloads::Update::Set),
            ];
            let gas_before = ctx.gas().milligas().unwrap();
            let bytes_before = thread_allocated_bytes();
            interpret(&prog, &mut ctx, &mut stack).unwrap();
            let bytes = thread_allocated_bytes() - bytes_before;
            let gas = gas_before - ctx.gas().milligas().unwrap();
            (bytes, gas)
        }

        const SMALL: i64 = 64;
        const LARGE: i64 = 65536;

        let (mem_small, gas_small) = measure(SMALL);
        let (mem_large, gas_large) = measure(LARGE);

        // The copy-on-write path allocates one node per tree level, and a
        // red-black tree of n elements has height at most 2*log2(n+1). So the
        // memory ratio is bounded by twice the depth ratio; the per-call
        // overhead, common to every impl, only shrinks it and keeps the bound
        // safe. A linear clone scales with n and exceeds this by far.
        let depth_small = (SMALL as u64 + 1).ilog2() as u64;
        let depth_large = (LARGE as u64 + 1).ilog2() as u64;
        let max_mem_large = mem_small * 2 * depth_large / depth_small;
        assert!(
            mem_large <= max_mem_large,
            "DUP+UPDATE on a shared set allocated {mem_large} bytes for {LARGE} elements \
             (gas {gas_large} milligas), above the {max_mem_large} byte bound scaled from \
             {mem_small} bytes for {SMALL} (gas {gas_small}) by twice the log2 depth ratio \
             {depth_large}/{depth_small}: memory grows like n, not log n, so the shared \
             operand is deep-cloned instead of structurally shared.",
        );
    }

    /// L2-1837: `FAILWITH` on a shared value must not allocate more than it
    /// pays for. A `DUP` leaves the operand shared (refcount 2); pre-fix
    /// `FAILWITH` popped with `pop!` -> `unwrap_or_clone`, deep-cloning the
    /// whole `~SIZE`-byte value into a second allocation for free — enough
    /// coexisting copies exceed the 4 GiB wasm heap and trap the kernel.
    /// `FAILWITH` now unparses and encodes the value into the error payload,
    /// which copies the leaf, but charges gas for each byte before copying
    /// it. So the allocation stays bounded by the charged gas.
    #[test]
    fn failwith_shared_value_allocates_in_line_with_charged_gas() {
        // 1 MiB leaf value: its unparsing and encoding cost well under the
        // default gas limit.
        const SIZE: usize = 1024 * 1024;
        let mut stack = stk![V::Bytes(vec![0u8; SIZE])];
        let mut ctx = Ctx::default();
        // DUP shares the operand; FAILWITH then unparses and encodes the
        // (still shared) value into the error. Built before measuring so only
        // interpretation is counted.
        let prog = [Dup(None), Failwith(Type::Bytes)];
        let gas_before = ctx.gas().milligas().unwrap();
        let bytes_before = thread_allocated_bytes();
        let outcome = interpret(&prog, &mut ctx, &mut stack);
        let allocated = thread_allocated_bytes() - bytes_before;
        let charged = u64::from(gas_before - ctx.gas().milligas().unwrap());
        assert!(matches!(outcome, Err(InterpretError::FailedWith { .. })));
        // Fixed allocations of the run (frames, payload node), independent
        // of `SIZE`.
        const OVERHEAD: u64 = 16 * 1024;
        // Unparsing and encoding each charge 10 mg per byte and copy the
        // byte once, so a byte is allocated per 10 mg charged. An extra
        // uncharged deep copy adds `SIZE` bytes and fails the bound.
        let bound = charged / 10 + OVERHEAD;
        assert!(
            allocated <= bound,
            "FAILWITH on a shared {SIZE}-byte value allocated {allocated} bytes \
             for {charged} milligas (bound {bound}): the operand was copied more \
             than its charged unparsing and encoding pay for.",
        );
        // Keep both alive until after the measurement, then drop explicitly.
        drop(outcome);
        drop(stack);
    }

    fn unparse_type_cost(ty: &Type) -> u32 {
        let arena = Arena::new();
        let mut gas = Gas::default();
        ty.into_micheline_optimized_legacy(&arena, &mut gas)
            .unwrap();
        Gas::default().milligas().unwrap() - gas.milligas().unwrap()
    }

    fn unparse_value_cost(value: TypedValue) -> u32 {
        let arena = Arena::new();
        let mut gas = Gas::default();
        value
            .into_micheline_optimized_legacy(&arena, &mut gas)
            .unwrap();
        Gas::default().milligas().unwrap() - gas.milligas().unwrap()
    }

    fn apply_gas_for_capture(arg_ty: Type, arg_val: TypedValue) -> u32 {
        let lam = Closure::Lambda(Lambda::Lambda {
            micheline_code: Micheline::Seq(&[]),
            code: vec![Drop(None), Unit].into(),
        });
        let mut stack = stk![TypedValue::Lambda(lam), arg_val];
        let mut ctx = Ctx::default();
        let start_milligas = ctx.gas().milligas().unwrap();
        interpret_one(&Apply { arg_ty }, &mut ctx, &mut stack).unwrap();
        start_milligas - ctx.gas().milligas().unwrap()
    }

    fn lambda_capture(depth: usize) -> TypedValue<'static> {
        let arena: &'static Arena<Micheline<'static>> = Box::leak(Box::default());
        let mut micheline_code = Micheline::Seq(&[]);
        for _ in 0..depth {
            micheline_code =
                Micheline::Seq(std::slice::from_ref(arena.alloc(micheline_code)));
        }
        V::Lambda(Closure::Lambda(Lambda::Lambda {
            micheline_code,
            code: Vec::new().into(),
        }))
    }

    #[track_caller]
    fn assert_cached_apply<'a>(
        stack: &crate::stack::IStack<'a>,
        expected_arg_ty: &Type,
        expected_arg_val: &TypedValue<'a>,
        expected_closure: &Closure<'a>,
    ) {
        match stack.get(0).unwrap().as_ref() {
            TypedValue::Lambda(Closure::Apply { capture, closure }) => {
                assert_eq!(capture.arg_ty(), expected_arg_ty);
                assert_eq!(capture.arg_val().as_ref(), expected_arg_val);
                assert_eq!(closure.as_ref(), expected_closure);
            }
            value => panic!("expected applied closure, got {value:?}"),
        }
    }

    #[test]
    fn test_add() {
        let mut stack = stk![V::nat(10), V::nat(20)];
        let expected_stack = stk![V::nat(30)];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Add(overloads::Add::NatNat), &mut ctx, &mut stack).is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    /// Regression (gas parity): `ContractScript::interpret` runs
    /// `self.code.interpret(..)` and `self.code` is always a `Seq`. The
    /// public `Instruction::interpret` unwraps a top-level `Seq` before
    /// handing it to the iterative driver, so a contract's outer block
    /// charges exactly one `INTERPRET_RET` (L1 `KNil`) — the same as running
    /// the body as a bare block, and the same as the pre-iterative
    /// `interpret_one(Seq) -> interpret(body)`. Without the unwrap the driver
    /// would charge a second `INTERPRET_RET` for a synthetic wrapper block.
    #[test]
    fn top_level_seq_matches_block_gas() {
        let body = vec![Push(RcTypedValue::new(V::int(1))), Drop(None)];

        // Production shape: `Seq(body).interpret(..)`.
        let arena_a: &Arena<Micheline> = Box::leak(Box::default());
        let mut ctx_a = Ctx::default();
        let mut stack_a: IStack = Stack::new();
        Seq(body.clone())
            .interpret(&mut ctx_a, arena_a, &mut stack_a)
            .unwrap();
        let gas_seq =
            Gas::default().milligas().unwrap() - ctx_a.gas().milligas().unwrap();

        // The same instructions run as a single block must cost the same.
        let mut ctx_b = Ctx::default();
        let mut stack_b: IStack = Stack::new();
        interpret(&body, &mut ctx_b, &mut stack_b).unwrap();
        let gas_block =
            Gas::default().milligas().unwrap() - ctx_b.gas().milligas().unwrap();

        assert_eq!(
            gas_seq, gas_block,
            "a top-level Seq must not charge an extra INTERPRET_RET vs the same block"
        );
    }

    /// Regression (error-unwind): when an error fires inside an EXEC/View
    /// sub-computation the driver returns before the pending `AfterExec`
    /// frame can pop the sub-stack, so several `IStack`s remain. `interpret`
    /// must hand the caller back its own (bottom) stack, not an inner
    /// sub-stack. Here an identical FAILWITH leaves the caller's stack
    /// untouched both at top level (a) and when reached from inside EXEC (b).
    #[test]
    fn error_inside_exec_preserves_caller_stack() {
        let marker = V::int(42);

        // (a) Top-level FAILWITH: the caller's bottom stack is preserved.
        let mut top = stk![marker.clone(), V::int(7)];
        let r1 = interpret(&[Failwith(Type::Int)], &mut Ctx::default(), &mut top);
        assert!(matches!(r1, Err(InterpretError::FailedWith { .. })));
        assert_eq!(top, stk![marker.clone()]);

        // (b) Same FAILWITH reached from inside an EXEC sub-computation: the
        // caller's bottom stack (just `marker`, after EXEC consumed the
        // lambda and its argument) is restored, not the inner sub-stack.
        let mut nested = stk![
            marker.clone(),
            V::Lambda(Closure::Lambda(Lambda::Lambda {
                micheline_code: Micheline::Seq(&[]),
                code: vec![Failwith(Type::Int)].into(),
            })),
            V::int(7)
        ];
        let r2 = interpret(&[Exec], &mut Ctx::default(), &mut nested);
        assert!(matches!(r2, Err(InterpretError::FailedWith { .. })));
        assert_eq!(nested, stk![marker]);
    }

    /// L2-1446: a deep runtime-built value (e.g. a `LOOP`/`PAIR`-built comb)
    /// left on a value stack at interpreter teardown must be flattened
    /// iteratively, not recursed through the `RcTypedValue` destructor. This
    /// exercises `drain_value_stack`, which the driver (for EXEC/View
    /// sub-stacks) and `ContractScript::interpret` (for the caller stack) call
    /// on their error paths. Runs on a 1 MiB worker thread matching the kernel
    /// budget; without the iterative drain it overflows.
    #[test]
    fn drain_deep_value_stack_does_not_overflow() {
        const DEPTH: usize = 100_000;
        std::thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                let mut deep = V::int(0);
                for _ in 0..DEPTH {
                    deep = V::new_pair(V::int(0), deep);
                }
                let mut stack = stk![deep];
                drain_value_stack(&mut stack);
                assert!(stack.pop().is_none());
            })
            .unwrap()
            .join()
            .expect("worker thread completes");
    }

    /// Regression for round-2 BLOCKER (shared-Rc evasion of
    /// `drain_value_stack_in_place`): `DUP` of a deep value bumps the Rc
    /// refcount; both copies on the stack see `Rc::get_mut == None`. Pre-
    /// fix the in-place drain skipped both; the last one to drop hit
    /// refcount=1 and recursed through the deep spine -> SIGABRT. Post-
    /// fix the in-place drain has a sentinel-replacement first pass that
    /// breaks aliased Rcs so the second pass can drain the survivor.
    /// Builds the shape directly via shared `Rc::clone` (matches the
    /// runtime shape of `PUSH ; LOOP { PAIR } ; DUP ; PUSH 42 ; FAILWITH`).
    #[test]
    fn dup_deep_value_then_failwith_does_not_overflow_on_drop() {
        const DEPTH: usize = 100_000;
        std::thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                let mut deep = V::int(0);
                for _ in 0..DEPTH {
                    deep = V::new_pair(V::int(0), deep);
                }
                let shared = RcTypedValue::new(deep);
                // Two Rc::clone siblings (refcount=2) plus a shallow marker
                // on top — matches the runtime shape of `PUSH ; LOOP { PAIR }
                // ; DUP ; PUSH 1 ; FAILWITH`. FAILWITH pops the marker, the
                // shared deep value stays on bottom twice.
                let mut stack: IStack = Stack::new();
                stack.push(shared.clone());
                stack.push(shared);
                stack.push(RcTypedValue::new(V::int(42)));
                let outcome =
                    interpret(&[Failwith(Type::Int)], &mut Ctx::default(), &mut stack);
                assert!(matches!(outcome, Err(InterpretError::FailedWith { .. })));
                drop(outcome);
                drop(stack);
            })
            .unwrap()
            .join()
            .expect("worker thread completes");
    }

    /// Regression (L2-1705 / F-1566): a `{ DUP; DUP; PAIR }` loop builds a
    /// shared-pointer DAG of `K + 1` heap nodes for `O(K)` gas, but its
    /// *unfolded* form is `2^(K+1) - 1` nodes. `FAILWITH` unparses its value
    /// into the error and pays gas for each unfolded node, so it runs out of
    /// gas instead of materialising `2^K` nodes. Built directly via shared
    /// `Rc::clone` to match the runtime shape without actually paying `2^K`
    /// to construct it.
    #[test]
    fn failwith_exponential_value_runs_out_of_gas() {
        // K=64 ⇒ 2^65 unfolded nodes: unparsing this unbounded is physically
        // impossible (it would never terminate / would OOM), so a passing
        // assertion proves the unparsing was actually cut short.
        const K: usize = 64;
        let mut node = RcTypedValue::new(V::int(0));
        for _ in 0..K {
            node = RcTypedValue::new(V::new_pair_rc(node.clone(), node.clone()));
        }
        let mut stack = stk![(*node).clone()];
        assert_eq!(
            interpret_one(&Failwith(Type::Int), &mut Ctx::default(), &mut stack),
            Err(InterpretError::OutOfGas)
        );
    }

    /// The `Debug` text of `FAILWITH` renders its payload, whose size is only
    /// bounded by gas. Rendering through the byte-bounded writer must stop at
    /// the ceiling on the `Debug` (view) sink. The `Display` text (native
    /// receipt / CRAC) does not show the payload.
    #[test]
    fn failwith_large_value_renders_bounded() {
        use crate::bounded_fmt::{
            debug_bounded, MAX_INTERPRET_ERROR_RENDER_BYTES as CAP, TRUNCATION_SUFFIX,
        };

        let payload = MichelineBytes(vec![0; CAP]);
        // `int` in binary Micheline.
        let int_ty = MichelineBytes(vec![0x03, 0x5b]);

        // Display sink (native failed-operation receipt / CRAC BadRequest),
        // through the full `ContractInterpretError` Display chain.
        let cie = ContractInterpretError::from(InterpretError::FailedWith {
            ty: int_ty.clone(),
            with: payload.clone(),
        });
        assert_eq!(
            cie.to_string(),
            "runtime failure while running the script: script reached FAILWITH instruction"
        );

        // Debug sink (view path `classify_interpret_error` default arm).
        let err = InterpretError::FailedWith {
            ty: int_ty,
            with: payload,
        };
        let rendered_dbg = debug_bounded(&err, CAP);
        assert!(
            rendered_dbg.len() <= CAP + TRUNCATION_SUFFIX.len(),
            "debug render must be bounded, got {} bytes",
            rendered_dbg.len()
        );
        assert!(rendered_dbg.ends_with(TRUNCATION_SUFFIX));
    }

    /// Regression: on the error path the caller's restored stack may still
    /// carry a deep runtime-built value pushed before the error -- e.g. a
    /// `LOOP`-built right-comb DUP'd onto the stack and then a separate
    /// FAILWITH on the duplicate copy leaves the original on `bottom`. Pre-
    /// fix, only `ContractScript::interpret` drained the caller stack via
    /// `drain_value_stack` (pop-based), so any direct caller of
    /// `Instruction::interpret` / `fn interpret` -- notably the EVM
    /// gateway's per-instruction view loop in
    /// `etherlink/.../tezosx-tezos-runtime/src/view.rs` -- inherited a stack
    /// whose drop overflowed the kernel ~1 MiB Rust stack. Now the in-place
    /// drain runs in `fn interpret` so every caller is covered AND the
    /// existing "Err preserves caller stack" contract is honored: the stack
    /// length and atomic values are unchanged; only the deep composite spine
    /// inside any leftover value is severed.
    #[test]
    fn interpret_err_drains_leftover_caller_stack_in_place() {
        const DEPTH: usize = 100_000;
        std::thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                let mut deep = V::int(0);
                for _ in 0..DEPTH {
                    deep = V::new_pair(V::int(0), deep);
                }
                let marker = V::int(42);
                // deep at bottom, marker on top. FAILWITH pops marker; deep
                // stays on the bottom across the unwind. Without the
                // bottom-stack drain in `fn interpret`, dropping the caller's
                // `stack` here would overflow.
                let mut stack: IStack = stk![deep, marker.clone()];
                let outcome =
                    interpret(&[Failwith(Type::Int)], &mut Ctx::default(), &mut stack);
                assert!(matches!(outcome, Err(InterpretError::FailedWith { .. })));
                // In-place drain preserves stack length and atomic values;
                // the marker is still observable post-Err. The deep value
                // is structurally flattened; only its variant tag remains.
                assert_eq!(stack.len(), 1, "bottom stack length preserved post-Err");
                drop(outcome);
                drop(stack);
            })
            .unwrap()
            .join()
            .expect("worker thread completes");
    }

    /// Regression: `FAILWITH` of a deep runtime-built value must not overflow
    /// the kernel's ~1 MiB Rust stack. Pre-fix, the error embedded the value
    /// itself, and its auto-derived `TypedValue` destructor recursed when the
    /// `Err` was dropped (L2-1446). Now `FAILWITH` unparses and encodes the
    /// value into flat bytes, so this checks that the unparsing, the encoding
    /// and the drop of the error stay iterative.
    #[test]
    fn failwith_with_deep_value_does_not_overflow_on_drop() {
        const DEPTH: usize = 100_000;
        std::thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                let mut deep = V::int(0);
                for _ in 0..DEPTH {
                    deep = V::new_pair(V::int(0), deep);
                }
                let mut stack: IStack = stk![deep];
                let outcome =
                    interpret(&[Failwith(Type::Int)], &mut Ctx::default(), &mut stack);
                assert!(matches!(outcome, Err(InterpretError::FailedWith { .. })));
                drop(outcome);
            })
            .unwrap()
            .join()
            .expect("worker thread completes");
    }

    /// Companion to [`drain_deep_value_stack_does_not_overflow`] for the
    /// control-flow worklist: every `InterpFrame` variant that owns runtime
    /// values is given a deep one, then `drain_value_frames` must flatten them
    /// all without the recursive `RcTypedValue` destructor overflowing the
    /// ~1 MiB worker stack. This is the value carried on the error-unwind path
    /// by a `DIP`-protected comb or an in-flight `ITER`/`MAP` (L2-1446).
    #[test]
    fn drain_deep_value_frames_does_not_overflow() {
        const DEPTH: usize = 100_000;
        std::thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                let deep = || {
                    let mut d = V::int(0);
                    for _ in 0..DEPTH {
                        d = V::new_pair(V::int(0), d);
                    }
                    RcTypedValue::new(d)
                };
                let empty: &[Instruction] = &[];
                let body = || empty;
                let frames: Vec<InterpFrame> = vec![
                    InterpFrame::AfterDip {
                        protected: stk![(*deep()).clone()],
                        opt_height: None,
                    },
                    InterpFrame::IterList {
                        body: body(),
                        remaining: MichelsonList::from(vec![deep()]).into_iter(),
                    },
                    InterpFrame::IterSet {
                        body: body(),
                        remaining: vec![deep()].into_iter(),
                    },
                    InterpFrame::IterMap {
                        body: body(),
                        remaining: vec![(RcTypedValue::new(V::int(0)), deep())]
                            .into_iter(),
                    },
                    InterpFrame::MapListAccum {
                        body: body(),
                        remaining: MichelsonList::from(vec![deep()]).into_iter(),
                        acc: vec![deep()],
                    },
                    InterpFrame::MapMapAccum {
                        body: body(),
                        remaining: vec![(RcTypedValue::new(V::int(0)), deep())]
                            .into_iter(),
                        acc: [(RcTypedValue::new(V::int(0)), deep())]
                            .into_iter()
                            .collect(),
                        current_key: Some(deep()),
                    },
                ];
                drain_value_frames(frames);
            })
            .unwrap()
            .join()
            .expect("worker thread completes");
    }

    /// Nested control flow inside an `EXEC`'d lambda executes correctly
    /// with the body borrowed from the keep-alive arena (L2-1790).
    #[cfg(feature = "text-parser")]
    #[test]
    fn exec_lambda_with_nested_control_flow() {
        use crate::parser::test_helpers::parse;

        let prog = parse(
            "{ LAMBDA int int { PUSH bool True ; IF { PUSH int 1 ; ADD } {} } ; \
               PUSH int 5 ; EXEC }",
        )
        .unwrap()
        .typecheck_instruction(&mut Gas::default(), None, &[])
        .unwrap();
        let arena = Arena::new();
        let mut stack: IStack = Stack::new();
        prog.interpret(&mut Ctx::default(), &arena, &mut stack)
            .unwrap();
        assert_eq!(stack, stk![TypedValue::int(6)]);
    }

    /// Regression (L2-1790): `EXEC` of a lambda whose body is a deeply
    /// nested singleton sequence `{ { … {} … } }` used to overflow the
    /// stack by deep-cloning each opened sub-block. Runs on a 1 MiB worker
    /// stack (the kernel's size) so a reintroduced recursion traps here.
    #[test]
    fn exec_deeply_nested_lambda_does_not_overflow() {
        // Far beyond the ~2240 depth that trapped the kernel.
        const DEPTH: usize = 100_000;
        std::thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                // DEPTH nested singleton `Seq`s, built bottom-up so
                // construction itself never recurses.
                let mut body: Vec<Instruction> = vec![];
                for _ in 0..DEPTH {
                    body = vec![Seq(body)];
                }
                let lambda = TypedValue::Lambda(Closure::Lambda(Lambda::Lambda {
                    micheline_code: Micheline::Seq(&[]), // ignored by the interpreter
                    code: body.into(),
                }));
                let mut stack = stk![lambda, TypedValue::Unit];
                assert_eq!(interpret(&[Exec], &mut Ctx::default(), &mut stack), Ok(()));
                assert_eq!(stack, stk![TypedValue::Unit]);
            })
            .unwrap()
            .join()
            .expect("EXEC of a deeply nested lambda must not overflow the stack");
    }

    /// Regression (L2-1790): `VIEW`, like `EXEC`, walks the callee's body
    /// borrowed from the keep-alive arena. A deeply nested singleton-sequence
    /// view body `{ { … {} … } }` used to overflow the stack by deep-cloning
    /// each opened sub-block. Drives the full typecheck-and-interpret `VIEW`
    /// path on a 1 MiB worker stack (the kernel's size) so a reintroduced
    /// recursion traps here.
    #[test]
    fn view_deeply_nested_body_does_not_overflow() {
        use crate::ast::View;

        // Far beyond the ~2240 depth that trapped the kernel.
        const DEPTH: usize = 100_000;
        std::thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                // DEPTH nested singleton `Seq`s as the view body, built
                // bottom-up so construction itself never recurses. Held in a
                // local arena that outlives `ctx`.
                let arena: Arena<Micheline> = Arena::new();
                let mut code: Micheline = Micheline::Seq(&[]);
                for _ in 0..DEPTH {
                    code = Micheline::Seq(std::slice::from_ref(arena.alloc(code)));
                }

                // A no-op body leaves the `(arg, storage)` pair untouched, so
                // the view's declared output is that pair type.
                let kt1: AddressHash =
                    "KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye".try_into().unwrap();
                let view = View {
                    input_type: Type::Unit,
                    output_type: Type::new_pair(Type::Unit, Type::Unit),
                    code,
                };
                let mut ctx = Ctx::default();
                ctx.gas = Gas::new(u32::MAX);
                ctx.views = HashMap::from([(
                    kt1.clone(),
                    HashMap::from([("v".to_string(), view)]),
                )]);
                ctx.storage = HashMap::from([(kt1.clone(), (Type::Unit, V::Unit))]);

                let address = V::Address(addr::Address {
                    hash: kt1,
                    entrypoint: Entrypoint::default(),
                });
                let mut stack = stk![address, V::Unit];
                interpret(
                    &[IView {
                        name: "v".to_string(),
                        arg_type: Type::Unit,
                        return_type: Type::new_pair(Type::Unit, Type::Unit),
                    }],
                    &mut ctx,
                    &mut stack,
                )
                .unwrap();
                assert_eq!(
                    stack,
                    stk![V::new_option(Some(V::new_pair(V::Unit, V::Unit)))],
                    "the view returns the untouched (arg, storage) pair"
                );
            })
            .unwrap()
            .join()
            .expect("VIEW of a deeply nested body must not overflow the stack");
    }

    mod sub {
        use super::*;

        #[track_caller]
        fn test_sub(
            overload: overloads::Sub,
            input1: TypedValue,
            input2: TypedValue,
            output: TypedValue,
        ) {
            let mut stack = stk![input2, input1];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&Sub(overload), ctx, &mut stack), Ok(()));
            assert_eq!(stack, stk![output]);
            // assert some gas is consumed, exact values are subject to change
            assert!(
                Ctx::default().gas.milligas().unwrap() > ctx.gas().milligas().unwrap()
            );
        }

        macro_rules! test {
            ($name:ident, $overload:ident, $i1:expr, $i2:expr, $out:expr $(,)*) => {
                #[test]
                #[allow(non_snake_case)]
                fn $name() {
                    test_sub(overloads::Sub::$overload, $i1, $i2, $out);
                }
            };
        }

        test!(
            NatNatPos,
            NatNat,
            V::nat(54263),
            V::nat(5034),
            V::int(49229),
        );

        test!(
            NatNatNeg,
            NatNat,
            V::nat(5034),
            V::nat(54263),
            V::int(-49229),
        );

        test!(NatNatZero, NatNat, V::nat(43872), V::nat(43872), V::int(0),);

        test!(
            NatPosInt,
            NatInt,
            V::nat(99131),
            V::int(11012),
            V::int(88119),
        );

        test!(
            NatNegInt,
            NatInt,
            V::nat(99131),
            V::int(-11012),
            V::int(110143),
        );

        test!(
            PosIntNat,
            IntNat,
            V::int(11012),
            V::nat(99131),
            V::int(-88119),
        );

        test!(
            NegIntNat,
            IntNat,
            V::int(-11012),
            V::nat(99131),
            V::int(-110143),
        );

        test!(NegIntNegInt, IntInt, V::int(-10), V::int(-30), V::int(20),);

        test!(NegIntPosInt, IntInt, V::int(-10), V::int(30), V::int(-40),);

        test!(PosIntNegInt, IntInt, V::int(10), V::int(-30), V::int(40),);

        test!(PosIntPosInt, IntInt, V::int(10), V::int(30), V::int(-20),);
    }

    #[test]
    #[cfg(feature = "bls")]
    fn test_add_bls12_381_fr() {
        let mut stack = stk![
            V::Bls12381Fr(bls::Fr::one()),
            V::Bls12381Fr(bls::Fr::zero())
        ];
        let expected_stack = stk![V::Bls12381Fr(bls::Fr::one())];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Add(overloads::Add::Bls12381Fr), &mut ctx, &mut stack).is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    #[test]
    #[cfg(feature = "bls")]
    fn test_add_bls12_381_g1() {
        let mut stack = stk![
            V::new_bls12381_g1(bls::G1::one()),
            V::new_bls12381_g1(bls::G1::zero())
        ];
        let expected_stack = stk![V::new_bls12381_g1(bls::G1::one())];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Add(overloads::Add::Bls12381G1), &mut ctx, &mut stack).is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    #[test]
    #[cfg(feature = "bls")]
    fn test_add_bls12_381_g2() {
        let mut stack = stk![
            V::new_bls12381_g2(bls::G2::one()),
            V::new_bls12381_g2(bls::G2::zero())
        ];
        let expected_stack = stk![V::new_bls12381_g2(bls::G2::one())];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Add(overloads::Add::Bls12381G2), &mut ctx, &mut stack).is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_add_mutez() {
        let mut stack = stk![V::Mutez(2i64.pow(62)), V::Mutez(20)];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Add(overloads::Add::MutezMutez), &mut ctx, &mut stack).is_ok()
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap() - 45
        );
        assert_eq!(stack, stk![V::Mutez(2i64.pow(62) + 20)]);
        assert_eq!(
            interpret_one(
                &Add(overloads::Add::MutezMutez),
                &mut ctx,
                &mut stk![V::Mutez(2i64.pow(62)), V::Mutez(2i64.pow(62))]
            ),
            Err(InterpretError::Overflow)
        );
        assert_eq!(
            interpret_one(
                &Add(overloads::Add::MutezMutez),
                &mut ctx,
                &mut stk![
                    V::Mutez((2u64.pow(63) - 1).try_into().unwrap()),
                    V::Mutez(1)
                ]
            ),
            Err(InterpretError::Overflow)
        );
        assert_eq!(
            interpret_one(
                &Add(overloads::Add::MutezMutez),
                &mut ctx,
                &mut stk![
                    V::Mutez(1),
                    V::Mutez((2u64.pow(63) - 1).try_into().unwrap())
                ]
            ),
            Err(InterpretError::Overflow)
        );
    }

    #[test]
    fn test_add_timestamp_int() {
        let str_o1: &str = "1979-02-21T17:13:37+01:00";
        let int_o1 = DateTime::parse_from_rfc3339(str_o1)
            .unwrap()
            .timestamp()
            .into();
        let str_result: &str = "2000-02-21T17:14:37+01:00";
        let int_result = DateTime::parse_from_rfc3339(str_result)
            .unwrap()
            .timestamp()
            .into();
        let mut stack = stk![V::Int("662688060".parse().unwrap()), V::Timestamp(int_o1),];
        let expected_stack = stk![V::Timestamp(int_result)];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Add(overloads::Add::TimestampInt), &mut ctx, &mut stack)
                .is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_add_int_timestamp() {
        let str_o2: &str = "1972-02-23T19:31:04+01:00";
        let int_o2 = DateTime::parse_from_rfc3339(str_o2)
            .unwrap()
            .timestamp()
            .into();
        let str_result: &str = "1973-01-30T03:08:24+01:00";
        let int_result = DateTime::parse_from_rfc3339(str_result)
            .unwrap()
            .timestamp()
            .into();
        let mut stack = stk![V::Timestamp(int_o2), V::Int("29489840".parse().unwrap()),];
        let expected_stack = stk![V::Timestamp(int_result)];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Add(overloads::Add::IntTimestamp), &mut ctx, &mut stack)
                .is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_sub_timestamp_int() {
        let str_o1: &str = "2000-02-21T17:14:37+01:00";
        let int_o1 = DateTime::parse_from_rfc3339(str_o1)
            .unwrap()
            .timestamp()
            .into();
        let str_result: &str = "1979-02-21T17:13:37+01:00";
        let int_result = DateTime::parse_from_rfc3339(str_result)
            .unwrap()
            .timestamp()
            .into();
        let mut stack = stk![V::Int("662688060".parse().unwrap()), V::Timestamp(int_o1),];
        let expected_stack = stk![V::Timestamp(int_result)];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Sub(overloads::Sub::TimestampInt), &mut ctx, &mut stack)
                .is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_sub_timestamp_timestamp() {
        let str_o1: &str = "1973-01-30T03:08:24+01:00";
        let int_o1 = DateTime::parse_from_rfc3339(str_o1)
            .unwrap()
            .timestamp()
            .into();
        let str_o2: &str = "1972-02-23T19:31:04+01:00";
        let int_o2 = DateTime::parse_from_rfc3339(str_o2)
            .unwrap()
            .timestamp()
            .into();
        let mut stack = stk![V::Timestamp(int_o2), V::Timestamp(int_o1),];
        let expected_stack = stk![V::Int("29489840".parse().unwrap())];
        let mut ctx = Ctx::default();
        assert!(interpret_one(
            &Sub(overloads::Sub::TimestampTimestamp),
            &mut ctx,
            &mut stack
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    mod logic {
        use super::*;

        #[track_caller]
        fn check(
            instr: Instruction,
            val1: TypedValue,
            val2: TypedValue,
            expected: TypedValue,
        ) {
            let mut stack = stk![val2, val1];
            let mut ctx = Ctx::default();
            assert!(interpret_one(&instr, &mut ctx, &mut stack).is_ok());
            assert_eq!(stack, stk![expected]);
            // every arm must charge gas (Xor::Bytes once consumed nothing)
            assert!(
                ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap()
            );
        }

        #[test]
        fn and() {
            use overloads as o;

            check(
                And(o::And::Bool),
                V::Bool(false),
                V::Bool(false),
                V::Bool(false),
            );
            check(
                And(o::And::Bool),
                V::Bool(false),
                V::Bool(true),
                V::Bool(false),
            );
            check(
                And(o::And::Bool),
                V::Bool(true),
                V::Bool(false),
                V::Bool(false),
            );
            check(
                And(o::And::Bool),
                V::Bool(true),
                V::Bool(true),
                V::Bool(true),
            );

            // 101 & 110 = 100
            check(And(o::And::NatNat), V::nat(5), V::nat(6), V::nat(4));
            // same
            check(And(o::And::IntNat), V::int(5), V::nat(6), V::nat(4));
            // 1100 & 1111 = 1100
            check(And(o::And::IntNat), V::int(-4), V::nat(15), V::nat(12));
            // 1011 & 0110 = 0010
            check(And(o::And::IntNat), V::int(-5), V::nat(6), V::nat(2));
            // small neg int & large nat
            check(And(o::And::IntNat), V::int(-8), V::nat(1003), V::nat(1000));
            // large neg int & small nat
            check(And(o::And::IntNat), V::int(-1001), V::nat(12), V::nat(4));
            // negative operand whose magnitude decrement borrows across a
            // BigUint digit boundary
            check(
                And(o::And::IntNat),
                V::Int(-(BigInt::from(1u8) << 64u32)),
                V::Nat((BigUint::from(1u8) << 65u32) - 1u8),
                V::Nat(BigUint::from(1u8) << 64u32),
            );
            // large nats (several "digits" in BigUint)
            check(
                And(o::And::NatNat),
                V::Nat("123456789123456789123456789123456789".parse().unwrap()),
                V::Nat("234567891234567890123456789123456789".parse().unwrap()),
                V::Nat("26042851674400450614930174457700117".parse().unwrap()),
            );
            // large int & nat (several "digits" in big number)
            check(
                And(o::And::IntNat),
                V::Int("-123456789123456789123456789123456789".parse().unwrap()),
                V::Nat("234567891234567890123456789123456789".parse().unwrap()),
                V::Nat("208525039560167439508526614665756673".parse().unwrap()),
            );

            check(And(o::And::Bytes), mk_0x("05"), mk_0x("06"), mk_0x("04"));
            check(And(o::And::Bytes), mk_0x(""), mk_0x("f00f"), mk_0x(""));
            check(
                And(o::And::Bytes),
                mk_0x("f00f"),
                mk_0x("1234"),
                mk_0x("1004"),
            );
            check(And(o::And::Bytes), mk_0x("f0"), mk_0x("1234"), mk_0x("30"));
            check(
                And(o::And::Bytes),
                mk_0x("f00ff0"),
                mk_0x("1234"),
                mk_0x("0230"),
            );
        }

        #[test]
        fn or() {
            use overloads as o;

            check(
                Or(o::Or::Bool),
                V::Bool(false),
                V::Bool(false),
                V::Bool(false),
            );
            check(
                Or(o::Or::Bool),
                V::Bool(false),
                V::Bool(true),
                V::Bool(true),
            );
            check(
                Or(o::Or::Bool),
                V::Bool(true),
                V::Bool(false),
                V::Bool(true),
            );
            check(Or(o::Or::Bool), V::Bool(true), V::Bool(true), V::Bool(true));

            // 101 & 110 = 111
            check(Or(o::Or::Nat), V::nat(5), V::nat(6), V::nat(7));
            // large numbers (several "digits" in BigInt)
            check(
                Or(o::Or::Nat),
                V::Nat("123456789123456789123456789123456789".parse().unwrap()),
                V::Nat("234567891234567890123456789123456789".parse().unwrap()),
                V::Nat("331981828683624228631983403789213461".parse().unwrap()),
            );

            check(Or(o::Or::Bytes), mk_0x("05"), mk_0x("06"), mk_0x("07"));
            check(Or(o::Or::Bytes), mk_0x(""), mk_0x("f00f"), mk_0x("f00f"));
            check(
                Or(o::Or::Bytes),
                mk_0x("f00f"),
                mk_0x("1234"),
                mk_0x("f23f"),
            );
            check(Or(o::Or::Bytes), mk_0x("f0"), mk_0x("1234"), mk_0x("12f4"));
            check(
                Or(o::Or::Bytes),
                mk_0x("f00ff0"),
                mk_0x("1234"),
                mk_0x("f01ff4"),
            );
        }

        #[test]
        fn xor() {
            use overloads as o;

            check(
                Xor(o::Xor::Bool),
                V::Bool(false),
                V::Bool(false),
                V::Bool(false),
            );
            check(
                Xor(o::Xor::Bool),
                V::Bool(false),
                V::Bool(true),
                V::Bool(true),
            );
            check(
                Xor(o::Xor::Bool),
                V::Bool(true),
                V::Bool(false),
                V::Bool(true),
            );
            check(
                Xor(o::Xor::Bool),
                V::Bool(true),
                V::Bool(true),
                V::Bool(false),
            );

            // 101 & 110 = 011
            check(Xor(o::Xor::Nat), V::nat(5), V::nat(6), V::nat(3));
            // large numbers (several "digits" in BigInt)
            check(
                Xor(o::Xor::Nat),
                V::Nat("123456789123456789123456789123456789".parse().unwrap()),
                V::Nat("234567891234567890123456789123456789".parse().unwrap()),
                V::Nat("305938977009223778017053229331513344".parse().unwrap()),
            );

            check(Xor(o::Xor::Bytes), mk_0x("05"), mk_0x("06"), mk_0x("03"));
            check(Xor(o::Xor::Bytes), mk_0x(""), mk_0x("f00f"), mk_0x("f00f"));
            check(
                Xor(o::Xor::Bytes),
                mk_0x("f00f"),
                mk_0x("1234"),
                mk_0x("e23b"),
            );
            check(
                Xor(o::Xor::Bytes),
                mk_0x("f0"),
                mk_0x("1234"),
                mk_0x("12c4"),
            );
            check(
                Xor(o::Xor::Bytes),
                mk_0x("f00ff0"),
                mk_0x("1234"),
                mk_0x("f01dc4"),
            );
        }

        #[test]
        fn bytes_logic_gas() {
            use overloads as o;

            // Gas consumed running `instr` over two byte operands of the given
            // lengths (top-of-stack operand first).
            #[track_caller]
            fn consumed(instr: Instruction, len1: usize, len2: usize) -> u32 {
                let mut stack =
                    stk![V::Bytes(vec![0xff; len2]), V::Bytes(vec![0xff; len1])];
                let mut ctx = Ctx::default();
                assert!(interpret_one(&instr, &mut ctx, &mut stack).is_ok());
                Gas::default().milligas().unwrap() - ctx.gas().milligas().unwrap()
            }

            // Each byte op must charge, and the charge must scale with work:
            // at least ~0.5 gas per processed byte over the size delta. A bare
            // `> 0` (or even strictly-growing) bound would pass even if the
            // O(n) loop charged a near-constant amount, which is the very
            // undercharge this guards against (`Xor::Bytes` once consumed
            // nothing at all). The floor is well below the actual marginal
            // rate, so it survives benchmark re-pricing.
            for instr in [And(o::And::Bytes), Or(o::Or::Bytes), Xor(o::Xor::Bytes)] {
                assert!(consumed(instr.clone(), 2, 2) > 0);
                assert!(
                    consumed(instr.clone(), 1000, 1000) - consumed(instr, 2, 2)
                        >= (1000 - 2) / 2
                );
            }

            // The charge follows each opcode's protocol length model and is
            // independent of operand order.
            // AND scales with the smaller operand (`min`): the 1000-byte side
            // is irrelevant, the charge matches the 2-byte/2-byte case.
            assert_eq!(
                consumed(And(o::And::Bytes), 1000, 2),
                consumed(And(o::And::Bytes), 2, 1000)
            );
            assert_eq!(
                consumed(And(o::And::Bytes), 1000, 2),
                consumed(And(o::And::Bytes), 2, 2)
            );
            // OR and XOR scale with the larger operand (`max`): the charge
            // matches the 1000-byte/1000-byte case regardless of the small side.
            for instr in [Or(o::Or::Bytes), Xor(o::Xor::Bytes)] {
                assert_eq!(
                    consumed(instr.clone(), 1000, 2),
                    consumed(instr.clone(), 2, 1000)
                );
                assert_eq!(
                    consumed(instr.clone(), 1000, 2),
                    consumed(instr, 1000, 1000)
                );
            }
        }
    }

    #[test]
    fn test_not() {
        #[track_caller]
        fn check(instr: overloads::Not, inp: TypedValue, expected: TypedValue) {
            let mut stack = stk![inp];
            let mut ctx = Ctx::default();
            assert!(interpret_one(&Not(instr), &mut ctx, &mut stack).is_ok());
            assert_eq!(stack, stk![expected]);
        }

        use overloads::Not as on;

        check(on::Bool, V::Bool(false), V::Bool(true));
        check(on::Bool, V::Bool(true), V::Bool(false));

        check(on::Int, V::int(0), V::int(-1));
        check(on::Int, V::int(5), V::int(-6));
        check(on::Int, V::int(-1), V::int(0));
        check(
            on::Int,
            V::Int(
                BigInt::parse_bytes(b"123456789123456789123456789123456789", 10).unwrap(),
            ),
            V::Int(
                BigInt::parse_bytes(b"-123456789123456789123456789123456790", 10)
                    .unwrap(),
            ),
        );

        check(on::Nat, V::nat(0), V::int(-1));
        check(on::Nat, V::nat(5), V::int(-6));
        check(
            on::Nat,
            V::Nat(
                BigUint::parse_bytes(b"123456789123456789123456789123456789", 10)
                    .unwrap(),
            ),
            V::Int(
                BigInt::parse_bytes(b"-123456789123456789123456789123456790", 10)
                    .unwrap(),
            ),
        );

        check(on::Bytes, mk_0x(""), mk_0x(""));
        check(on::Bytes, mk_0x("1234"), mk_0x("edcb"));
    }

    #[test]
    fn test_dip() {
        let mut stack = stk![V::nat(20), V::nat(5), V::nat(10)];
        let expected_stack = stk![V::nat(25), V::nat(10)];
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[Dip(None, vec![Add(overloads::Add::NatNat)])],
            &mut ctx,
            &mut stack
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_dip2() {
        let mut stack = stk![V::nat(20), V::nat(5), V::nat(10)];
        let expected_stack = stk![V::nat(5), V::nat(10)];
        let mut ctx = Ctx::default();
        assert!(
            interpret(&[Dip(Some(2), vec![Drop(None)])], &mut ctx, &mut stack).is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    /// Regression: a `DIP n` whose `n` exceeds the stack height must return
    /// `StackOob`, not panic.
    ///
    /// The typechecker rejects such a program (`ensure_stack_len` in its `DIP`
    /// case), so this state is not reachable through a well-typed contract. It
    /// is reachable here because the test drives the interpreter directly. The
    /// guard matters because `Stack::split_off` panics on underflow, and in WASM
    /// a panic is an uncatchable trap: the rollup would re-execute the same
    /// inbox level and trap again, wedging until a kernel upgrade.
    #[test]
    fn dip_deeper_than_the_stack_is_an_error_not_a_panic() {
        let mut stack = stk![V::nat(10)];
        let mut ctx = Ctx::default();
        assert_eq!(
            interpret(&[Dip(Some(5), vec![Drop(None)])], &mut ctx, &mut stack),
            Err(InterpretError::StackOob(crate::stack::StackOob)),
            "DIP past the stack bottom must surface as StackOob"
        );
    }

    #[test]
    fn test_drop() {
        let mut stack = stk![V::nat(20), V::nat(5), V::nat(10)];
        let expected_stack = stk![V::nat(20), V::nat(5)];
        let mut ctx = Ctx::default();
        assert!(interpret_one(&Drop(None), &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_drop2() {
        let mut stack = stk![V::nat(20), V::nat(5), V::nat(10)];
        let expected_stack = stk![V::nat(20)];
        let mut ctx = Ctx::default();
        assert!(interpret_one(&Drop(Some(2)), &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_dup() {
        let mut stack = stk![V::nat(20), V::nat(5), V::nat(10)];
        let expected_stack = stk![V::nat(20), V::nat(5), V::nat(10), V::nat(10)];
        let mut ctx = Ctx::default();
        assert!(interpret_one(&Dup(None), &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_dup2() {
        let mut stack = stk![V::nat(20), V::nat(5), V::nat(10)];
        let expected_stack = stk![V::nat(20), V::nat(5), V::nat(10), V::nat(5)];
        let mut ctx = Ctx::default();
        assert!(interpret_one(&Dup(Some(2)), &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, expected_stack);
    }

    mod int_comparison {
        use super::*;

        #[track_caller]
        fn test_comp(instr: Instruction, arg: impl Into<BigInt>, result: bool) {
            let mut stack = stk![V::int(20), V::int(arg.into())];
            let expected_stack = stk![V::int(20), V::Bool(result)];
            let mut ctx = Ctx::default();
            assert!(interpret_one(&instr, &mut ctx, &mut stack).is_ok());
            assert_eq!(stack, expected_stack);
            assert!(
                ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap()
            );
        }

        #[test]
        fn gt() {
            test_comp(Gt, 10, true);
            test_comp(Gt, 0, false);
            test_comp(Gt, -10, false);
        }

        #[test]
        fn ge() {
            test_comp(Ge, 10, true);
            test_comp(Ge, 0, true);
            test_comp(Ge, -10, false);
        }

        #[test]
        fn eq() {
            test_comp(Eq, 10, false);
            test_comp(Eq, 0, true);
            test_comp(Eq, -10, false);
        }

        #[test]
        fn neq() {
            test_comp(Neq, 10, true);
            test_comp(Neq, 0, false);
            test_comp(Neq, -10, true);
        }

        #[test]
        fn le() {
            test_comp(Le, 10, false);
            test_comp(Le, 0, true);
            test_comp(Le, -10, true);
        }

        #[test]
        fn lt() {
            test_comp(Lt, 10, false);
            test_comp(Lt, 0, false);
            test_comp(Lt, -10, true);
        }
    }

    #[test]
    fn test_if_t() {
        let mut stack = stk![V::int(20), V::int(5), V::Bool(true)];
        let expected_stack = stk![V::int(20)];
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[If(vec![Drop(None)], vec![Add(overloads::Add::IntInt)])],
            &mut ctx,
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_if_f() {
        let mut stack = stk![V::int(20), V::int(5), V::Bool(false)];
        let expected_stack = stk![V::int(25)];
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[If(vec![Drop(None)], vec![Add(overloads::Add::IntInt)])],
            &mut ctx,
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_abs() {
        #[track_caller]
        fn test(arg: impl Into<BigInt>, res: impl Into<BigUint>) {
            let mut stack = stk![V::nat(20), V::Int(arg.into())];
            let expected_stack = stk![V::nat(20), V::Nat(res.into())];
            let mut ctx = Ctx::default();
            assert!(interpret_one(&Abs, &mut ctx, &mut stack).is_ok());
            assert_eq!(stack, expected_stack);
            assert!(
                ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap()
            );
        }
        test(0, 0u32);
        test(10, 10u32);
        test(-10, 10u32);
    }

    #[test]
    fn test_is_nat() {
        #[track_caller]
        fn test(arg: impl Into<BigInt>, res: Option<impl Into<BigUint>>) {
            let mut stack = stk![V::nat(20), V::Int(arg.into())];
            let expected_stack =
                stk![V::nat(20), V::new_option(res.map(|x| V::Nat(x.into())))];
            let mut ctx = Ctx::default();
            assert!(interpret_one(&IsNat, &mut ctx, &mut stack).is_ok());
            assert_eq!(stack, expected_stack);
            assert!(
                ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap()
            );
        }
        test(0, Some(0u32));
        test(10, Some(10u32));
        test(-10, None::<u32>);
    }

    // L2-1794 is an amplification: `ISNAT`/`INT(nat)` clone a DUP-shared
    // operand's magnitude (O(width)), so the *bytes cloned per milligas charged*
    // grows with the operand width -- unbounded work per gas. The per-byte gas
    // coefficient is 43/512 mgas/byte, so charging for the clone bounds that
    // ratio by its reciprocal, ~12 bytes/milligas, for any operand size. This
    // measures the ratio for `DUP; op; DROP` at two large operands and asserts it
    // stays under that bound. On the pre-fix flat cost the ratio is unbounded
    // (~25 bytes/milligas at 64 KiB, ~99 at 256 KiB), so this test fails there.
    #[test]
    fn dup_scalar_conversion_amplification_is_bounded() {
        // Above the ~12 bytes/milligas asymptote (with headroom for the fixed
        // per-op allocation), well under the pre-fix >= 25 bytes/milligas.
        const MAX_BYTES_PER_MILLIGAS: f64 = 16.0;

        // Bytes allocated per milligas charged for one `DUP; op; DROP`. The DUP
        // shares the operand, so `op` takes the clone path; DROP discards its
        // result. Operand built before measuring so only interpretation counts.
        fn amplification(prog: &[Instruction], operand: TypedValue<'static>) -> f64 {
            let mut stack = stk![operand];
            let mut ctx = Ctx::default();
            let gas_before = ctx.gas().milligas().unwrap();
            let bytes_before = thread_allocated_bytes();
            interpret(prog, &mut ctx, &mut stack).unwrap();
            let bytes = thread_allocated_bytes() - bytes_before;
            let gas = gas_before - ctx.gas().milligas().unwrap();
            bytes as f64 / gas as f64
        }

        // Large negative two's-complement int -> ISNAT = None; its magnitude is
        // `nbytes` wide, so the shared-operand clone copies `nbytes`.
        fn int_operand(nbytes: usize) -> TypedValue<'static> {
            let mut be = vec![0xFFu8; nbytes];
            be[0] = 0x80;
            V::Int(BigInt::from_signed_bytes_be(&be))
        }
        fn nat_operand(nbytes: usize) -> TypedValue<'static> {
            V::Nat(BigUint::from_bytes_be(&vec![0xFFu8; nbytes]))
        }

        // Two large operands (past the flat base), 4x apart: the ratio must stay
        // bounded at both, rather than scaling ~4x with the width as it would on
        // the flat cost.
        for (name, prog, wide_a, wide_b) in [
            (
                "ISNAT",
                [Dup(None), IsNat, Drop(None)],
                int_operand(65536),
                int_operand(262144),
            ),
            (
                "INT(nat)",
                [Dup(None), Int(overloads::Int::Nat), Drop(None)],
                nat_operand(65536),
                nat_operand(262144),
            ),
        ] {
            let amp_a = amplification(&prog, wide_a);
            let amp_b = amplification(&prog, wide_b);
            assert!(
                amp_a < MAX_BYTES_PER_MILLIGAS && amp_b < MAX_BYTES_PER_MILLIGAS,
                "{name}: amplification {amp_a:.1} (64 KiB) / {amp_b:.1} (256 KiB) \
                 bytes-per-milligas exceeds the {MAX_BYTES_PER_MILLIGAS} bound; per-gas \
                 clone work is unbounded (L2-1794)",
            );
        }
    }

    // Checks `UPDATE` on a shared map charges at least `alloc_cost`'s per-byte
    // rate, below which an operation's gas budget could fund more than the 4 GiB
    // WASM heap. Part of the path it copies is allocated outside the tree, so the
    // charge can fall behind without the data structure changing.
    #[test]
    fn map_update_gas_covers_the_path_it_copies() {
        fn marginal_bytes(entries: i64) -> u64 {
            let run = |k: usize| {
                let map = V::Map(rc_map((1..=entries).map(|i| (V::int(i), V::int(i)))));
                let prog: Vec<Instruction> = (0..k)
                    .flat_map(|_| {
                        [
                            Dup(None),
                            Push(RcTypedValue::new(V::new_option(Some(V::int(7))))),
                            Push(RcTypedValue::new(V::int(0))),
                            Update(overloads::Update::Map),
                        ]
                    })
                    .collect();
                let mut stack = stk![map];
                let mut ctx = Ctx::default();
                let before = thread_allocated_bytes();
                interpret(&prog, &mut ctx, &mut stack).unwrap();
                thread_allocated_bytes() - before
            };
            (run(100) - run(10)) / 90
        }

        for exp in [10u32, 16] {
            let entries = 1i64 << exp;
            let bytes = marginal_bytes(entries);
            let gas =
                interpret_cost::map_update(&V::int(0), entries as usize).unwrap() as u64;
            // 0.15625 milligas per byte, as 5/32, to stay in integers
            assert!(
                bytes * 5 <= gas * 32,
                "map_update charges {gas} milligas for {bytes} bytes copied at \
                 2^{exp} entries, above the {} bytes per milligas the \
                 allocation floor allows",
                bytes as f64 / gas as f64
            );
        }
    }

    // ENG-100: MAP over a `map` re-inserts every key into a fresh
    // accumulator, and each insertion compares the key with the keys on
    // its path in the tree. The keys below share all their bytes but the
    // last two, so every comparison scans the whole key and the work is
    // the number of comparisons times the key length.

    /// Number of key comparisons done by MAP on a map of `n` keys: the
    /// accumulator is a `RedBlackTreeMap` filled in key order, and the
    /// comparisons it does only depend on that order, so they are counted
    /// on the same insertions with keys that count their comparisons.
    fn map_on_map_comparisons(n: u16) -> u64 {
        struct Counted<'c>(u16, &'c Cell<u64>);
        impl PartialEq for Counted<'_> {
            fn eq(&self, other: &Self) -> bool {
                self.cmp(other).is_eq()
            }
        }
        impl std::cmp::Eq for Counted<'_> {}
        impl PartialOrd for Counted<'_> {
            fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
                Some(self.cmp(other))
            }
        }
        impl Ord for Counted<'_> {
            fn cmp(&self, other: &Self) -> std::cmp::Ordering {
                self.1.set(self.1.get() + 1);
                self.0.cmp(&other.0)
            }
        }
        let count = Cell::new(0);
        let mut acc = RedBlackTreeMap::new();
        for i in 0..n {
            acc.insert_mut(Counted(i, &count), ());
        }
        count.get()
    }

    /// Key `i` of `len` bytes: a common prefix then `i` in big endian, so
    /// the keys sort like their indices.
    fn map_on_map_key(len: usize, i: u16) -> V<'static> {
        let mut b = vec![0x41u8; len];
        b[len - 2..].copy_from_slice(&i.to_be_bytes());
        V::Bytes(b)
    }

    /// Milligas consumed by MAP on a map of `n` keys of `len` bytes.
    fn map_on_map_gas(n: u16, len: usize) -> u64 {
        let map = V::Map(rc_map((0..n).map(|i| (map_on_map_key(len, i), V::int(0)))));
        let mut stack = stk![map];
        let mut ctx = Ctx::default();
        interpret(
            &[Map(overloads::Map::Map, vec![ISome])],
            &mut ctx,
            &mut stack,
        )
        .unwrap();
        u64::from(Gas::default().milligas().unwrap() - ctx.gas().milligas().unwrap())
    }

    /// Milligas charged by COMPARE on two keys of `len` bytes, the
    /// protocol's price for one comparison of such keys.
    fn compare_gas(len: usize) -> u64 {
        let mut gas = Gas::default();
        interpret_cost::compare(
            &mut gas,
            &map_on_map_key(len, 0),
            &map_on_map_key(len, 1),
        )
        .unwrap();
        u64::from(Gas::default().milligas().unwrap() - gas.milligas().unwrap())
    }

    /// Checks that, from keys of `len` to keys of `2 * len` bytes, the gas
    /// of MAP on `n` keys grows at least as much as the price of the
    /// comparisons it does, and returns that growth.
    fn assert_map_on_map_gas_covers_comparisons(n: u16, len: usize) -> u64 {
        let charged = map_on_map_gas(n, 2 * len) - map_on_map_gas(n, len);
        let comparisons = map_on_map_comparisons(n);
        let work = comparisons * (compare_gas(2 * len) - compare_gas(len));
        assert!(
            charged >= work,
            "MAP on {n} keys charges {charged} milligas for {len} more bytes per \
             key, below the {work} milligas of its {comparisons} comparisons"
        );
        charged
    }

    // The gas must grow linearly with the size of the keys: the extra gas
    // per extra key byte must not decrease as the keys grow.
    #[test]
    fn map_on_map_gas_grows_linearly_with_key_length() {
        let n = 64;
        let mut previous_per_byte = 0;
        for len in [256, 1024, 4096] {
            let per_byte = assert_map_on_map_gas_covers_comparisons(n, len) / len as u64;
            assert!(
                per_byte >= previous_per_byte,
                "MAP on {n} keys charges {per_byte} milligas per key byte at \
                 {len} bytes, less than {previous_per_byte} for shorter keys"
            );
            previous_per_byte = per_byte;
        }
    }

    // The gas must grow with the number of comparisons, which grows like
    // `n log n` with the number `n` of keys: inserting the `i`-th key costs
    // about `log i` comparisons.
    //
    // To check this, the test divides the gas by the number of comparisons
    // and checks that this gas per comparison does not drop much as `n` grows.
    // - `map_update` charges each insertion for the key size times
    //   `log(size + 1) + 2`, so its gas also grows like `n log n` and its gas
    //   per comparison tends to a constant. It still drops a little because
    //   of the `+ 2`: from 128 to 4096 keys it keeps about 86% of its value.
    // - A charge per key that ignores the depth of the tree grows like `n`,
    //   so its gas per comparison drops like `1 / log n`: from 128 to 4096
    //   keys it keeps about 50% of its value.
    // - A single charge per MAP keeps almost nothing.
    // The 3/4 threshold sits between 86% and 50%: it accepts the current
    // model with some margin and rejects a charge that ignores the depth.
    #[test]
    fn map_on_map_gas_grows_with_the_number_of_comparisons() {
        let len = 256;
        let per_comparison = |n| {
            assert_map_on_map_gas_covers_comparisons(n, len) / map_on_map_comparisons(n)
        };
        for n in [2, 16] {
            assert_map_on_map_gas_covers_comparisons(n, len);
        }
        // The larger maps are compared to the gas per comparison on 128 keys.
        let reference = per_comparison(128);
        for n in [1024, 4096] {
            let current = per_comparison(n);
            assert!(
                4 * current >= 3 * reference,
                "MAP on {n} keys charges {current} milligas per comparison, \
                 less than 3/4 of the {reference} it charges on 128 keys"
            );
        }
    }

    // A large operand kept live by extra copies on the stack must not be
    // copied by the op. A reintroduced operand copy shows up as one extra buffer.
    #[test]
    fn dup_shared_bitwise_operands_are_not_copied() {
        const OPERAND: usize = 262144;

        fn bytes_v() -> TypedValue<'static> {
            V::Bytes(vec![0xABu8; OPERAND])
        }

        // Top byte kept clear so increment of the magnitude cannot grow
        // the limb vector, which would count a reallocation as a copy.
        fn nat_v() -> TypedValue<'static> {
            let mut be = vec![0xFFu8; OPERAND];
            be[0] = 0x7F;
            V::Nat(BigUint::from_bytes_be(&be))
        }

        fn int_neg_v() -> TypedValue<'static> {
            let mut be = vec![0xFFu8; OPERAND];
            be[0] = 0x80;
            V::Int(BigInt::from_signed_bytes_be(&be))
        }

        fn int_pos_v() -> TypedValue<'static> {
            let mut be = vec![0xFFu8; OPERAND];
            be[0] = 0x7F;
            V::Int(BigInt::from_signed_bytes_be(&be))
        }

        fn buffers<'a>(mut stack: IStack<'a>, prog: &[Instruction<'a>]) -> u64 {
            let mut ctx = Ctx::default();
            let before = thread_allocated_bytes();
            interpret(prog, &mut ctx, &mut stack).unwrap();
            (thread_allocated_bytes() - before) / OPERAND as u64
        }

        let binary = |op| vec![Dup(None), Dup(None), op];
        let unary = |op| vec![Dup(None), op];
        let int_nat = || vec![Dip(None, vec![Dup(None)]), And(overloads::And::IntNat)];
        for (name, stack, prog, expected_buffers) in [
            (
                "AND bytes",
                stk![bytes_v()],
                binary(And(overloads::And::Bytes)),
                1,
            ),
            (
                "AND nat-nat",
                stk![nat_v()],
                binary(And(overloads::And::NatNat)),
                1,
            ),
            ("AND int-nat pos", stk![nat_v(), int_pos_v()], int_nat(), 1),
            ("AND int-nat neg", stk![nat_v(), int_neg_v()], int_nat(), 1),
            (
                "OR bytes",
                stk![bytes_v()],
                binary(Or(overloads::Or::Bytes)),
                1,
            ),
            ("OR nat", stk![nat_v()], binary(Or(overloads::Or::Nat)), 1),
            (
                "XOR bytes",
                stk![bytes_v()],
                binary(Xor(overloads::Xor::Bytes)),
                1,
            ),
            (
                "XOR nat",
                stk![nat_v()],
                binary(Xor(overloads::Xor::Nat)),
                1,
            ),
            (
                "NOT bytes",
                stk![bytes_v()],
                unary(Not(overloads::Not::Bytes)),
                1,
            ),
            (
                "NOT int",
                stk![int_neg_v()],
                unary(Not(overloads::Not::Int)),
                1,
            ),
            ("NOT nat", stk![nat_v()], unary(Not(overloads::Not::Nat)), 1),
        ] {
            let allocated = buffers(stack, &prog);
            assert_eq!(
                allocated, expected_buffers,
                "{name}: allocated {allocated} operand-width buffers, expected \
                 {expected_buffers}; an operand is being copied",
            );
        }
    }

    #[test]
    fn exec_forwards_shared_argument_without_copy() {
        const SIZE: usize = 16 * 1024 * 1024;
        let mut ctx = Ctx::default();
        let mut stack = IStack::new();
        let lambda = V::Lambda(Closure::Lambda(Lambda::Lambda {
            micheline_code: Micheline::Seq(&[]),
            code: vec![Drop(None), Unit].into(),
        }));
        stack.push(lambda);
        let operand = RcTypedValue::new(V::Bytes(vec![0u8; SIZE]));
        stack.push(operand.clone()); // argument on top, shared with `operand`
        let before = thread_allocated_bytes();
        interpret(&[Exec], &mut ctx, &mut stack).unwrap();
        let allocated = thread_allocated_bytes() - before;
        drop(operand);
        assert!(
            allocated < SIZE as u64,
            "EXEC deep-copied its {SIZE}-byte shared operand \
             ({allocated} bytes allocated); it must forward it behind its Rc.",
        );
    }

    #[test]
    fn view_forwards_shared_input_without_copy() {
        const SIZE: usize = 16 * 1024 * 1024;
        let mut ctx = Ctx::default();
        let mut stack = IStack::new();
        let address = V::Address(addr::Address {
            hash: "tz1Nw5nr152qddEjKT2dKBH8XcBMDAg72iLw".try_into().unwrap(),
            entrypoint: Entrypoint::default(),
        });
        stack.push(address);
        let operand = RcTypedValue::new(V::Bytes(vec![0u8; SIZE]));
        stack.push(operand.clone()); // input on top, shared with `operand`
        let before = thread_allocated_bytes();
        interpret(
            &[IView {
                name: "someview".to_string(),
                arg_type: Type::Bytes,
                return_type: Type::Bytes,
            }],
            &mut ctx,
            &mut stack,
        )
        .unwrap();
        let allocated = thread_allocated_bytes() - before;
        drop(operand);
        assert!(
            allocated < SIZE as u64,
            "VIEW input deep-copied its {SIZE}-byte shared operand \
             ({allocated} bytes allocated); it must forward it behind its Rc.",
        );
    }

    #[test]
    fn map_option_forwards_shared_result_without_copy() {
        const SIZE: usize = 16 * 1024 * 1024;
        let mut ctx = Ctx::default();
        let mut stack = IStack::new();
        let operand = RcTypedValue::new(V::Bytes(vec![0u8; SIZE]));
        stack.push(V::new_option_rc(Some(operand.clone()))); // option holding a leaf shared with `operand`
        let before = thread_allocated_bytes();
        interpret(&[Map(overloads::Map::Option, vec![])], &mut ctx, &mut stack).unwrap();
        let allocated = thread_allocated_bytes() - before;
        drop(operand);
        assert!(
            allocated < SIZE as u64,
            "MAP over option deep-copied its {SIZE}-byte shared operand \
             ({allocated} bytes allocated); it must forward it behind its Rc.",
        );
    }

    #[test]
    fn view_forwards_shared_result_without_copy() {
        const SIZE: usize = 16 * 1024 * 1024;
        let kt1: AddressHash = "KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye".try_into().unwrap();
        let view_name = "someview".to_string();
        let car_body = [Micheline::prim0_uncarbonated(Prim::CAR)];
        let view = crate::ast::View {
            input_type: Type::Bytes,
            output_type: Type::Bytes,
            code: Micheline::Seq(&car_body),
        };
        let mut kt1_views = HashMap::new();
        kt1_views.insert(view_name.clone(), view);
        let mut ctx = Ctx::default();
        let mut stack = IStack::new();
        ctx.views.insert(kt1.clone(), kt1_views);
        ctx.storage.insert(kt1.clone(), (Type::Unit, V::Unit));
        let address = V::Address(addr::Address {
            hash: kt1,
            entrypoint: Entrypoint::default(),
        });
        stack.push(address);
        let operand = RcTypedValue::new(V::Bytes(vec![0u8; SIZE]));
        stack.push(operand.clone()); // view input on top, shared with `operand`
        let before = thread_allocated_bytes();
        interpret(
            &[IView {
                name: view_name,
                arg_type: Type::Bytes,
                return_type: Type::Bytes,
            }],
            &mut ctx,
            &mut stack,
        )
        .unwrap();
        let allocated = thread_allocated_bytes() - before;
        drop(operand);
        assert!(
            allocated < SIZE as u64,
            "VIEW result deep-copied its {SIZE}-byte shared operand \
             ({allocated} bytes allocated); it must forward it behind its Rc.",
        );
    }

    #[test]
    fn update_n_forwards_shared_value_without_copy() {
        const SIZE: usize = 16 * 1024 * 1024;
        let mut ctx = Ctx::default();
        let mut stack = IStack::new();
        let operand = RcTypedValue::new(V::Bytes(vec![0u8; SIZE]));
        stack.push(V::new_pair(V::Bytes(vec![]), V::Unit));
        stack.push(operand.clone()); // new field value on top, shared with `operand`
        let before = thread_allocated_bytes();
        interpret(&[UpdateN(1)], &mut ctx, &mut stack).unwrap();
        let allocated = thread_allocated_bytes() - before;
        drop(operand);
        assert!(
            allocated < SIZE as u64,
            "UPDATE n deep-copied its {SIZE}-byte shared operand \
             ({allocated} bytes allocated); it must store it behind its Rc.",
        );
    }

    #[test]
    fn concat_pair_does_not_clone_a_shared_operand() {
        const SIZE: usize = 16 * 1024 * 1024;
        // strings: the shared operand is the first (top) operand.
        {
            let operand = RcTypedValue::new(V::String("0".repeat(SIZE)));
            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(1000); // below concat_string_pair(SIZE)
            let mut stack = IStack::new();
            stack.push(V::String(String::new())); // second operand (small)
            stack.push(operand.clone()); // first operand on top, shared
            let before = thread_allocated_bytes();
            let outcome = interpret(
                &[Concat(overloads::Concat::TwoStrings)],
                &mut ctx,
                &mut stack,
            );
            let allocated = thread_allocated_bytes() - before;
            drop(operand);
            assert!(matches!(outcome, Err(InterpretError::OutOfGas)));
            assert!(
                allocated < SIZE as u64,
                "CONCAT (strings) cloned its {SIZE}-byte shared operand \
                 ({allocated} bytes) before the gas charge; read it borrowed.",
            );
        }
        // bytes: the shared operand is the second operand.
        {
            let operand = RcTypedValue::new(V::Bytes(vec![0u8; SIZE]));
            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(1000); // below concat_bytes_pair(SIZE)
            let mut stack = IStack::new();
            stack.push(operand.clone()); // second operand, shared
            stack.push(V::Bytes(vec![])); // first operand on top (small)
            let before = thread_allocated_bytes();
            let outcome =
                interpret(&[Concat(overloads::Concat::TwoBytes)], &mut ctx, &mut stack);
            let allocated = thread_allocated_bytes() - before;
            drop(operand);
            assert!(matches!(outcome, Err(InterpretError::OutOfGas)));
            assert!(
                allocated < SIZE as u64,
                "CONCAT (bytes) cloned its {SIZE}-byte shared operand \
                 ({allocated} bytes) before the gas charge; read it borrowed.",
            );
        }
    }

    #[test]
    fn slice_charges_for_the_buffer_it_allocates() {
        const SIZE: usize = 16 * 1024 * 1024;
        // Gas above the slice's pre-floor time cost but below the cost of
        // allocating its SIZE-byte result. Without the `alloc_cost` floor the
        // charge passes and the buffer is allocated; with it the slice runs
        // out of gas before allocating.
        {
            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(2_000_000);
            let mut stack = IStack::new();
            stack.push(V::Bytes(vec![0u8; SIZE])); // source
            stack.push(V::Nat(BigUint::from(SIZE))); // length: full slice
            stack.push(V::nat(0)); // offset
            let before = thread_allocated_bytes();
            let outcome =
                interpret(&[Slice(overloads::Slice::Bytes)], &mut ctx, &mut stack);
            let allocated = thread_allocated_bytes() - before;
            assert!(matches!(outcome, Err(InterpretError::OutOfGas)));
            assert!(
                allocated < SIZE as u64,
                "SLICE (bytes) allocated its {SIZE}-byte result ({allocated} \
                 bytes) before running out of gas; floor its cost by alloc_cost.",
            );
        }
        {
            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(2_000_000);
            let mut stack = IStack::new();
            stack.push(V::String("0".repeat(SIZE))); // source
            stack.push(V::Nat(BigUint::from(SIZE))); // length: full slice
            stack.push(V::nat(0)); // offset
            let before = thread_allocated_bytes();
            let outcome =
                interpret(&[Slice(overloads::Slice::String)], &mut ctx, &mut stack);
            let allocated = thread_allocated_bytes() - before;
            assert!(matches!(outcome, Err(InterpretError::OutOfGas)));
            assert!(
                allocated < SIZE as u64,
                "SLICE (strings) allocated its {SIZE}-byte result ({allocated} \
                 bytes) before running out of gas; floor its cost by alloc_cost.",
            );
        }
    }

    /// ENG-153: `-1 EDIV n` has remainder `n - 1`, a buffer as large as the
    /// divisor, built from a 1-byte dividend. Run on a shared divisor, as in
    /// `DUP; PUSH int -1; EDIV`, the remainder is a fresh copy of `n` that
    /// stays live next to it, so a loop grows memory by `n` per iteration. The
    /// gas charged must cover what the run allocates, at `alloc_cost`'s rate
    /// of 5/32 milligas per byte. Before the floor, EDIV charged about 70
    /// milligas whatever the divisor's size.
    #[test]
    fn ediv_charges_for_the_remainder_it_allocates() {
        const SIZE: usize = 16 * 1024 * 1024;
        // Per-run allocations that do not scale with SIZE (stack cells, the
        // pair and option boxes, the quotient), left uncharged by the bound.
        const OVERHEAD_BYTES: u64 = 4096;
        let divisor = BigUint::from_bytes_le(&[0xffu8; SIZE]);
        for (overload, divisor) in [
            (overloads::EDiv::IntNat, V::Nat(divisor.clone())),
            (overloads::EDiv::IntInt, V::Int(BigInt::from(divisor))),
        ] {
            let mut stack = stk![divisor];
            let mut ctx = Ctx::default();
            // Built before measuring, so only the interpretation is counted.
            let prog = [
                Dup(None),
                Push(RcTypedValue::new(V::int(-1))),
                EDiv(overload),
            ];
            let gas_before = ctx.gas().milligas().unwrap();
            let bytes_before = thread_allocated_bytes();
            interpret(&prog, &mut ctx, &mut stack).unwrap();
            let bytes = thread_allocated_bytes() - bytes_before;
            let gas = u64::from(gas_before - ctx.gas().milligas().unwrap());
            assert!(
                bytes >= SIZE as u64,
                "EDIV ({overload:?}) allocated {bytes} bytes, less than the \
                 {SIZE}-byte remainder: the test no longer exercises the copy.",
            );
            let charged_bytes = bytes - OVERHEAD_BYTES;
            let min_gas = (charged_bytes >> 3) + (charged_bytes >> 5);
            assert!(
                gas >= min_gas,
                "DUP; PUSH int -1; EDIV ({overload:?}) allocated {bytes} bytes \
                 but charged {gas} milligas, below the {min_gas} milligas \
                 alloc_cost requires; floor EDIV's cost by alloc_cost.",
            );
        }
    }

    #[test]
    fn interpret_does_not_clone_the_returned_storage() {
        use Instruction as I;
        const SIZE: usize = 16 * 1024 * 1024;
        let value = RcTypedValue::new(V::String("0".repeat(SIZE)));
        let contract: ContractScript = ContractScript {
            code: Seq(vec![I::Drop(None), I::Push(value.clone()), I::Nil, I::Pair]),
            parameter: Type::Unit,
            storage: Type::String,
            annotations: HashMap::from([(
                FieldAnnotation::default(),
                (vec![], Type::Unit),
            )]),
            views: HashMap::new(),
        };
        let arena = typed_arena::Arena::new();
        let ctx = &mut Ctx::default();
        let param = ().into();
        let storage_in = "".into();
        let before = thread_allocated_bytes();
        let (_, storage) = contract
            .interpret(
                ctx,
                &arena,
                param,
                &Entrypoint::default(),
                &storage_in,
                crate::typechecker::AllowForgedLazyStorageId::No,
            )
            .unwrap();
        let allocated = thread_allocated_bytes() - before;
        assert!(
            storage.ptr_eq(&value),
            "finalization deep-copied the shared returned storage"
        );
        assert!(
            allocated < SIZE as u64,
            "interpret cloned the {SIZE}-byte returned storage ({allocated} bytes allocated)",
        );
    }

    #[test]
    fn test_int_nat() {
        let mut stack = stk![V::nat(20), V::nat(10)];
        let expected_stack = stk![V::nat(20), V::int(10)];
        let mut ctx = Ctx::default();
        assert!(interpret_one(&Int(overloads::Int::Nat), &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    #[cfg(feature = "bls")]
    fn test_int_bls12_381_fr() {
        let mut stack = stk![V::Bls12381Fr(bls::Fr::one())];
        let expected_stack = stk![V::int(1)];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Int(overloads::Int::Bls12381Fr), &mut ctx, &mut stack).is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_int_bytes() {
        fn test(input: &str, result: impl Into<BigInt>) {
            let mut stack = stk![V::Bytes(hex::decode(input).unwrap())];
            let expected_stack = stk![V::Int(result.into())];
            let mut ctx = Ctx::default();
            assert!(
                interpret_one(&Int(overloads::Int::Bytes), &mut ctx, &mut stack).is_ok()
            );
            assert_eq!(stack, expected_stack);
        }
        // checked against octez-client
        test("", 0);
        test("00", 0);
        test("0000", 0);
        test("01", 1);
        test("0001", 1);
        test("000001", 1);
        test("0100", 256);
        test("1000", 4096);
        test("f000", -4096);
        test("00f000", 61440);
        test("ff", -1);
        test("ff00", -256);
        test("00ff00", 65280);
    }

    #[test]
    fn test_nat_bytes() {
        fn test(input: &str, result: impl Into<BigUint>) {
            let mut stack = stk![V::Bytes(hex::decode(input).unwrap())];
            let expected_stack = stk![V::Nat(result.into())];
            let mut ctx = Ctx::default();
            assert!(interpret_one(&Nat, &mut ctx, &mut stack).is_ok());
            assert_eq!(stack, expected_stack);
        }
        // checked against octez-client
        test("", 0u32);
        test("00", 0u32);
        test("0000", 0u32);
        test("01", 1u32);
        test("0001", 1u32);
        test("000001", 1u32);
        test("0100", 256u32);
        test("1000", 4096u32);
        test("f000", 61440u32);
        test("ff", 255u32);
        test("ff00", 65280u32);
        test("00ff00", 65280u32);
    }

    mod bytes {
        use super::*;

        #[test]
        fn nat() {
            #[track_caller]
            fn test(result: &str, input: impl Into<BigUint>) {
                let mut stack = stk![V::Nat(input.into())];
                let expected_stack = stk![V::Bytes(hex::decode(result).unwrap())];
                let mut ctx = Ctx::default();
                assert!(interpret_one(
                    &Bytes(overloads::Bytes::Nat),
                    &mut ctx,
                    &mut stack
                )
                .is_ok());
                assert_eq!(stack, expected_stack);
            }
            // checked against octez-client
            test("", 0u32);
            test("01", 1u32);
            test("0100", 256u32);
            test("1000", 4096u32);
            test("f000", 61440u32);
            test("ff", 255u32);
            test("ff00", 65280u32);
        }

        #[test]
        fn int() {
            #[track_caller]
            fn test(result: &str, input: impl Into<BigInt>) {
                let mut stack = stk![V::Int(input.into())];
                let expected_stack = stk![V::Bytes(hex::decode(result).unwrap())];
                let mut ctx = Ctx::default();
                assert!(interpret_one(
                    &Bytes(overloads::Bytes::Int),
                    &mut ctx,
                    &mut stack
                )
                .is_ok());
                assert_eq!(stack, expected_stack);
            }
            // checked against octez-client
            test("", 0);
            test("01", 1);
            test("0100", 256);
            test("1000", 4096);
            test("f000", -4096);
            test("00f000", 61440);
            test("ff", -1);
            test("ff00", -256);
            test("00ff00", 65280);
        }
    }

    #[test]
    fn test_push() {
        let mut stack = stk![V::nat(20), V::nat(10)];
        let expected_stack = stk![V::nat(20), V::nat(10), V::nat(0)];
        let mut ctx = Ctx::default();
        assert!(
            interpret_one(&Push(RcTypedValue::new(V::nat(0))), &mut ctx, &mut stack)
                .is_ok()
        );
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_loop_0() {
        let mut stack = stk![V::nat(20), V::nat(10), V::Bool(false)];
        let expected_stack = stk![V::nat(20), V::nat(10)];
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[Loop(vec![
                Push(RcTypedValue::new(V::nat(1))),
                Add(overloads::Add::NatNat),
                Push(RcTypedValue::new(V::Bool(false)))
            ])],
            &mut ctx,
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_loop_1() {
        let mut stack = stk![V::nat(20), V::nat(10), V::Bool(true)];
        let expected_stack = stk![V::nat(20), V::nat(11)];
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[Loop(vec![
                Push(RcTypedValue::new(V::nat(1))),
                Add(overloads::Add::NatNat),
                Push(RcTypedValue::new(V::Bool(false)))
            ])],
            &mut ctx,
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_loop_many() {
        let mut stack = stk![V::nat(20), V::int(10), V::Bool(true)];
        let expected_stack = stk![V::nat(20), V::int(0)];
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[Loop(vec![
                Push(RcTypedValue::new(V::int(-1))),
                Add(overloads::Add::IntInt),
                Dup(None),
                Gt
            ])],
            &mut ctx,
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn loop_left_0() {
        let mut stack = stk![V::new_or(Or::Right(V::nat(0)))];
        let mut ctx = Ctx::default();
        assert_eq!(
            interpret(&[LoopLeft(vec![Failwith(Type::Nat)])], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![V::nat(0)])
    }

    #[test]
    fn loop_left_1() {
        let mut stack = stk![V::new_or(Or::Left(V::nat(0)))];
        let mut ctx = Ctx::default();
        assert_eq!(
            interpret(
                &[LoopLeft(vec![
                    Drop(None),
                    Push(RcTypedValue::new(V::new_or(Or::Right(V::int(1)))))
                ])],
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::int(1)])
    }

    // TODO: the current branch doesn't have LEFT and RIGHT instructions, so
    // adding a testcase for LOOP_LEFT with more than one iteration is
    // unnecessarily complicated. Left for future work.

    #[test]
    fn test_iter_list_many() {
        let mut stack = stk![
            V::List(MichelsonList::new()),
            V::List((1..5).map(V::int).collect())
        ];
        assert!(interpret(
            &[Iter(overloads::Iter::List, vec![Cons])],
            &mut Ctx::default(),
            &mut stack,
        )
        .is_ok());
        // NB: walking a list start-to-end and CONSing each element effectively
        // reverses the list.
        assert_eq!(stack, stk![V::List((1..5).rev().map(V::int).collect())]);
    }

    #[test]
    fn test_iter_list_zero() {
        let mut stack = stk![V::Unit, V::List(MichelsonList::new())];
        assert!(interpret(
            &[Iter(overloads::Iter::List, vec![Drop(None)])],
            &mut Ctx::default(),
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, stk![V::Unit]);
    }

    #[test]
    fn test_iter_set_many() {
        let mut stack = stk![
            V::List(MichelsonList::new()),
            V::Set(rc_set([V::int(1), V::int(2), V::int(3)]))
        ];
        assert!(interpret(
            &[Iter(overloads::Iter::Set, vec![Cons])],
            &mut Ctx::default(),
            &mut stack,
        )
        .is_ok());
        assert_eq!(
            stack,
            stk![V::List(
                // NB: traversing the set start-to-end, we're CONSing to a
                // list, thus the first element of the map is the last element
                // of the list.
                vec![V::int(3), V::int(2), V::int(1),].into()
            )]
        );
    }

    #[test]
    fn test_iter_set_zero() {
        let mut stack = stk![V::int(0), V::Set(RedBlackTreeSet::new())];
        assert!(interpret(
            &[Iter(
                overloads::Iter::Set,
                vec![Add(overloads::Add::IntInt)]
            )],
            &mut Ctx::default(),
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, stk![V::int(0)]);
    }

    #[test]
    fn test_iter_map_many() {
        let mut stack = stk![
            V::List(MichelsonList::new()),
            V::Map(rc_map([
                (V::int(1), V::nat(1)),
                (V::int(2), V::nat(2)),
                (V::int(3), V::nat(3)),
            ]))
        ];
        assert!(interpret(
            &[Iter(overloads::Iter::Map, vec![Cons])],
            &mut Ctx::default(),
            &mut stack,
        )
        .is_ok());
        assert_eq!(
            stack,
            stk![V::List(
                // NB: traversing the map start-to-end, we're CONSing to a
                // list, thus the first element of the map is the last element
                // of the list.
                vec![
                    V::new_pair(V::int(3), V::nat(3)),
                    V::new_pair(V::int(2), V::nat(2)),
                    V::new_pair(V::int(1), V::nat(1)),
                ]
                .into()
            )]
        );
    }

    #[test]
    fn test_iter_map_zero() {
        let mut stack = stk![V::int(0), V::Map(RedBlackTreeMap::new())];
        assert!(interpret(
            &[Iter(
                overloads::Iter::Map,
                vec![Car, Add(overloads::Add::IntInt)]
            )],
            &mut Ctx::default(),
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, stk![V::int(0)]);
    }

    #[test]
    fn test_map() {
        fn test(
            overload: overloads::Map,
            collection_length: u32,
            mut input_stack: IStack<'_>,
            expected_stack: IStack<'_>,
            expected_map_gas_cost: u32,
        ) {
            let mut ctx = Ctx::default();

            assert!(
                interpret(&[Map(overload, vec![ISome])], &mut ctx, &mut input_stack,)
                    .is_ok()
            );

            assert_eq!(input_stack, expected_stack);

            assert_eq!(
                ctx.gas().milligas().unwrap(),
                Gas::default().milligas().unwrap()
                    - expected_map_gas_cost
                    - interpret_cost::PUSH * collection_length
                    - interpret_cost::SOME * collection_length
                    - interpret_cost::INTERPRET_RET * collection_length
                    // Routing through `interpret` (the iterative driver) instead
                    // of `interpret_one` charges one extra INTERPRET_RET for the
                    // outer top-level block.
                    - interpret_cost::INTERPRET_RET
                    // The driver's `OpenMap*` arms push the accumulator
                    // frame and the body's `NextInstr` (the per-iteration
                    // re-push is done inside `run_interp_driver` and is
                    // not gas-charged — only growth pushes in `handle_step`
                    // are).
                    - interpret_cost::FRAME_PUSH * 2
            );
        }

        test(
            overloads::Map::List,
            3,
            stk![V::List((1..=3).map(V::int).collect())],
            stk![V::List(
                (1..=3).map(|i| V::new_option(Some(V::int(i)))).collect()
            )],
            interpret_cost::MAP_LIST,
        );

        test(
            overloads::Map::Option,
            1,
            stk![V::new_option(Some(V::int(1)))],
            stk![V::new_option(Some(V::new_option(Some(V::int(1)))))],
            interpret_cost::MAP_OPTION_SOME,
        );

        test(
            overloads::Map::Map,
            2,
            stk![V::Map(rc_map([
                (V::int(1), V::String("a".into())),
                (V::int(2), V::String("b".into()))
            ]))],
            stk![V::Map(rc_map([
                (
                    V::int(1),
                    V::new_option(Some(V::new_pair(V::int(1), V::String("a".into()))))
                ),
                (
                    V::int(2),
                    V::new_option(Some(V::new_pair(V::int(2), V::String("b".into()))))
                )
            ]))],
            interpret_cost::MAP_MAP
                + interpret_cost::map_update(&V::int(1), 0).unwrap()
                + interpret_cost::map_update(&V::int(2), 1).unwrap(),
        );
    }

    #[test]
    fn test_map_empty_collection() {
        fn test(overload: overloads::Map, mut stack: IStack<'_>) {
            let expected_stack = stack.clone();
            assert!(interpret(
                &[Map(overload, vec![ISome])],
                &mut Ctx::default(),
                &mut stack,
            )
            .is_ok());
            assert_eq!(stack, expected_stack);
        }

        test(overloads::Map::List, stk![V::List(MichelsonList::new())]);
        test(overloads::Map::Option, stk![V::new_option(None)]);
        test(overloads::Map::Map, stk![V::Map(RedBlackTreeMap::new())]);
    }

    #[test]
    fn test_map_in_order() {
        fn test(
            overload: overloads::Map,
            mut input_stack: IStack<'_>,
            expected_stack: IStack<'_>,
        ) {
            assert!(interpret(
                &[Map(overload, vec![Cons, Unit])],
                &mut Ctx::default(),
                &mut input_stack,
            )
            .is_ok());
            assert_eq!(input_stack, expected_stack);
        }

        // Lists are expected to be iterated from head to tail.
        test(
            overloads::Map::List,
            stk![
                V::List(MichelsonList::new()),
                V::List(vec![V::int(1), V::int(2)].into())
            ],
            stk![
                V::List(vec![V::int(2), V::int(1)].into()),
                V::List(vec![V::Unit, V::Unit].into())
            ],
        );

        // Maps are expected to be iterated in increasing order of keys.
        test(
            overloads::Map::Map,
            stk![
                V::List(MichelsonList::new()),
                V::Map(rc_map([
                    (V::int(1), V::String("a".into())),
                    (V::int(2), V::String("b".into()))
                ]))
            ],
            stk![
                V::List(
                    vec![
                        V::new_pair(V::int(2), V::String("b".into())),
                        V::new_pair(V::int(1), V::String("a".into()))
                    ]
                    .into()
                ),
                V::Map(rc_map([(V::int(1), V::Unit), (V::int(2), V::Unit)]))
            ],
        );
    }

    #[test]
    fn test_map_can_modify_underlying_stack() {
        let mut stack = stk![V::Bool(true), V::List(vec![V::Unit].into())];
        let expected_stack = stk![V::Bool(false), V::List(vec![V::Unit].into())];
        assert!(interpret(
            &[Map(
                overloads::Map::List,
                vec![Dip(None, vec![Not(overloads::Not::Bool)])]
            )],
            &mut Ctx::default(),
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_map_carry_over() {
        // At the end of each iteration, the current stack is expected to carry over to the next iteration.
        //
        // In other words: each iteration does not run on a clone of the original stack;
        // it runs on the stack from the previous iteration.
        let mut stack = stk![V::int(0), V::List(vec![V::int(1), V::int(2)].into())];
        let expected_stack = stk![V::int(3), V::List(vec![V::Unit, V::Unit].into())];
        assert!(interpret(
            &[Map(
                overloads::Map::List,
                vec![Add(overloads::Add::IntInt), Unit]
            )],
            &mut Ctx::default(),
            &mut stack,
        )
        .is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_swap() {
        let mut stack = stk![V::nat(20), V::int(10)];
        let expected_stack = stk![V::int(10), V::nat(20)];
        let mut ctx = Ctx::default();
        assert!(interpret_one(&Swap, &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_failwith() {
        assert_eq!(
            interpret_one(
                &Failwith(Type::Nat),
                &mut Ctx::default(),
                &mut stk![V::nat(20)]
            ),
            // `20` in binary Micheline: the integer tag, then its zarith. Its
            // type `nat`: the tag of a primitive without arguments, then the
            // code of `nat`.
            Err(InterpretError::FailedWith {
                ty: MichelineBytes(vec![0x03, 0x62]),
                with: MichelineBytes(vec![0x00, 0x14])
            })
        );
    }

    /// When the binary Micheline of the value and of its type takes more than
    /// the cap, `FAILWITH` reports a placeholder of type `string` instead of
    /// the value. At the cap, it reports the value.
    #[test]
    fn failwith_above_the_cap_reports_a_placeholder() {
        let encode = |m: Micheline| m.encode(&mut Gas::default()).unwrap().unwrap();
        let bytes_ty = encode(Micheline::prim0_uncarbonated(Prim::bytes));
        let run = |len: usize| {
            interpret_one(
                &Failwith(Type::Bytes),
                &mut Ctx::default(),
                &mut stk![V::Bytes(vec![0xab; len])],
            )
            .unwrap_err()
        };
        // The bytes value in binary Micheline: a tag, a 4-byte length, then
        // the bytes.
        let len =
            crate::bounded_fmt::MAX_INTERPRET_ERROR_RENDER_BYTES - bytes_ty.len() - 5;
        assert_eq!(
            run(len),
            InterpretError::FailedWith {
                ty: MichelineBytes(bytes_ty),
                with: MichelineBytes(encode(Micheline::Bytes(vec![0xab; len]))),
            }
        );
        assert_eq!(
            run(len + 1),
            InterpretError::FailedWith {
                ty: MichelineBytes(FAILWITH_PLACEHOLDER_TYPE_BYTES.to_vec()),
                with: MichelineBytes(FAILWITH_PLACEHOLDER_BYTES.to_vec()),
            }
        );
    }

    #[test]
    fn failed_with_string_is_the_failwith_of_the_string() {
        let s = "authenticator: last_key";
        assert_eq!(
            interpret_one(
                &Failwith(Type::String),
                &mut Ctx::default(),
                &mut stk![V::String(s.to_string())],
            )
            .unwrap_err(),
            InterpretError::failed_with_string(s)
        );
    }

    /// The constant bytes of the `FAILWITH` placeholder are the binary
    /// Micheline of the string "FAILWITH value too large" and of the type
    /// `string`.
    #[test]
    fn failwith_placeholder_bytes_are_its_binary_micheline() {
        let encode = |m: Micheline| m.encode(&mut Gas::default()).unwrap().unwrap();
        assert_eq!(
            FAILWITH_PLACEHOLDER_BYTES,
            encode(Micheline::String("FAILWITH value too large".to_owned()))
        );
        assert_eq!(
            FAILWITH_PLACEHOLDER_TYPE_BYTES,
            encode(Micheline::prim0_uncarbonated(Prim::string))
        );
    }

    /// BB-118: a `FAILWITH` on a large number must not convert it to decimal,
    /// which is quadratic and not metered. The payload is the binary Micheline
    /// of the number, encoded in linear time under gas, and the `Debug` text
    /// of the error shows its hex, bounded by the render cap.
    #[test]
    fn failwith_large_number_is_not_rendered_in_decimal() {
        use crate::bounded_fmt::{
            debug_bounded, MAX_INTERPRET_ERROR_RENDER_BYTES as CAP, TRUNCATION_SUFFIX,
        };
        // About 37 KiB of zarith: large enough for a slow decimal conversion,
        // and below the cap above which FAILWITH reports a placeholder.
        let n = BigUint::from(1u8) << (256 * 1024_usize);
        // The types in binary Micheline: the tag of a primitive without
        // arguments, then the code of `nat` or `int`.
        for (ty, ty_bytes, v, i) in [
            (
                Type::Nat,
                vec![0x03, 0x62],
                V::Nat(n.clone()),
                BigInt::from(n.clone()),
            ),
            (
                Type::Int,
                vec![0x03, 0x5b],
                V::Int(-BigInt::from(n.clone())),
                -BigInt::from(n),
            ),
        ] {
            let err =
                interpret_one(&Failwith(ty.clone()), &mut Ctx::default(), &mut stk![v])
                    .unwrap_err();
            let expected = Micheline::Int(i)
                .encode(&mut Gas::default())
                .unwrap()
                .unwrap();
            assert_eq!(
                err,
                InterpretError::FailedWith {
                    ty: MichelineBytes(ty_bytes),
                    with: MichelineBytes(expected),
                }
            );
            let rendered = debug_bounded(&err, CAP);
            assert!(
                rendered.starts_with("FailedWith { ty: 0x"),
                "{}",
                &rendered[..rendered.len().min(80)]
            );
            assert!(rendered.len() <= CAP + TRUNCATION_SUFFIX.len());
        }
    }

    /// Unparsing and encoding the `FAILWITH` payload are charged: with less
    /// gas than they cost, `FAILWITH` returns `OutOfGas` instead of
    /// `FailedWith`.
    #[test]
    fn failwith_out_of_gas_while_unparsing() {
        let payload = || {
            V::List(MichelsonList::from(
                (0..1000).map(V::int).collect::<Vec<_>>(),
            ))
        };
        let ty = Type::new_list(Type::Int);
        let run = |milligas: u32| {
            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(milligas);
            let res =
                interpret_one(&Failwith(ty.clone()), &mut ctx, &mut stk![payload()]);
            (res, ctx.gas.milligas().unwrap_or(0))
        };
        let full = Gas::default().milligas().unwrap();
        let (res, left) = run(full);
        assert!(
            matches!(res, Err(InterpretError::FailedWith { .. })),
            "{res:?}"
        );
        let cost = full - left;
        assert!(cost > 0, "unparsing the payload must be charged");
        assert!(matches!(
            run(cost).0,
            Err(InterpretError::FailedWith { .. })
        ));
        assert_eq!(run(cost - 1).0, Err(InterpretError::OutOfGas));
    }

    #[test]
    fn push_string_value() {
        let mut stack = Stack::new();
        assert_eq!(
            interpret(
                &[Push(RcTypedValue::new(V::String("foo".to_owned())))],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::String("foo".to_owned())]);
    }

    #[test]
    fn push_unit_value() {
        let mut stack = Stack::new();
        assert_eq!(
            interpret(
                &[Push(RcTypedValue::new(V::Unit))],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::Unit]);
    }

    #[test]
    fn unit_instruction() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        assert!(interpret(&[Unit], &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, stk![V::Unit]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::UNIT
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn push_pair() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[Push(RcTypedValue::new(V::new_pair(
                V::int(-5),
                V::new_pair(V::nat(3), V::Bool(false))
            )))],
            &mut ctx,
            &mut stack
        )
        .is_ok());
        assert_eq!(
            stack,
            stk![V::new_pair(
                V::int(-5),
                V::new_pair(V::nat(3), V::Bool(false))
            )]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::PUSH
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn push_option() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[Push(RcTypedValue::new(V::new_option(Some(V::int(-5)))))],
            &mut ctx,
            &mut stack
        )
        .is_ok());
        assert_eq!(stack, stk![V::new_option(Some(V::int(-5)))]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::PUSH
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn car() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[
                Push(RcTypedValue::new(V::new_pair(
                    V::int(-5),
                    V::new_pair(V::nat(3), V::Bool(false))
                ))),
                Car
            ],
            &mut ctx,
            &mut stack
        )
        .is_ok());
        assert_eq!(stack, stk![V::int(-5)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::PUSH
                - interpret_cost::CAR
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn cdr() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        assert!(interpret(
            &[
                Push(RcTypedValue::new(V::new_pair(
                    V::new_pair(V::nat(3), V::Bool(false)),
                    V::int(-5),
                ))),
                Cdr
            ],
            &mut ctx,
            &mut stack
        )
        .is_ok());
        assert_eq!(stack, stk![V::int(-5)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::PUSH
                - interpret_cost::CDR
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn pair() {
        let mut stack = stk![V::nat(42), V::Bool(false)]; // NB: bool is top
        assert!(interpret(&[Pair], &mut Ctx::default(), &mut stack).is_ok());
        assert_eq!(stack, stk![V::new_pair(V::Bool(false), V::nat(42))]);
    }

    #[test]
    fn pair_n_3() {
        let mut stack =
            stk![V::String("foo".into()), V::Unit, V::nat(42), V::Bool(false)]; // NB: bool is top
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&PairN(3), ctx, &mut stack), Ok(()));
        assert_eq!(
            stack,
            stk![
                V::String("foo".into()),
                V::new_pair(V::Bool(false), V::new_pair(V::nat(42), V::Unit))
            ]
        );
        assert!(ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap())
    }

    #[test]
    fn pair_n_4() {
        let mut stack =
            stk![V::String("foo".into()), V::Unit, V::nat(42), V::Bool(false)]; // NB: bool is top
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&PairN(4), ctx, &mut stack), Ok(()));
        assert_eq!(
            stack,
            stk![V::new_pair(
                V::Bool(false),
                V::new_pair(V::nat(42), V::new_pair(V::Unit, V::String("foo".into())))
            )]
        );
        assert!(ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap())
    }

    #[test]
    fn unpair() {
        let mut stack = stk![V::new_pair(V::Bool(false), V::nat(42))];
        assert!(interpret(&[Unpair], &mut Ctx::default(), &mut stack).is_ok());
        assert_eq!(stack, stk![V::nat(42), V::Bool(false)]);
    }

    #[test]
    fn unpair_n_3() {
        let mut stack = stk![V::new_pair(
            V::Bool(false),
            V::new_pair(V::nat(42), V::new_pair(V::Unit, V::String("foo".into())))
        )];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&UnpairN(3), ctx, &mut stack), Ok(()));
        assert_eq!(
            stack,
            stk![
                V::new_pair(V::Unit, V::String("foo".into())),
                V::nat(42),
                V::Bool(false)
            ],
        );
        assert!(ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap())
    }

    #[test]
    fn unpair_n_4() {
        let mut stack = stk![V::new_pair(
            V::Bool(false),
            V::new_pair(V::nat(42), V::new_pair(V::Unit, V::String("foo".into())))
        )];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&UnpairN(4), ctx, &mut stack), Ok(()));
        assert_eq!(
            stack,
            stk![V::String("foo".into()), V::Unit, V::nat(42), V::Bool(false)],
        );
        assert!(ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap())
    }

    /// Regression for L2-1434 (UNPAIR n): pre-fix `fn fill` recursed one
    /// Rust frame per pair level, so `UNPAIR (N+1)` on a depth-N right-comb
    /// value reliably overflowed the kernel's ~1 MiB Rust stack around
    /// N ≈ 100 (well below `u16::MAX` and within an operation's gas
    /// budget). With the iterative spine walk depth is bounded by gas only.
    /// 60_000 fits in `u16` and dwarfs the pre-fix overflow threshold.
    #[test]
    fn unpair_n_deep_does_not_overflow() {
        use std::thread;
        const DEPTH: u16 = 60_000;
        thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                let mut deep = V::Unit;
                for _ in 0..DEPTH {
                    deep = V::new_pair(V::Unit, deep);
                }
                let mut stack = stk![deep];
                let ctx = &mut Ctx::default();
                ctx.gas = crate::gas::Gas::new(u32::MAX);
                interpret_one(&UnpairN(DEPTH + 1), ctx, &mut stack)
                    .expect("deep UnpairN must walk the spine iteratively");
                assert_eq!(stack.len(), DEPTH as usize + 1);
            })
            .unwrap()
            .join()
            .expect("worker joined");
    }

    #[test]
    fn pair_car() {
        let mut stack = stk![V::nat(42), V::Bool(false)]; // NB: bool is top
        assert!(interpret(&[Pair, Car], &mut Ctx::default(), &mut stack).is_ok());
        assert_eq!(stack, stk![V::Bool(false)]);
    }

    #[test]
    fn pair_cdr() {
        let mut stack = stk![V::nat(42), V::Bool(false)]; // NB: bool is top
        assert!(interpret(&[Pair, Cdr], &mut Ctx::default(), &mut stack).is_ok());
        assert_eq!(stack, stk![V::nat(42)]);
    }

    #[test]
    fn if_none_1() {
        let code = vec![IfNone(vec![Push(RcTypedValue::new(V::int(5)))], vec![])];
        // with Some
        let mut stack = stk![V::new_option(Some(V::int(42)))];
        let mut ctx = Ctx::default();
        assert_eq!(interpret(&code, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::int(42)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::IF_NONE
                - interpret_cost::FRAME_PUSH
                - interpret_cost::INTERPRET_RET * 2
        );
    }

    #[test]
    fn if_none_2() {
        let code = vec![IfNone(vec![Push(RcTypedValue::new(V::int(5)))], vec![])];
        // with None
        let mut stack = stk![V::new_option(None)];
        let mut ctx = Ctx::default();
        assert_eq!(interpret(&code, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::int(5)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::IF_NONE
                - interpret_cost::PUSH
                - interpret_cost::FRAME_PUSH
                - interpret_cost::INTERPRET_RET * 2
        );
    }

    #[test]
    fn if_cons_cons() {
        let code = vec![IfCons(
            vec![Swap, Drop(None)],
            vec![Push(RcTypedValue::new(V::int(0)))],
        )];
        let mut stack = stk![V::List(vec![V::int(1), V::int(2)].into())];
        let mut ctx = Ctx::default();
        assert_eq!(interpret(&code, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::int(1)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::IF_CONS
                - interpret_cost::SWAP
                - interpret_cost::DROP
                - interpret_cost::FRAME_PUSH
                - interpret_cost::INTERPRET_RET * 2
        );
    }

    #[test]
    fn if_cons_nil() {
        let code = vec![IfCons(
            vec![Swap, Drop(None)],
            vec![Push(RcTypedValue::new(V::int(0)))],
        )];
        let mut stack = stk![V::List(MichelsonList::new())];
        let mut ctx = Ctx::default();
        assert_eq!(interpret(&code, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::int(0)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::IF_CONS
                - interpret_cost::PUSH
                - interpret_cost::FRAME_PUSH
                - interpret_cost::INTERPRET_RET * 2
        );
    }

    #[test]
    fn if_left_left() {
        let code = vec![IfLeft(
            vec![],
            vec![Drop(None), Push(RcTypedValue::new(V::int(0)))],
        )];
        let mut stack = stk![V::new_or(or::Or::Left(V::int(1)))];
        let mut ctx = Ctx::default();
        assert_eq!(interpret(&code, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::int(1)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::IF_LEFT
                - interpret_cost::FRAME_PUSH
                - interpret_cost::INTERPRET_RET * 2
        );
    }

    #[test]
    fn if_left_right() {
        let code = vec![IfLeft(
            vec![],
            vec![Drop(None), Push(RcTypedValue::new(V::int(0)))],
        )];
        let mut stack = stk![V::new_or(or::Or::Right(V::Unit))];
        let mut ctx = Ctx::default();
        assert_eq!(interpret(&code, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::int(0)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::IF_LEFT
                - interpret_cost::DROP
                - interpret_cost::PUSH
                - interpret_cost::FRAME_PUSH
                - interpret_cost::INTERPRET_RET * 2
        );
    }

    #[test]
    fn some() {
        let mut stack = stk![V::int(5)];
        let mut ctx = Ctx::default();
        assert!(interpret(&[ISome], &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, stk![V::new_option(Some(V::int(5)))]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::SOME
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn none() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        assert!(interpret(&[Instruction::None], &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, stk![V::new_option(None)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::NONE
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn compare() {
        macro_rules! test {
            ($expr:tt, $res:tt) => {
                let mut stack: IStack<'_> = stk!$expr;
                let mut cost_gas = Gas::default();
                interpret_cost::compare(&mut cost_gas, stack.get(0).unwrap().as_ref(), stack.get(1).unwrap().as_ref())
                    .unwrap();
                let expected_cost = (Gas::default().milligas().unwrap()
                    - cost_gas.milligas().unwrap())
                    + interpret_cost::INTERPRET_RET;
                let mut ctx = Ctx::default();
                assert!(interpret(&[Compare], &mut ctx, &mut stack).is_ok());
                assert_eq!(stack, stk!$res);
                assert_eq!(ctx.gas().milligas().unwrap(), Gas::default().milligas().unwrap() - expected_cost);
            };
        }
        test!([V::int(5), V::int(6)], [V::int(1)]);
        test!([V::int(5), V::int(5)], [V::int(0)]);
        test!([V::int(6), V::int(5)], [V::int(-1)]);
        test!([V::Bool(true), V::Bool(false)], [V::int(-1)]);
        test!([V::Bool(true), V::Bool(true)], [V::int(0)]);
        test!([V::Bool(false), V::Bool(true)], [V::int(1)]);
        test!([V::Bool(false), V::Bool(false)], [V::int(0)]);
        test!(
            [V::String("foo".to_owned()), V::String("bar".to_owned())],
            [V::int(-1)]
        );
        test!([V::Unit, V::Unit], [V::int(0)]);
        test!(
            [V::new_option(Some(V::int(5))), V::Option(None)],
            [V::int(-1)]
        );
    }

    #[test]
    fn compare_signature_same_bytes_distinct_variant() {
        use crate::ast::Signature;
        let edsig = Signature::from_base58_check(
            "edsigtj8LhbJ2B3qhZvqzA49raG65dydFcWZW9b9L7ntF3bb29zxaBFFL8SM1jeBUY66hG122znyVA4wpzLdwxcNZwSK3Szu7iD",
        )
        .unwrap();
        let unknown = Signature::try_from(
            hex::decode("568722d9942f516ab369e7803b5646775459ef93080842400354cb638800861bb051509fcef5ad6940ba38af3697d09f1be5be829b8f6f50610ef28606755d0e")
                .unwrap(),
        )
        .unwrap();
        let mut stack = stk![V::Signature(edsig), V::Signature(unknown)];
        let mut ctx = Ctx::default();
        assert!(interpret(&[Compare], &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, stk![V::int(0)]);
    }

    #[test]
    fn amount() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        ctx.amount = 100500;
        assert_eq!(interpret(&[Amount], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::Mutez(100500)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::INTERPRET_RET
                - interpret_cost::AMOUNT,
        )
    }

    #[test]
    fn push_int_list() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        assert_eq!(
            interpret(
                &[Push(RcTypedValue::new(V::List(
                    vec![V::int(1), V::int(2), V::int(3),].into()
                )))],
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![V::List(vec![V::int(1), V::int(2), V::int(3),].into())]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::PUSH
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn nil() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        assert_eq!(interpret(&[Nil], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::List(MichelsonList::new())]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::NIL
                - interpret_cost::INTERPRET_RET,
        )
    }

    #[test]
    fn cons() {
        let mut stack = stk![V::List(vec![V::int(321)].into()), V::int(123)];
        let mut ctx = Ctx::default();
        assert_eq!(interpret(&[Cons], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::List(vec![V::int(123), V::int(321)].into())]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::CONS
                - interpret_cost::INTERPRET_RET,
        )
    }

    #[test]
    fn push_map() {
        let mut stack = Stack::new();
        let mut ctx = Ctx::default();
        let map = rc_map([
            (V::int(1), V::String("foo".to_owned())),
            (V::int(2), V::String("bar".to_owned())),
        ]);
        assert_eq!(
            interpret(
                &[Push(RcTypedValue::new(V::Map(map.clone())))],
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::Map(map)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::PUSH
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn get_map() {
        let mut ctx = Ctx::default();
        let map = rc_map([
            (V::int(1), V::String("foo".to_owned())),
            (V::int(2), V::String("bar".to_owned())),
        ]);
        let mut stack = stk![V::Map(map), V::int(1)];
        assert_eq!(
            interpret(&[Get(overloads::Get::Map)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![V::new_option(Some(V::String("foo".to_owned())))]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_get(&V::int(1), 2).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn get_big_map() {
        // overlay semantics are tested in big_map module, here we only check
        // the interpreter works
        let mut ctx = Ctx::default();
        ctx.big_map_storage = InMemoryLazyStorage::new();
        let big_map_id = ctx
            .big_map_storage
            .big_map_new(&Type::Int, &Type::String, false)
            .unwrap();
        ctx.big_map_storage
            .big_map_update(
                &big_map_id,
                TypedValue::int(1),
                Some(TypedValue::String("foo".to_owned())),
            )
            .unwrap();
        let content = big_map::BigMapContent::FromId(big_map::BigMapFromId {
            id: big_map_id,
            overlay: big_map::overlay_entries([(
                TypedValue::int(2),
                Some(TypedValue::String("bar".to_owned())),
            )]),
        });
        let big_map = BigMap {
            content,
            key_type: Type::Int,
            value_type: Type::String,
        };
        let mut stack = stk![TypedValue::BigMap(big_map), TypedValue::int(1)];
        assert_eq!(
            interpret_one(&Get(overloads::Get::BigMap), &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![TypedValue::new_option(Some(TypedValue::String(
                "foo".to_owned()
            )))]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_get(&TypedValue::int(1), 1).unwrap()
        );
    }

    #[test]
    fn get_map_none() {
        let mut ctx = Ctx::default();
        let map = rc_map([
            (V::int(1), V::String("foo".to_owned())),
            (V::int(2), V::String("bar".to_owned())),
        ]);
        let mut stack = stk![V::Map(map), V::int(100500)];
        assert_eq!(
            interpret(&[Get(overloads::Get::Map)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![V::Option(None)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_get(&V::int(100500), 2).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    mod get_n {
        use super::*;

        #[track_caller]
        fn check(n: u16, val: TypedValue, field_val: TypedValue) {
            let mut stack = stk![val];
            assert_eq!(
                interpret_one(&GetN(n), &mut Ctx::default(), &mut stack),
                Ok(())
            );
            assert_eq!(stack, stk![field_val])
        }

        #[test]
        fn ok_0() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(0, val.clone(), val);
        }

        #[test]
        fn ok_1() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(1, val, V::int(1));
        }

        #[test]
        fn ok_2() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(2, val, V::new_pair(V::int(3), V::int(4)));
        }

        #[test]
        fn ok_3() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(3, val, V::int(3));
        }

        #[test]
        fn ok_4() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(4, val, V::int(4));
        }
    }

    mod update_n {
        use super::*;

        #[track_caller]
        fn check(n: u16, val: TypedValue, new_val: TypedValue) {
            let mut stack = stk![val, TypedValue::nat(100500)];
            assert_eq!(
                interpret_one(&UpdateN(n), &mut Ctx::default(), &mut stack),
                Ok(())
            );
            assert_eq!(stack, stk![new_val])
        }

        #[test]
        fn ok_0() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(0, val, V::nat(100500));
        }

        #[test]
        fn ok_1() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(
                1,
                val,
                V::new_pair(V::nat(100500), V::new_pair(V::int(3), V::int(4))),
            );
        }

        #[test]
        fn ok_2() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(2, val, V::new_pair(V::int(1), V::nat(100500)));
        }

        #[test]
        fn ok_3() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(
                3,
                val,
                V::new_pair(V::int(1), V::new_pair(V::nat(100500), V::int(4))),
            );
        }

        #[test]
        fn ok_4() {
            let val = V::new_pair(V::int(1), V::new_pair(V::int(3), V::int(4)));
            check(
                4,
                val,
                V::new_pair(V::int(1), V::new_pair(V::int(3), V::nat(100500))),
            );
        }
    }

    #[test]
    fn mem_map() {
        let mut ctx = Ctx::default();
        let map = rc_map([
            (TypedValue::int(1), TypedValue::String("foo".to_owned())),
            (TypedValue::int(2), TypedValue::String("bar".to_owned())),
        ]);
        let mut stack = stk![TypedValue::Map(map), TypedValue::int(1)];
        assert_eq!(
            interpret(&[Mem(overloads::Mem::Map)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Bool(true)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_mem(&TypedValue::int(1), 2).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn mem_big_map() {
        let mut ctx = Ctx::default();
        let big_map_id = ctx
            .big_map_storage
            .big_map_new(&Type::Int, &Type::String, false)
            .unwrap();
        let entries = [
            (
                TypedValue::int(1),
                Some(TypedValue::String("foo".to_owned())),
            ),
            (
                TypedValue::int(2),
                Some(TypedValue::String("bar".to_owned())),
            ),
        ];
        ctx.big_map_storage
            .big_map_bulk_update(
                &big_map_id,
                entries.iter().map(|(k, v)| (k, v.as_ref())),
            )
            .unwrap();
        let content = big_map::BigMapContent::FromId(big_map::BigMapFromId {
            id: big_map_id,
            overlay: RedBlackTreeMap::new(),
        });
        let big_map = BigMap {
            content,
            key_type: Type::Int,
            value_type: Type::String,
        };
        let mut stack = stk![TypedValue::BigMap(big_map), TypedValue::int(1)];
        assert_eq!(
            interpret_one(&Mem(overloads::Mem::BigMap), &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Bool(true)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_mem(&TypedValue::int(1), 0).unwrap()
        );
    }

    #[test]
    fn mem_map_absent() {
        let mut ctx = Ctx::default();
        let map = rc_map([
            (TypedValue::int(1), TypedValue::String("foo".to_owned())),
            (TypedValue::int(2), TypedValue::String("bar".to_owned())),
        ]);
        let mut stack = stk![TypedValue::Map(map), TypedValue::int(100500)];
        assert_eq!(
            interpret(&[Mem(overloads::Mem::Map)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Bool(false)]);
    }

    #[test]
    fn mem_set() {
        let mut ctx = Ctx::default();
        let set = rc_set([TypedValue::int(1), TypedValue::int(2)]);
        let mut stack = stk![TypedValue::Set(set), TypedValue::int(1)];
        assert_eq!(
            interpret(&[Mem(overloads::Mem::Set)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Bool(true)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::set_mem(&TypedValue::int(1), 2).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn mem_set_absent() {
        let mut ctx = Ctx::default();
        let set = rc_set([TypedValue::int(1), TypedValue::int(2)]);
        let mut stack = stk![TypedValue::Set(set), TypedValue::int(100500)];
        assert_eq!(
            interpret(&[Mem(overloads::Mem::Set)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Bool(false)]);
    }

    #[test]
    fn empty_set() {
        let mut ctx = Ctx::default();
        let mut stack = Stack::new();
        assert_eq!(interpret(&[EmptySet], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![TypedValue::Set(RedBlackTreeSet::new())]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::EMPTY_SET
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn empty_map() {
        let mut ctx = Ctx::default();
        let mut stack = Stack::new();
        assert_eq!(interpret(&[EmptyMap], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![TypedValue::Map(RedBlackTreeMap::new())]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::EMPTY_MAP
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn empty_big_map() {
        let mut ctx = Ctx::default();
        let mut stack = Stack::new();
        assert_eq!(
            interpret_one(&EmptyBigMap(Type::Int, Type::Unit), &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![TypedValue::BigMap(BigMap::empty(Type::Int, Type::Unit))]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap() - interpret_cost::EMPTY_BIG_MAP
        );
    }

    #[test]
    fn update_set_insert() {
        let mut ctx = Ctx::default();
        let set = RedBlackTreeSet::new();
        let mut stack = stk![
            TypedValue::Set(set),
            TypedValue::Bool(true),
            TypedValue::int(1)
        ];
        assert_eq!(
            interpret(&[Update(overloads::Update::Set)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Set(rc_set([TypedValue::int(1)])),]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::set_update(&TypedValue::int(1), 0).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn update_set_remove() {
        let mut ctx = Ctx::default();
        let set = rc_set([TypedValue::int(1)]);
        let mut stack = stk![
            TypedValue::Set(set),
            TypedValue::Bool(false),
            TypedValue::int(1)
        ];
        assert_eq!(
            interpret(&[Update(overloads::Update::Set)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Set(RedBlackTreeSet::new())]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::set_update(&TypedValue::int(1), 1).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn update_set_insert_when_exists() {
        let mut ctx = Ctx::default();
        let set = rc_set([TypedValue::int(1)]);
        let mut stack = stk![
            TypedValue::Set(set.clone()),
            TypedValue::Bool(true),
            TypedValue::int(1)
        ];
        assert_eq!(
            interpret(&[Update(overloads::Update::Set)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Set(set)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::set_update(&TypedValue::int(1), 1).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn update_set_remove_when_absent() {
        let mut ctx = Ctx::default();
        let mut stack = stk![
            TypedValue::Set(RedBlackTreeSet::new()),
            TypedValue::Bool(false),
            TypedValue::int(1)
        ];
        assert_eq!(
            interpret(&[Update(overloads::Update::Set)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Set(RedBlackTreeSet::new())]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::set_update(&TypedValue::int(1), 0).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn update_map_insert() {
        let mut ctx = Ctx::default();
        let map = RedBlackTreeMap::new();
        let mut stack = stk![
            V::Map(map),
            V::new_option(Some(V::String("foo".to_owned()))),
            V::int(1)
        ];
        assert_eq!(
            interpret(&[Update(overloads::Update::Map)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![V::Map(rc_map([(V::int(1), V::String("foo".to_owned()))])),]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_update(&V::int(1), 0).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn update_map_update() {
        let mut ctx = Ctx::default();
        let map = rc_map([(V::int(1), V::String("bar".to_owned()))]);
        let mut stack = stk![
            V::Map(map),
            V::new_option(Some(V::String("foo".to_owned()))),
            V::int(1)
        ];
        assert_eq!(
            interpret(&[Update(overloads::Update::Map)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![V::Map(rc_map([(V::int(1), V::String("foo".to_owned()))])),]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_update(&V::int(1), 1).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn update_map_remove() {
        let mut ctx = Ctx::default();
        let map = rc_map([(V::int(1), V::String("bar".to_owned()))]);
        let mut stack = stk![V::Map(map), V::new_option(None), V::int(1)];
        assert_eq!(
            interpret(&[Update(overloads::Update::Map)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![V::Map(RedBlackTreeMap::new())]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_update(&V::int(1), 1).unwrap()
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn size_string() {
        let mut ctx = Ctx::default();
        let mut stack = stk![TypedValue::String("abc".into())];
        assert_eq!(
            interpret(&[Size(overloads::Size::String)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::nat(3)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::SIZE_STRING
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn size_bytes() {
        let mut ctx = Ctx::default();
        let mut stack = stk![TypedValue::Bytes(b"abc".to_vec())];
        assert_eq!(
            interpret(&[Size(overloads::Size::Bytes)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::nat(3)]);
    }

    #[test]
    fn size_list() {
        let mut ctx = Ctx::default();
        let list = (1..=3).map(TypedValue::nat).collect();
        let mut stack = stk![TypedValue::List(list)];
        assert_eq!(
            interpret(&[Size(overloads::Size::List)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::nat(3)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::SIZE_LIST
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn size_set() {
        let mut ctx = Ctx::default();
        let set = rc_set((1..=3).map(TypedValue::nat));
        let mut stack = stk![TypedValue::Set(set)];
        assert_eq!(
            interpret(&[Size(overloads::Size::Set)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::nat(3)]);
    }

    #[test]
    fn size_map() {
        let mut ctx = Ctx::default();
        let map = rc_map([
            (TypedValue::nat(1), TypedValue::nat(1)),
            (TypedValue::nat(2), TypedValue::nat(2)),
        ]);
        let mut stack = stk![TypedValue::Map(map)];
        assert_eq!(
            interpret(&[Size(overloads::Size::Map)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::nat(2)]);
    }

    #[test]
    fn get_and_update_map_insert() {
        let mut ctx = Ctx::default();
        let map = RedBlackTreeMap::new();
        let mut stack = stk![
            V::Map(map),
            V::new_option(Some(V::String("foo".to_owned()))),
            V::int(1)
        ];
        assert_eq!(
            interpret_one(
                &GetAndUpdate(overloads::GetAndUpdate::Map),
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![
                V::Map(rc_map([(V::int(1), V::String("foo".to_owned()))])),
                V::new_option(None),
            ]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_get_and_update(&V::int(1), 0).unwrap()
        );
    }

    #[test]
    fn get_and_update_map_update() {
        let mut ctx = Ctx::default();
        let map = rc_map([(V::int(1), V::String("bar".to_owned()))]);
        let mut stack = stk![
            V::Map(map),
            V::new_option(Some(V::String("foo".to_owned()))),
            V::int(1)
        ];
        assert_eq!(
            interpret_one(
                &GetAndUpdate(overloads::GetAndUpdate::Map),
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![
                V::Map(rc_map([(V::int(1), V::String("foo".to_owned()))])),
                V::new_option(Some(V::String("bar".into())))
            ]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_get_and_update(&V::int(1), 1).unwrap()
        );
    }

    #[test]
    fn get_and_update_map_remove() {
        let mut ctx = Ctx::default();
        let map = rc_map([(V::int(1), V::String("bar".to_owned()))]);
        let mut stack = stk![V::Map(map), V::new_option(None), V::int(1)];
        assert_eq!(
            interpret_one(
                &GetAndUpdate(overloads::GetAndUpdate::Map),
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![
                V::Map(RedBlackTreeMap::new()),
                V::new_option(Some(V::String("bar".into()))),
            ]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::map_get_and_update(&V::int(1), 1).unwrap()
        );
    }

    #[test]
    fn update_big_map() {
        fn check<'a>(
            content: impl IntoIterator<Item = (TypedValue<'a>, Option<TypedValue<'a>>)>,
            overlay: impl IntoIterator<Item = (TypedValue<'a>, Option<TypedValue<'a>>)>,
            new_value: Option<TypedValue<'a>>,
            result: impl IntoIterator<Item = (TypedValue<'a>, Option<TypedValue<'a>>)>,
        ) {
            let mut ctx = Ctx::default();
            let id = ctx
                .big_map_storage
                .big_map_new(&Type::Int, &Type::String, false)
                .unwrap();
            let content: Vec<_> = content.into_iter().collect();
            ctx.big_map_storage
                .big_map_bulk_update(&id, content.iter().map(|(k, v)| (k, v.as_ref())))
                .unwrap();
            let content = big_map::BigMapContent::FromId(big_map::BigMapFromId {
                id: id.clone(),
                overlay: big_map::overlay_entries(overlay),
            });
            let big_map = BigMap {
                content,
                key_type: Type::Int,
                value_type: Type::String,
            };
            let mut stack = stk![
                TypedValue::BigMap(big_map),
                TypedValue::new_option(new_value),
                TypedValue::int(1)
            ];
            assert_eq!(
                interpret_one(&Update(overloads::Update::BigMap), &mut ctx, &mut stack),
                Ok(())
            );
            assert_eq!(
                stack,
                stk![TypedValue::BigMap(BigMap {
                    content: big_map::BigMapContent::FromId(big_map::BigMapFromId {
                        id,
                        overlay: big_map::overlay_entries(result)
                    }),
                    key_type: Type::Int,
                    value_type: Type::String,
                })]
            );
            assert!(ctx.gas().milligas().unwrap() < Gas::default().milligas().unwrap());
        }

        // insert
        check(
            [],
            [],
            Some(TypedValue::String("foo".into())),
            [(TypedValue::int(1), Some(TypedValue::String("foo".into())))],
        );
        // update in content
        check(
            [(TypedValue::int(1), Some(TypedValue::String("bar".into())))],
            [],
            Some(TypedValue::String("foo".into())),
            [(TypedValue::int(1), Some(TypedValue::String("foo".into())))],
        );
        // update in overlay
        check(
            [],
            [(TypedValue::int(1), Some(TypedValue::String("bar".into())))],
            Some(TypedValue::String("foo".into())),
            [(TypedValue::int(1), Some(TypedValue::String("foo".into())))],
        );
        // remove in content
        check(
            [(TypedValue::int(1), Some(TypedValue::String("bar".into())))],
            [],
            None,
            [(TypedValue::int(1), None)],
        );
        // remove in overlay
        check(
            [],
            [(TypedValue::int(1), Some(TypedValue::String("bar".into())))],
            None,
            [(TypedValue::int(1), None)],
        );
    }

    #[test]
    fn get_and_update_big_map() {
        fn check<'a>(
            content: impl IntoIterator<Item = (TypedValue<'a>, Option<TypedValue<'a>>)>,
            overlay: impl IntoIterator<Item = (TypedValue<'a>, Option<TypedValue<'a>>)>,
            old_value: Option<TypedValue<'a>>,
            new_value: Option<TypedValue<'a>>,
            result: impl IntoIterator<Item = (TypedValue<'a>, Option<TypedValue<'a>>)>,
        ) {
            let mut ctx = Ctx::default();
            let id = ctx
                .big_map_storage
                .big_map_new(&Type::Int, &Type::String, false)
                .unwrap();
            let content: Vec<_> = content.into_iter().collect();
            ctx.big_map_storage
                .big_map_bulk_update(&id, content.iter().map(|(k, v)| (k, v.as_ref())))
                .unwrap();
            let content = big_map::BigMapContent::FromId(big_map::BigMapFromId {
                id: id.clone(),
                overlay: big_map::overlay_entries(overlay),
            });
            let big_map = BigMap {
                content,
                key_type: Type::Int,
                value_type: Type::String,
            };
            let mut stack = stk![
                TypedValue::BigMap(big_map),
                TypedValue::new_option(new_value),
                TypedValue::int(1)
            ];
            assert_eq!(
                interpret_one(
                    &GetAndUpdate(overloads::GetAndUpdate::BigMap),
                    &mut ctx,
                    &mut stack
                ),
                Ok(())
            );
            assert_eq!(
                stack,
                stk![
                    TypedValue::BigMap(BigMap {
                        content: big_map::BigMapContent::FromId(big_map::BigMapFromId {
                            id,
                            overlay: big_map::overlay_entries(result)
                        }),
                        key_type: Type::Int,
                        value_type: Type::String,
                    }),
                    TypedValue::new_option(old_value),
                ]
            );
            assert!(ctx.gas().milligas().unwrap() < Gas::default().milligas().unwrap());
        }

        // insert
        check(
            [],
            [],
            None,
            Some(TypedValue::String("foo".into())),
            [(TypedValue::int(1), Some(TypedValue::String("foo".into())))],
        );
        // update in content
        check(
            [(TypedValue::int(1), Some(TypedValue::String("bar".into())))],
            [],
            Some(TypedValue::String("bar".into())),
            Some(TypedValue::String("foo".into())),
            [(TypedValue::int(1), Some(TypedValue::String("foo".into())))],
        );
        // update in overlay
        check(
            [],
            [(TypedValue::int(1), Some(TypedValue::String("bar".into())))],
            Some(TypedValue::String("bar".into())),
            Some(TypedValue::String("foo".into())),
            [(TypedValue::int(1), Some(TypedValue::String("foo".into())))],
        );
        // remove in content
        check(
            [(TypedValue::int(1), Some(TypedValue::String("bar".into())))],
            [],
            Some(TypedValue::String("bar".into())),
            None,
            [(TypedValue::int(1), None)],
        );
        // remove in overlay
        check(
            [],
            [(TypedValue::int(1), Some(TypedValue::String("bar".into())))],
            Some(TypedValue::String("bar".into())),
            None,
            [(TypedValue::int(1), None)],
        );
    }

    #[test]
    fn seq() {
        let mut stack = stk![V::int(1), V::nat(2)];
        assert_eq!(
            interpret(
                &[
                    Seq(vec![Pair]),
                    Seq(vec![Seq(vec![Car])]),
                    Seq(vec![]),
                    Seq(vec![Seq(vec![Seq(vec![])])]),
                ],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::nat(2)]);
    }

    #[test]
    fn add_int_nat() {
        let mut stack = stk![V::nat(123), V::int(456)];
        assert_eq!(
            interpret(
                &[Add(overloads::Add::IntNat)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::int(579)]);
    }

    #[test]
    fn add_int_nat_2() {
        let mut stack = stk![V::nat(123), V::int(-456)];
        assert_eq!(
            interpret(
                &[Add(overloads::Add::IntNat)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::int(-333)]);
    }

    #[test]
    fn add_nat_int() {
        let mut stack = stk![V::int(789), V::nat(42)];
        assert_eq!(
            interpret(
                &[Add(overloads::Add::NatInt)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::int(831)]);
    }

    #[test]
    fn add_nat_int_2() {
        let mut stack = stk![V::int(-789), V::nat(42)];
        assert_eq!(
            interpret(
                &[Add(overloads::Add::NatInt)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::int(-747)]);
    }

    #[test]
    fn concat_two_string() {
        let mut stack = stk![
            TypedValue::String("def".into()),
            TypedValue::String("abc".into()),
        ];
        assert_eq!(
            interpret(
                &[Concat(overloads::Concat::TwoStrings)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::String("abcdef".into())]);
    }

    #[test]
    fn concat_two_bytes() {
        let mut stack = stk![
            TypedValue::Bytes(b"def".to_vec()),
            TypedValue::Bytes(b"abc".to_vec()),
        ];
        assert_eq!(
            interpret(
                &[Concat(overloads::Concat::TwoBytes)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Bytes(b"abcdef".to_vec())]);
    }

    #[test]
    fn concat_list_of_3_strings() {
        let mut stack = stk![TypedValue::List(
            vec![
                TypedValue::String("a".into()),
                TypedValue::String("b".into()),
                TypedValue::String("c".into()),
            ]
            .into()
        )];
        assert_eq!(
            interpret(
                &[Concat(overloads::Concat::ListOfStrings)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::String("abc".into())]);
    }

    #[test]
    fn concat_list_of_1_strings() {
        let mut stack = stk![TypedValue::List(
            vec![TypedValue::String("x".into()),].into()
        ),];
        assert_eq!(
            interpret(
                &[Concat(overloads::Concat::ListOfStrings)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::String("x".into())]);
    }

    #[test]
    fn concat_list_of_0_strings() {
        let mut stack = stk![TypedValue::List(MichelsonList::new()),];
        assert_eq!(
            interpret(
                &[Concat(overloads::Concat::ListOfStrings)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::String("".into())]);
    }

    #[test]
    fn concat_list_of_3_bytes() {
        let mut stack = stk![TypedValue::List(
            vec![
                TypedValue::Bytes(b"a".to_vec()),
                TypedValue::Bytes(b"b".to_vec()),
                TypedValue::Bytes(b"c".to_vec()),
            ]
            .into()
        )];
        assert_eq!(
            interpret(
                &[Concat(overloads::Concat::ListOfBytes)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Bytes(b"abc".to_vec())]);
    }

    #[test]
    fn concat_list_of_0_bytes() {
        let mut stack = stk![TypedValue::List(MichelsonList::new())];
        assert_eq!(
            interpret(
                &[Concat(overloads::Concat::ListOfBytes)],
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![TypedValue::Bytes(b"".to_vec())]);
    }

    #[test]
    fn trigger_unreachable_state() {
        let mut stack = Stack::new();
        assert!(matches!(
            interpret(
                &[Add(overloads::Add::NatInt)],
                &mut Ctx::default(),
                &mut stack,
            ),
            Err(InterpretError::InternalError(
                InterpretInvariant::EmptyValueStackPop
            ))
        ));
    }

    #[test]
    fn chain_id_instr() {
        let chain_id = super::ChainId::from_base58_check("NetXynUjJNZm7wi").unwrap();
        let ctx = &mut Ctx::default();
        ctx.chain_id = chain_id.clone();
        let start_milligas = ctx.gas().milligas().unwrap();
        let mut stk = Stack::new();
        assert_eq!(interpret(&[Instruction::ChainId], ctx, &mut stk), Ok(()));
        assert_eq!(stk, stk![V::ChainId(chain_id)]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::CHAIN_ID + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn pack_instr() {
        let stack =
            &mut stk![TypedValue::new_pair(TypedValue::int(12), TypedValue::Unit)];
        assert_eq!(interpret(&[Pack], &mut Ctx::default(), stack), Ok(()));
        assert_eq!(
            stack,
            &stk![V::Bytes(hex::decode("050707000c030b").unwrap())]
        );
    }

    #[test]
    fn pack_charges_serialization_once() {
        // Regression for the PACK ~2x overcharge: PACK bills only the
        // unparsing pass (~10 mg/byte for a string), not unparsing +
        // serialization (~20 mg/byte). Comparing two payloads isolates the
        // per-byte slope from the fixed node/instruction overhead.
        fn pack_gas(len: usize) -> u32 {
            let mut ctx = Ctx::default();
            let mut stack = stk![V::String("a".repeat(len))];
            interpret_one(&Pack, &mut ctx, &mut stack).unwrap();
            Ctx::default().gas.milligas().unwrap() - ctx.gas().milligas().unwrap()
        }
        let (n1, n2) = (100usize, 1100usize);
        assert_eq!(pack_gas(n2) - pack_gas(n1), 10 * (n2 - n1) as u32);
    }

    /// L2-1838: `PACK` on a shared value must read it through its `Rc`, not
    /// deep-copy it. With a gas budget too small to serialize the value, PACK
    /// must run out of gas *without* first cloning the shared operand. Pre-fix
    /// `pop!` -> `unwrap_or_clone` clones the whole `~SIZE`-byte value (an uncharged
    /// allocation that can exhaust the heap) before any serialization gas is
    /// charged; post-fix the borrowed unparse charges before cloning any leaf,
    /// so the out-of-gas fires after only `O(gas)` allocation.
    #[test]
    fn pack_shared_value_is_not_deep_copied() {
        const SIZE: usize = 16 * 1024 * 1024;
        // Two `Rc` siblings (refcount 2) — the runtime shape of `DUP ; PACK`.
        let shared = RcTypedValue::new(V::Bytes(vec![0u8; SIZE]));
        let mut stack: IStack = Stack::new();
        stack.push(shared.clone());
        stack.push(shared);
        let mut ctx = Ctx::default();
        ctx.gas = Gas::new(1000); // far too little to serialize 16 MiB
        let bytes_before = thread_allocated_bytes();
        let outcome = interpret_one(&Pack, &mut ctx, &mut stack);
        let allocated = thread_allocated_bytes() - bytes_before;
        assert!(matches!(outcome, Err(InterpretError::OutOfGas)));
        assert!(
            allocated < (SIZE as u64) / 8,
            "PACK on a shared {SIZE}-byte value allocated {allocated} bytes before \
             running out of gas: the shared operand was deep-copied instead of \
             being read through its Rc.",
        );
    }

    #[test]
    fn self_instr() {
        let mut stk = Stack::new();
        let ctx = &mut Ctx::default();
        ctx.self_address = "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT".try_into().unwrap();
        assert_eq!(
            interpret(&[ISelf(Entrypoint::default())], ctx, &mut stk),
            Ok(())
        );
        assert_eq!(
            stk,
            stk![V::Contract(
                "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT".try_into().unwrap()
            )]
        );
    }

    #[test]
    fn transfer_tokens() {
        let tt = super::TransferTokens {
            param: RcTypedValue::new(TypedValue::nat(42)),
            destination_address: addr::Address::try_from(
                "tz1Nw5nr152qddEjKT2dKBH8XcBMDAg72iLw",
            )
            .unwrap(),
            amount: 0,
        };
        let stk = &mut stk![
            V::Contract(tt.destination_address.clone()),
            V::Mutez(tt.amount),
            (*tt.param).clone()
        ];
        let ctx = &mut Ctx::default();
        ctx.set_operation_counter(100);
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[TransferTokens], ctx, stk), Ok(()));
        assert_eq!(
            stk,
            &stk![V::new_operation(Operation::TransferTokens(tt), 100)]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::TRANSFER_TOKENS + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn set_delegate() {
        use Instruction as I;
        let sd = super::SetDelegate(Some(
            PublicKeyHash::try_from("tz3h4mjmMieZKSaSBWBC7XmeL6JQ3hucFDcP").unwrap(),
        ));
        let stk = &mut stk![V::new_option(Some(V::KeyHash(sd.0.clone().unwrap())))];
        let ctx = &mut Ctx::default();
        ctx.set_operation_counter(100);
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[I::SetDelegate], ctx, stk), Ok(()));
        assert_eq!(
            stk,
            &stk![V::new_operation(Operation::SetDelegate(sd), 100)]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::SET_DELEGATE + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn test_operation_counter() {
        // Here we run two instructions that each generates an operation
        // and check that the counter in the generated operations are incremented
        // as expected.
        use Instruction as I;
        let sd = super::SetDelegate(Some(
            PublicKeyHash::try_from("tz3h4mjmMieZKSaSBWBC7XmeL6JQ3hucFDcP").unwrap(),
        ));
        let stk = &mut stk![
            V::new_option(Some(V::KeyHash(sd.0.clone().unwrap()))),
            V::new_option(Some(V::KeyHash(sd.0.clone().unwrap())))
        ];
        let ctx = &mut Ctx::default();
        ctx.set_operation_counter(100);
        assert_eq!(
            interpret(&[I::SetDelegate, I::Swap, I::SetDelegate], ctx, stk),
            Ok(())
        );
        assert_eq!(
            stk,
            &stk![
                V::new_operation(Operation::SetDelegate(sd.clone()), 100),
                V::new_operation(Operation::SetDelegate(sd), 101)
            ]
        );
    }

    #[test]
    fn internal_operation_count_capped_like_l1() {
        // L1 caps internal operations at 65535
        // (raw_context.fresh_internal_nonce): nonce 65534 is the last one
        // allocatable, allocating 65535 fails with Too_many_internal_operations.
        let emit = Instruction::Emit {
            tag: None,
            arg_ty: Left(Type::Nat),
        };
        // Last nonce within the limit: succeeds.
        let ctx = &mut Ctx::default();
        ctx.set_operation_counter(MAX_INTERNAL_OPERATIONS - 1);
        assert!(
            interpret(std::slice::from_ref(&emit), ctx, &mut stk![V::nat(0)]).is_ok()
        );
        // Next allocation is over the limit: fails like L1.
        let ctx = &mut Ctx::default();
        ctx.set_operation_counter(MAX_INTERNAL_OPERATIONS);
        assert_eq!(
            interpret(&[emit], ctx, &mut stk![V::nat(0)]),
            Err(InterpretError::TooManyInternalOperations)
        );
    }

    #[test]
    fn self_instr_ep() {
        let mut stk = Stack::new();
        let ctx = &mut Ctx::default();
        ctx.self_address = "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT".try_into().unwrap();
        assert_eq!(
            interpret(
                &[ISelf(Entrypoint::try_from("foo").unwrap())],
                ctx,
                &mut stk
            ),
            Ok(())
        );
        assert_eq!(
            stk,
            stk![V::Contract(
                "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT%foo"
                    .try_into()
                    .unwrap()
            )]
        );
    }

    // tuples of (key, message, signature, is_valid).
    // signatures are produced via `octez-client sign bytes <msg> for <key>`
    fn signature_fixtures() -> Vec<(PublicKey, &'static [u8], Signature, bool)> {
        vec!
          [ ( PublicKey::from_b58check("BLpk1wfC8yTMJKYT3Q9YfGtjGiw3qpjbkoPhjoGVys7PjHSochLNxnMW7s4EUs37gvcTPZKDSoWi").unwrap()
            , b"\0"
            , Signature::from_base58_check("BLsigAmLKnuw12tethjMmotFPaQ6u4XCKrVk6c15dkRXKkjDDjHywbhS3nd4rBT31yrCvvQrS2HntWhDRu7sX8Vvek53zBUwQHqfcHRiVKVj1ehq8CBYs1Z7XW2rkL2XkVNHua4cnvxY7F").unwrap()
            , true
            )
          , ( PublicKey::from_b58check("BLpk1wfC8yTMJKYT3Q9YfGtjGiw3qpjbkoPhjoGVys7PjHSochLNxnMW7s4EUs37gvcTPZKDSoWi").unwrap()
            , b"\0\0"
            , Signature::from_base58_check("BLsigBR1jcWq3w6yAFyDn2X6fxBGjB1E7YoywyUhpvHfisPpCgeMQfJHXoj2YW1BZoujsuZRXdU1BTQjWwqT3xAZRGVcsXovVAgEXbMuuaKLSYYbbMQM92gDDT1UCCRZ1RFvutdavYoumy").unwrap()
            , true
            )
          , ( PublicKey::from_b58check("BLpk1wfC8yTMJKYT3Q9YfGtjGiw3qpjbkoPhjoGVys7PjHSochLNxnMW7s4EUs37gvcTPZKDSoWi").unwrap()
            , b"kot"
            , Signature::from_base58_check("BLsigBR1jcWq3w6yAFyDn2X6fxBGjB1E7YoywyUhpvHfisPpCgeMQfJHXoj2YW1BZoujsuZRXdU1BTQjWwqT3xAZRGVcsXovVAgEXbMuuaKLSYYbbMQM92gDDT1UCCRZ1RFvutdavYoumy").unwrap()
            , false
            )
          , ( PublicKey::from_b58check("edpkuwTWKgQNnhR5v17H2DYHbfcxYepARyrPGbf1tbMoGQAj8Ljr3V").unwrap()
            , b"\0"
            , Signature::from_base58_check("edsigtrs8bK7vNfiR4Kd9dWasVa1bAWaQSu2ipnmLGZuwQa8ktCEMYVKqbWsbJ7zTS8dgYT9tiSUKorWCPFHosL5zPsiDwBQ6vb").unwrap()
            , true
            )
          , ( PublicKey::from_b58check("edpkupH22qrz1sNQt5HSvWfRJFfyJ9dhNbZLptE6GR4JbMoBcACZZH").unwrap()
            , b"\0\0"
            , Signature::from_base58_check("edsigtj8LhbJ2B3qhZvqzA49raG65dydFcWZW9b9L7ntF3bb29zxaBFFL8SM1jeBUY66hG122znyVA4wpzLdwxcNZwSK3Szu7iD").unwrap()
            , true
            )
          , ( PublicKey::from_b58check("edpkupH22qrz1sNQt5HSvWfRJFfyJ9dhNbZLptE6GR4JbMoBcACZZH").unwrap()
            , b"kot"
            , Signature::from_base58_check("edsigtrs8bK7vNfiR4Kd9dWasVa1bAWaQSu2ipnmLGZuwQa8ktCEMYVKqbWsbJ7zTS8dgYT9tiSUKorWCPFHosL5zPsiDwBQ6vb").unwrap()
            , false
            )
          , ( PublicKey::from_b58check("sppk7cdA7Afj8MvuBFrP6KsTLfbM5DtH9GwYaRZwCf5tBVCz6UKGQFR").unwrap()
            , b"\0"
            , Signature::from_base58_check("spsig1Ng2bs4PXCbjaFGuojk9K5Pt3CkfbUZyHLLrBxHSmTqrUUxQggi4yJBit3Ljqnqr61UpdTewTLiu4schSCfZvaRwu412oZ").unwrap()
            , true
            )
          , ( PublicKey::from_b58check("sppk7Ze7NMs6EHF2uB8qq8GrEgJvE9PWYkUijN3LcesafzQuGyniHBD").unwrap()
            , b"\0\0"
            , Signature::from_base58_check("spsig1aP7D9oheiraNuM1NgziMPSPKS1F9kSWyFqkE8WigaeU5Uzb3LwY34F7Y7RsF6sY5ZfUda1NWdrC5V4KEfm9jeU1eniHmy").unwrap()
            , true
            )
          , ( PublicKey::from_b58check("sppk7Ze7NMs6EHF2uB8qq8GrEgJvE9PWYkUijN3LcesafzQuGyniHBD").unwrap()
            , b"kot"
            , Signature::from_base58_check("spsig1PJ9LG9ovbpVJ3CucFWL7iBaQZjqEWMvppgLjYiiSwzcxpuUqHr2BUVZDUwkmZKzMNDWJdgtyhYiicz197TbhS4LPpnxDY").unwrap()
            , false
            )
          , ( PublicKey::from_b58check("p2pk66qfVMXhFJWhtFDCT6F3JUM3M1iQpfWe4nPZKWcsqsKQtXXHFkQ").unwrap()
            , b"\0"
            , Signature::from_base58_check("p2sigv6HrN6xB5gQDnmKLC2P3ynwiPn4zfUj7CcZD1cepfFzX7xBDWFQu9uoKWbEzVgxCQxrE1J5X6FGYwF2dpoYcjpdPCBhuD").unwrap()
            , true
            )
          , ( PublicKey::from_b58check("p2pk64bybDUtSjSQnsexpzhedhBo4vkoRX4tWfQQbBxKbA58wJqKkT2").unwrap()
            , b"\x0A"
            , Signature::from_base58_check("p2siggzjojhabur7zZvmNnhkhnU3nYA1ZUR9JSas57RVhNdAmQk6y3hns3F2zPBGsC964PFAE2HC3fbPkcqpVFbjoQQq9dFiZg").unwrap()
            , true
            )
          , ( PublicKey::from_b58check("p2pk64bybDUtSjSQnsexpzhedhBo4vkoRX4tWfQQbBxKbA58wJqKkT2").unwrap()
            , b"kot"
            , Signature::from_base58_check("p2siggzjojhabur7zZvmNnhkhnU3nYA1ZUR9JSas57RVhNdAmQk6y3hns3F2zPBGsC964PFAE2HC3fbPkcqpVFbjoQQq9dFiZg").unwrap()
            , false
            )
            // binary representation
            // edpk
          , ( PublicKey::nom_read_exact(&hex::decode("00aad3f16293766169f7db278c5e0e9db4fb82ffe1cbcc35258059617dc0fec082").unwrap()).unwrap()
            , b"\0"
            , Signature::try_from(hex::decode("91ac1e7fd668854fc7a40feec4034e42c06c068cce10622c607fda232db34c8cf5d8da83098dd891cd4cb4299b3fa0352ae323ad99b24541e54b91888fdc8201").unwrap()).unwrap()
            , true
            )
            // sppk
          , ( PublicKey::nom_read_exact(&hex::decode("0103b524d0184276467c848ac13557fb0ff8bec5907960f72683f22af430503edfc1").unwrap()).unwrap()
            , b"\0"
            , Signature::try_from(hex::decode("80e4e72ffecf72953789625b1125e9f45f432c14e53a01ec68a1e1b77d60cfe96a97443733ba0f7f42db3a56d7a433df2b4fc0035c05ab92d062f33c5bab0244").unwrap()).unwrap()
            , true
            )
            // p2pk
          , ( PublicKey::nom_read_exact(&hex::decode("0202041e5cb7fb3d7bc6fb7b9e94790919a9e76ccc372e6cc9cae925027c08ff95f3").unwrap()).unwrap()
            , b"\x0A"
            , Signature::try_from(hex::decode("12d25210bb02998516bf6a776e1cd55a06c5fbe3c21afbeef29b99d96305e43263c75a4449906e0f2d79ecc973fff9ce7f8c43fee40b04d07c191f00ee176175").unwrap()).unwrap()
            , true
            )
            // BLpk
          , ( PublicKey::nom_read_exact(&hex::decode("03ade3c5ec9e1be3dd08eb355f6e23b8e162b90f563fa5cf0b0299fb9f3aa29218483ead20efa8b350559be88bd99cea6c").unwrap()).unwrap()
            , b"\0"
            , Signature::try_from(hex::decode("a065340a9c902829a4d77312c3327b558d310a37305049fc144021ea837325f994e270537a03acfdf9ef276530366b7c1629cb4d71a2b5967b582bfcfd280becb8c918463eb0e5dd0165702a2494b8856baee31e0e7b9f9e5ae5b4af980e88ee").unwrap()).unwrap()
            , true
            )
          ]
    }

    #[test]
    fn check_signature() {
        for (key, msg, sig, res) in signature_fixtures() {
            let mut stack = stk![V::Bytes(msg.to_vec()), V::Signature(sig), V::Key(key)];
            assert_eq!(
                interpret_one(&CheckSignature, &mut Ctx::default(), &mut stack),
                Ok(())
            );
            assert_eq!(stack, stk![V::Bool(res)])
        }
    }

    #[test]
    fn check_signature_slh_dsa_as_l1() {
        use crate::slh_dsa_vector::{key, signature, signed_bytes};
        let msg = signed_bytes();
        // 3929 hash calls of 290 milligas, then the message, as L1.
        let len = msg.len() as u32;
        assert_eq!(
            interpret_cost::check_signature(&key(), &msg),
            Ok(3929 * 290 + (len >> 3) + len)
        );
        for (msg, res) in [(msg.clone(), true), ([&msg[..], b"!"].concat(), false)] {
            let mut stack = stk![V::Bytes(msg), V::Signature(signature()), V::Key(key())];
            assert_eq!(
                interpret_one(&CheckSignature, &mut Ctx::default(), &mut stack),
                Ok(())
            );
            assert_eq!(stack, stk![V::Bool(res)])
        }
    }

    #[test]
    fn check_signature_slh_dsa_is_refused_when_disabled() {
        use crate::slh_dsa_vector::{key, signature, signed_bytes};
        let mut ctx = Ctx::default();
        ctx.stateful_accounts = crate::context::StatefulAccounts::Disabled;
        let mut stack = stk![
            V::Bytes(signed_bytes()),
            V::Signature(signature()),
            V::Key(key())
        ];
        assert_eq!(
            interpret_one(&CheckSignature, &mut ctx, &mut stack),
            Err(InterpretError::TcError(TcError::SlhDsaDisabled))
        );
    }

    #[test]
    fn unpack_gives_no_slh_dsa_key_when_disabled() {
        let key = crate::slh_dsa_vector::key();
        let packed = Micheline::Bytes(key.to_bytes().unwrap())
            .encode_for_pack()
            .unwrap()
            .unwrap();
        for (stateful_accounts, unpacked) in [
            (crate::context::StatefulAccounts::Enabled, Some(V::Key(key))),
            (crate::context::StatefulAccounts::Disabled, None),
        ] {
            let mut ctx = Ctx::default();
            ctx.stateful_accounts = stateful_accounts;
            let mut stack = stk![V::Bytes(packed.clone())];
            interpret_one(&Unpack(Type::Key), &mut ctx, &mut stack).unwrap();
            assert_eq!(stack, stk![V::new_option(unpacked)]);
        }
    }

    #[test]
    fn address_instr() {
        let address: addr::Address =
            "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT%some_entrypoint"
                .try_into()
                .unwrap();
        let contract = V::Contract(address.clone());
        let stk = &mut stk![contract];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret(&[Address], ctx, stk), Ok(()));
        assert_eq!(stk, &stk![V::Address(address)]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::ADDRESS
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn slice_instr_string() {
        fn test(str: &str, offset: u64, length: u64, expected: Option<&str>) {
            let stk =
                &mut stk![V::String(str.to_string()), V::nat(length), V::nat(offset)];
            let ctx = &mut Ctx::default();
            let expected = expected.map(|str| V::String(str.to_string()));
            assert_eq!(
                interpret(&[Slice(overloads::Slice::String)], ctx, stk),
                Ok(())
            );
            assert_eq!(stk, &stk![V::new_option(expected)]);
        }

        test("foobar", 0, 0, Some(""));
        test("foobar", 0, 3, Some("foo"));
        test("foobar", 3, 3, Some("bar"));
        test("foobar", 3, 4, None);
        test("foobar", 6, 0, None);
        test("foobar", 7, 0, None);
        test("", 0, 0, None);
    }

    #[test]
    fn slice_instr_bytes() {
        fn test(bytes: &[u8], offset: u64, length: u64, expected: Option<&[u8]>) {
            let stk = &mut stk![V::Bytes(bytes.to_vec()), V::nat(length), V::nat(offset)];
            let ctx = &mut Ctx::default();
            let expected = expected.map(|bytes| V::Bytes(bytes.to_vec()));
            assert_eq!(
                interpret(&[Slice(overloads::Slice::Bytes)], ctx, stk),
                Ok(())
            );
            assert_eq!(stk, &stk![V::new_option(expected)]);
        }

        test(b"foobar", 0, 0, Some(b""));
        test(b"foobar", 0, 3, Some(b"foo"));
        test(b"foobar", 3, 3, Some(b"bar"));
        test(b"foobar", 3, 4, None);
        test(b"foobar", 6, 0, None);
        test(b"foobar", 7, 0, None);
        test(b"", 0, 0, None);
    }

    #[test]
    fn left() {
        let mut stack = stk![V::nat(10)];
        let mut ctx = Ctx::default();
        assert!(interpret(&[Instruction::Left], &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, stk![V::new_or(or::Or::Left(V::nat(10)))]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::LEFT
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn right() {
        let mut stack = stk![V::nat(10)];
        let mut ctx = Ctx::default();
        assert!(interpret(&[Instruction::Right], &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, stk![V::new_or(or::Or::Right(V::nat(10)))]);
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Gas::default().milligas().unwrap()
                - interpret_cost::RIGHT
                - interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn ticket() {
        let mut stack = stk![V::nat(100), TypedValue::Unit];
        let mut ctx = Ctx::default();
        let expected_ticket = V::new_ticket(crate::ast::Ticket {
            ticketer: ctx.self_address.clone(),
            amount: 100u32.into(),
            content_type: Type::Unit,
            content: V::Unit,
        });

        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(
            interpret(&[Ticket(Type::Unit)], &mut ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![V::new_option(Some(expected_ticket))]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::TICKET + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn read_ticket() {
        use crate::ast::Ticket;

        let mut ctx = Ctx::default();
        let ticket = Ticket {
            ticketer: ctx.self_address.clone(),
            amount: 100u32.into(),
            content_type: Type::Unit,
            content: V::Unit,
        };
        let ticket_val = V::new_ticket(ticket.clone());
        let mut stack = stk![ticket_val.clone()];
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[ReadTicket], &mut ctx, &mut stack), Ok(()));
        let ticketer_address = super::Address {
            hash: ticket.ticketer,
            entrypoint: Entrypoint::default(),
        };
        assert_eq!(
            stack,
            stk![
                ticket_val,
                V::new_pair(
                    V::Address(ticketer_address),
                    V::new_pair(V::Unit, V::nat(100))
                ),
            ]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::READ_TICKET + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn exec() {
        let mut stack = stk![
            TypedValue::Lambda(Closure::Lambda(Lambda::Lambda {
                micheline_code: Micheline::Seq(&[]), // ignored by the interpreter
                code: vec![Unpair, Add(overloads::Add::IntNat)].into(),
            })),
            TypedValue::new_pair(TypedValue::int(1), TypedValue::nat(5))
        ];
        assert_eq!(interpret(&[Exec], &mut Ctx::default(), &mut stack), Ok(()));
        assert_eq!(stack, stk![TypedValue::int(6)]);
    }

    #[test]
    fn exec_rec_1() {
        let lam = Closure::Lambda(Lambda::LambdaRec {
            in_ty: Type::new_pair(Type::Bool, Type::Nat),
            out_ty: Type::Nat,
            micheline_code: Micheline::Seq(&[]),
            code: vec![
                Unpair,
                If(
                    vec![
                        Dup(None),
                        Add(overloads::Add::NatNat),
                        Push(RcTypedValue::new(TypedValue::Bool(false))),
                        Pair,
                        Exec,
                    ],
                    vec![Swap, Drop(None)],
                ),
            ]
            .into(),
        });
        let mut stack = stk![
            TypedValue::Lambda(lam.clone()),
            TypedValue::new_pair(TypedValue::Bool(true), TypedValue::nat(5))
        ];
        assert_eq!(interpret(&[Exec], &mut Ctx::default(), &mut stack), Ok(()));
        assert_eq!(stack, stk![TypedValue::nat(10)]);
    }

    #[test]
    fn exec_rec_2() {
        let lam = Closure::Lambda(Lambda::LambdaRec {
            in_ty: Type::new_pair(Type::Bool, Type::Nat),
            out_ty: Type::Nat,
            micheline_code: Micheline::Seq(&[]),
            code: vec![
                Unpair,
                If(
                    vec![
                        Dup(None),
                        Add(overloads::Add::NatNat),
                        Push(RcTypedValue::new(TypedValue::Bool(false))),
                        Pair,
                        Exec,
                    ],
                    vec![Swap, Drop(None)],
                ),
            ]
            .into(),
        });
        let mut stack = stk![
            TypedValue::Lambda(lam.clone()),
            TypedValue::new_pair(TypedValue::Bool(false), TypedValue::nat(5))
        ];
        assert_eq!(interpret(&[Exec], &mut Ctx::default(), &mut stack), Ok(()));
        assert_eq!(stack, stk![TypedValue::nat(5)]);
    }

    #[test]
    fn hash_key() {
        // specific key-to-hash correspondence is checked in michelson_key
        // tests, here we only want to check interpreter works, so testing only
        // one particular key
        let mut stack = stk![V::Key(
            "edpktxDQJUF9AqUegbhhD9zJWBCPRJ3PtewuwiuAxrnaQbRmdi2tW1"
                .try_into()
                .unwrap()
        )];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&HashKey, ctx, &mut stack), Ok(()));
        assert_eq!(
            stack,
            stk![V::KeyHash(
                "tz1Nw5nr152qddEjKT2dKBH8XcBMDAg72iLw".try_into().unwrap()
            )]
        );
        assert_eq!(
            ctx.gas().milligas().unwrap(),
            Ctx::default().gas.milligas().unwrap() - interpret_cost::HASH_KEY
        );
    }

    #[test]
    fn apply_exec() {
        let lam = Closure::Lambda(Lambda::Lambda {
            micheline_code: Micheline::Seq(&[]),
            code: vec![Unpair, Add(overloads::Add::IntNat)].into(),
        });
        let mut stack = stk![TypedValue::Lambda(lam.clone()), TypedValue::int(1)];
        assert_eq!(
            interpret_one(
                &Apply { arg_ty: Type::Int },
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_cached_apply(&stack, &Type::Int, &TypedValue::int(1), &lam);
        stack.push(TypedValue::nat(5));
        assert_eq!(interpret(&[Exec], &mut Ctx::default(), &mut stack), Ok(()));
        assert_eq!(stack, stk![TypedValue::int(6)]);
    }

    #[test]
    fn apply_exec_rec_1() {
        let lam = Closure::Lambda(Lambda::LambdaRec {
            in_ty: Type::new_pair(Type::Bool, Type::Nat),
            out_ty: Type::Nat,
            micheline_code: Micheline::Seq(&[]),
            code: vec![
                Unpair,
                If(
                    vec![
                        Dup(None),
                        Add(overloads::Add::NatNat),
                        Push(RcTypedValue::new(TypedValue::Bool(false))),
                        Pair,
                        Exec,
                    ],
                    vec![Dip(None, vec![Drop(None)])],
                ),
            ]
            .into(),
        });
        let mut stack = stk![TypedValue::Lambda(lam.clone()), TypedValue::Bool(true)];
        assert_eq!(
            interpret_one(
                &Apply { arg_ty: Type::Bool },
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_cached_apply(&stack, &Type::Bool, &TypedValue::Bool(true), &lam);
        stack.push(TypedValue::nat(5));
        assert_eq!(interpret(&[Exec], &mut Ctx::default(), &mut stack), Ok(()));
        assert_eq!(stack, stk![TypedValue::nat(10)]);
    }

    #[test]
    fn apply_exec_rec_2() {
        let lam = Closure::Lambda(Lambda::LambdaRec {
            in_ty: Type::new_pair(Type::Bool, Type::Nat),
            out_ty: Type::Nat,
            micheline_code: Micheline::Seq(&[]),
            code: vec![
                Unpair,
                If(
                    vec![
                        Dup(None),
                        Add(overloads::Add::NatNat),
                        Push(RcTypedValue::new(TypedValue::Bool(false))),
                        Pair,
                        Exec,
                    ],
                    vec![Dip(None, vec![Drop(None)])],
                ),
            ]
            .into(),
        });
        let mut stack = stk![TypedValue::Lambda(lam.clone()), TypedValue::Bool(false)];
        assert_eq!(
            interpret_one(
                &Apply { arg_ty: Type::Bool },
                &mut Ctx::default(),
                &mut stack
            ),
            Ok(())
        );
        assert_cached_apply(&stack, &Type::Bool, &TypedValue::Bool(false), &lam);
        stack.push(TypedValue::nat(5));
        assert_eq!(interpret(&[Exec], &mut Ctx::default(), &mut stack), Ok(()));
        assert_eq!(stack, stk![TypedValue::nat(5)]);
    }

    #[test]
    fn apply_charges_capture_unparse_cost() {
        let used = apply_gas_for_capture(Type::Int, TypedValue::int(1));
        let expected = interpret_cost::APPLY
            + unparse_type_cost(&Type::Int)
            + unparse_value_cost(TypedValue::int(1));

        assert_eq!(used, expected);
    }

    #[test]
    fn apply_capture_gas_grows_with_capture_size() {
        let small = apply_gas_for_capture(Type::Bytes, V::Bytes(vec![0; 1]));
        let large = apply_gas_for_capture(Type::Bytes, V::Bytes(vec![0; 4096]));

        assert!(large > small);
    }

    #[test]
    fn apply_capture_gas_grows_with_lambda_body() {
        let lambda_ty = Type::new_lambda(Type::Unit, Type::Unit);
        let small = apply_gas_for_capture(lambda_ty.clone(), lambda_capture(1));
        let large = apply_gas_for_capture(lambda_ty, lambda_capture(4096));

        assert!(large > small);
    }

    #[test]
    fn apply_preserves_shared_capture_allocation() {
        let lambda = Closure::Lambda(Lambda::Lambda {
            micheline_code: Micheline::Seq(&[]),
            code: vec![Drop(None), Unit].into(),
        });
        let capture = RcTypedValue::new(V::Bytes(vec![0; 4096]));
        let mut stack = IStack::new();
        stack.push(V::Lambda(lambda));
        stack.push(capture.clone());

        interpret_one(
            &Apply {
                arg_ty: Type::Bytes,
            },
            &mut Ctx::default(),
            &mut stack,
        )
        .unwrap();

        match stack.get(0).unwrap().as_ref() {
            V::Lambda(Closure::Apply {
                capture: applied_capture,
                ..
            }) => assert!(applied_capture.arg_val().ptr_eq(&capture)),
            value => panic!("expected applied closure, got {value:?}"),
        }
    }

    #[test]
    fn apply_charges_before_copying_sizable_capture_into_cache() {
        let large_int = BigInt::from(1) << 32_768usize;
        let large_nat = BigUint::from(1u8) << 32_768usize;
        let list = V::List((0..4096).map(|_| V::Unit).collect());
        let set = V::Set(rc_set((0..4096).map(V::int)));
        let map = V::Map(rc_map((0..4096).map(|i| (V::int(i), V::Unit))));
        let cases = [
            (Type::Bytes, V::Bytes(vec![0; 4096])),
            (Type::String, V::String("x".repeat(4096))),
            (Type::Int, V::Int(large_int.clone())),
            (Type::Nat, V::Nat(large_nat)),
            (Type::Timestamp, V::Timestamp(large_int)),
            (Type::new_list(Type::Unit), list),
            (Type::new_set(Type::Int), set),
            (Type::new_map(Type::Int, Type::Unit), map),
            (
                Type::new_lambda(Type::Unit, Type::Unit),
                lambda_capture(4096),
            ),
        ];

        for (arg_ty, capture) in cases {
            let lam = Closure::Lambda(Lambda::Lambda {
                micheline_code: Micheline::Seq(&[]),
                code: vec![Drop(None), Unit].into(),
            });
            let required = interpret_cost::APPLY
                + unparse_type_cost(&arg_ty)
                + unparse_value_cost(capture.clone());
            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(required - 1);
            let mut stack = stk![V::Lambda(lam), capture];

            assert_eq!(
                interpret_one(&Apply { arg_ty }, &mut ctx, &mut stack),
                Err(InterpretError::OutOfGas)
            );
        }
    }

    #[test]
    fn exec_applied_closure_charges_push_and_pair_per_capture() {
        // L1 rewrites an applied lambda to `PUSH ty val ; PAIR ; <body>`, so its
        // EXEC pays `IPush + ICons_pair` for every captured argument. MIR reuses
        // the typed capture directly, but must charge the same per-level gas.
        // Each extra `APPLY`-captured level must add exactly `PUSH + PAIR` to the
        // cost of executing the closure (the flat `EXEC` and the fixed body cost
        // cancel in the difference).
        fn exec_gas_with_captures(n: usize) -> u32 {
            let lam = Closure::Lambda(Lambda::Lambda {
                micheline_code: Micheline::Seq(&[]),
                code: vec![Drop(None), Unit].into(),
            });
            let mut ctx = Ctx::default();
            let mut stack = stk![TypedValue::Lambda(lam)];
            for _ in 0..n {
                stack.push(V::Unit);
                interpret_one(&Apply { arg_ty: Type::Unit }, &mut ctx, &mut stack)
                    .unwrap();
            }
            stack.push(V::Unit);
            let start = ctx.gas().milligas().unwrap();
            interpret(&[Exec], &mut ctx, &mut stack).unwrap();
            start - ctx.gas().milligas().unwrap()
        }

        let per_level = interpret_cost::PUSH + interpret_cost::PAIR;
        let g1 = exec_gas_with_captures(1);
        let g2 = exec_gas_with_captures(2);
        let g3 = exec_gas_with_captures(3);

        assert_eq!(g2 - g1, per_level);
        assert_eq!(g3 - g2, per_level);
    }

    // Builds an applied closure directly (not via `APPLY`) so the caller keeps
    // control of the `arg_val` `Rc` identity for the capture-sharing assertions.
    // The capture-unparse cache is irrelevant to those tests (EXEC and `Rc`
    // sharing ignore it), so a trivial one is used; tests that exercise the
    // cache build it through `APPLY` via `cached_applied_drop_closure`.
    fn applied_drop_closure(capture: RcTypedValue<'static>) -> TypedValue<'static> {
        TypedValue::Lambda(Closure::Apply {
            capture: Rc::new(AppliedCapture::new(
                Type::Bytes,
                capture,
                Micheline::Seq(&[]),
                Micheline::Seq(&[]),
                0,
            )),
            closure: Rc::new(Closure::Lambda(Lambda::Lambda {
                micheline_code: Micheline::Seq(&[]),
                code: vec![Drop(None), Unit].into(),
            })),
        })
    }

    fn cached_applied_drop_closure(capture: TypedValue<'static>) -> TypedValue<'static> {
        let lam = Closure::Lambda(Lambda::Lambda {
            micheline_code: Micheline::Seq(&[]),
            code: vec![Drop(None), Unit].into(),
        });
        let mut stack = stk![TypedValue::Lambda(lam), capture];
        interpret_one(
            &Apply {
                arg_ty: Type::Bytes,
            },
            &mut Ctx::default(),
            &mut stack,
        )
        .unwrap();
        stack.pop().unwrap().unwrap_or_clone()
    }

    #[test]
    fn dup_exec_loop_does_not_deep_clone_capture() {
        // Regression for L2-1643 leg 2 (the DoS severity driver).
        //
        // The attack is `APPLY large_capture; loop k { DUP; EXEC }`. Each
        // `EXEC` of a `DUP`'d (refcount >= 2) applied closure has to clone the
        // closure out of its shared `Rc` (`pop_v!`/`unwrap_or_clone`). Because
        // `Closure::Apply` now stores its capture in an `Rc`, that clone bumps
        // a refcount (O(1)) instead of deep-copying the whole capture. With the
        // previous `Box`, every `EXEC` deep-copied the capture: O(k * |capture|)
        // memcpy for a flat, size-independent `EXEC` charge -- a repeatable,
        // unmetered block-production DoS.
        const ITERATIONS: usize = 64;

        // Cloning an applied closure -- exactly what `EXEC` does to a `DUP`'d
        // closure -- must share the capture allocation, not deep-copy it.
        let capture = RcTypedValue::new(V::Bytes(vec![0; 1 << 16]));
        let arg_val_of = |tv: &TypedValue<'static>| match tv {
            TypedValue::Lambda(Closure::Apply { capture, .. }) => {
                capture.arg_val().clone()
            }
            value => panic!("expected applied closure, got {value:?}"),
        };
        let closure = applied_drop_closure(capture.clone());
        assert!(arg_val_of(&closure.clone()).ptr_eq(&capture));

        // The closure takes `unit` and returns `unit` (`DROP ; UNIT`), so each
        // loop iteration `DUP`s it, pushes the `unit` argument, `EXEC`s the
        // copy and drops the `unit` result, leaving the original for the next
        // round.
        let mut body = Vec::new();
        for _ in 0..ITERATIONS {
            body.extend([
                Dup(None),
                Push(RcTypedValue::new(V::Unit)),
                Exec,
                Drop(None),
            ]);
        }

        let run = |capture: RcTypedValue<'static>| -> u32 {
            let mut ctx = Ctx::default();
            let mut stack = stk![applied_drop_closure(capture.clone())];
            let start_milligas = ctx.gas().milligas().unwrap();
            interpret(&body, &mut ctx, &mut stack).unwrap();
            // The surviving closure still points at the *original* capture
            // allocation: the loop never re-allocated it.
            assert_eq!(stack.len(), 1);
            assert!(arg_val_of(stack.get(0).unwrap().as_ref()).ptr_eq(&capture));
            start_milligas - ctx.gas().milligas().unwrap()
        };

        // Flat `EXEC` gas is acceptable now precisely because the per-iteration
        // work is O(1): the same flat charge for a 1-byte and a 64-KiB capture.
        let large_gas = run(capture);
        let small_gas = run(RcTypedValue::new(V::Bytes(vec![0; 1])));
        assert_eq!(large_gas, small_gas);
        assert!(large_gas > 0);
    }

    #[test]
    fn dup_applied_closure_shares_cached_capture_unparse() {
        let mut stack = stk![
            cached_applied_drop_closure(V::Bytes(vec![0; 4096])),
            V::Unit
        ];

        interpret(
            &[Dip(None, vec![Dup(None)])],
            &mut Ctx::default(),
            &mut stack,
        )
        .unwrap();

        let capture_at = |stack: &crate::stack::IStack<'static>, index| match stack
            .get(index)
            .unwrap()
            .as_ref()
        {
            TypedValue::Lambda(Closure::Apply { capture, .. }) => Rc::clone(capture),
            value => panic!("expected cached applied closure, got {value:?}"),
        };

        assert!(Rc::ptr_eq(&capture_at(&stack, 1), &capture_at(&stack, 2)));
    }

    fn pack_gas_for_value(value: TypedValue<'static>) -> u32 {
        let mut ctx = Ctx::default();
        let mut stack = stk![value];
        let start_milligas = ctx.gas().milligas().unwrap();
        interpret_one(&Pack, &mut ctx, &mut stack).unwrap();
        start_milligas - ctx.gas().milligas().unwrap()
    }

    #[test]
    fn pack_applied_closure_reuses_cached_capture_unparse() {
        // The capture is unparsed once at `APPLY` (its cost grows with the
        // capture size — see `apply_capture_gas_grows_with_capture_size`) and
        // stored in the closure. `PACK` reuses that cached unparsing verbatim,
        // but charges its unparse cost again before cloning and serializing it,
        // just as L1 charges every PACK.
        let small_cached =
            pack_gas_for_value(cached_applied_drop_closure(V::Bytes(vec![0; 1])));
        let large_cached =
            pack_gas_for_value(cached_applied_drop_closure(V::Bytes(vec![0; 4096])));

        assert!(large_cached > small_cached);
        assert!(large_cached > 0);
    }

    #[test]
    fn repeated_pack_charges_cached_capture_size_each_time() {
        const ITERATIONS: u32 = 8;

        let run = |capture| {
            let mut body = Vec::new();
            for _ in 0..ITERATIONS {
                body.extend([Dup(None), Pack, Drop(None)]);
            }
            let mut ctx = Ctx::default();
            let mut stack = stk![cached_applied_drop_closure(capture)];
            let start = ctx.gas().milligas().unwrap();
            interpret(&body, &mut ctx, &mut stack).unwrap();
            start - ctx.gas().milligas().unwrap()
        };

        let small = run(V::Bytes(vec![0; 1]));
        let large = run(V::Bytes(vec![0; 4096]));
        assert_eq!(large - small, ITERATIONS * (4096 - 1) * 10);
    }

    #[test]
    fn split_ticket() {
        use crate::ast::Ticket;

        // Test successful execution
        let mut ctx = Ctx::default();
        let ticket = Ticket {
            ticketer: ctx.self_address.clone(),
            amount: 100u32.into(),
            content_type: Type::Unit,
            content: V::Unit,
        };
        let ticket_val = V::new_ticket(ticket.clone());
        let mut stack = stk![V::new_pair(V::nat(20), V::nat(80)), ticket_val.clone(),];

        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[SplitTicket], &mut ctx, &mut stack), Ok(()));

        let ticket_exp_left = Ticket {
            amount: 20u32.into(),
            ..ticket.clone()
        };

        let ticket_exp_right = Ticket {
            amount: 80u32.into(),
            ..ticket
        };
        assert_eq!(
            stack,
            stk![V::new_option(Some(V::new_pair(
                V::new_ticket(ticket_exp_left.clone()),
                V::new_ticket(ticket_exp_right.clone()),
            ))),]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::split_ticket(
                &ticket_exp_left.amount,
                &ticket_exp_right.amount
            )
            .unwrap()
                + interpret_cost::INTERPRET_RET
        );

        // When one of the amounts is zero
        let mut stack = stk![V::new_pair(V::nat(0), V::nat(100)), ticket_val.clone(),];
        assert_eq!(interpret_one(&SplitTicket, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(None),]);

        // When one of the amounts is zero
        let mut stack = stk![V::new_pair(V::nat(100), V::nat(0)), ticket_val.clone(),];
        assert_eq!(interpret_one(&SplitTicket, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(None),]);

        // When sum of the amounts is larger than original ticekt
        let mut stack = stk![V::new_pair(V::nat(70), V::nat(80)), ticket_val];
        assert_eq!(interpret_one(&SplitTicket, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(None),]);
    }

    #[test]
    fn join_tickets() {
        use crate::ast::Ticket;

        // Test successful execution
        let mut ctx = Ctx::default();
        let ticket = Ticket {
            ticketer: ctx.self_address.clone(),
            amount: 100u32.into(),
            content_type: Type::Nat,
            content: V::nat(10),
        };
        let ticket_left = V::new_ticket(ticket.clone());
        let ticket_right_ = Ticket {
            amount: 20u32.into(),
            ..ticket.clone()
        };
        let ticket_right = V::new_ticket(ticket_right_.clone());
        let mut stack = stk![V::new_pair(ticket_left, ticket_right),];
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[JoinTickets], &mut ctx, &mut stack), Ok(()));
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::join_tickets(&ticket, &ticket_right_).unwrap()
                + interpret_cost::INTERPRET_RET
        );

        let ticket_result = Ticket {
            amount: 120u32.into(),
            ..ticket
        };

        assert_eq!(
            stack,
            stk![V::new_option(Some(V::new_ticket(ticket_result))),]
        );

        // When content is different
        let mut ctx = Ctx::default();
        let ticket = Ticket {
            ticketer: ctx.self_address.clone(),
            amount: 100u32.into(),
            content_type: Type::Nat,
            content: V::nat(10),
        };
        let ticket_left = V::new_ticket(ticket.clone());
        let ticket_right = V::new_ticket(Ticket {
            amount: 20u32.into(),
            content: V::nat(20),
            ..ticket
        });
        let mut stack = stk![V::new_pair(ticket_left, ticket_right),];
        assert_eq!(interpret_one(&JoinTickets, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(None),]);

        // When Ticketer is different
        use crate::interpreter::AddressHash;
        let mut ctx = Ctx::default();
        let ticket = Ticket {
            ticketer: AddressHash::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye")
                .unwrap(),
            amount: 100u32.into(),
            content_type: Type::Nat,
            content: V::nat(10),
        };
        let ticket_left = V::new_ticket(ticket.clone());
        let ticket_right = V::new_ticket(Ticket {
            amount: 20u32.into(),
            ticketer: AddressHash::try_from("KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT")
                .unwrap(),
            ..ticket
        });
        let mut stack = stk![V::new_pair(ticket_left, ticket_right),];
        assert_eq!(interpret_one(&JoinTickets, &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(None),]);
    }

    mod byte_hashes {
        use super::*;

        #[track_caller]
        fn test(i: Instruction, input: &str, expected_output: &str) {
            let input = hex::decode(input).unwrap();
            let mut stack = stk![V::Bytes(input)];
            assert_eq!(interpret_one(&i, &mut Ctx::default(), &mut stack), Ok(()));
            assert_eq!(stack.len(), 1);
            let V::Bytes(out) = stack.get(0).unwrap().as_ref() else {
                panic!("expected V::Bytes on stack");
            };
            assert_eq!(out, &hex::decode(expected_output).unwrap());
        }
        macro_rules! test {
            ($i:ident; $($input:expr => $output:expr);* $(;)*) => {
                #[test]
                #[allow(non_snake_case)]
                fn $i() {
                    $(test(Instruction::$i, $input, $output);)*
                }
            };
        }
        test!(
            Blake2b;
            "00" => "03170a2e7597b7b7e3d84c05391d139a62b157e78786d8c082f29dcf4c111314";
            "deadbeef" => "f3e925002fed7cc0ded46842569eb5c90c910c091d8d04a1bdf96e0db719fd91";
        );
        test!(
            Keccak;
            "00" => "bc36789e7a1e281436464229828f817d6612f7b477d66591ff96a9e064bcc98a";
            "deadbeef" => "d4fd4e189132273036449fc9e11198c739161b4c0116a9a2dccdfa1c492006f1";
        );
        test!(
            Sha256;
            "00" => "6e340b9cffb37a989ca544e6bb780a2c78901d3fb33738768511a30617afa01d";
            "deadbeef" => "5f78c33274e43fa9de5659265c1d917e25c03722dcb0b8d27db8d5feaa813953";
        );
        test!(
            Sha3;
            "00" => "5d53469f20fef4f8eab52b88044ede69c77a6a68a60728609fc4a65ff531e7d0";
            "deadbeef" => "352b82608dad6c7ac3dd665bc2666e5d97803cb13f23a1109e2105e93f42c448";
        );
        test!(
            Sha512;
            "00" => "b8244d028981d693af7b456af8efa4cad63d282e19ff14942c246e50d9351d22704a802a71c3580b6370de4ceb293c324a8423342557d4e5c38438f0e36910ee";
            "deadbeef" => "1284b2d521535196f22175d5f558104220a6ad7680e78b49fa6f20e57ea7b185d71ec1edb137e70eba528dedb141f5d2f8bb53149d262932b27cf41fed96aa7f";
        );
    }

    #[test]
    fn balance() {
        let mut ctx = Ctx::default();
        ctx.balance = 70;
        let mut stack = Stack::new();
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[Balance], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::Mutez(70),]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::BALANCE + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn contract() {
        use crate::ast::michelson_address::Address;
        use crate::gas::tc_cost;

        #[track_caller]
        fn run_contract_test<'a>(
            address: Address,
            opt_entrypoints: Option<&[(Entrypoint, Type)]>,
            mut start_stack: IStack<'a>,
            stack_expect: IStack<'a>,
            instr: Instruction<'a>,
            opt_exp_gas: Option<u32>,
        ) {
            let mut ctx = Ctx::default();
            if let Some(e) = opt_entrypoints {
                ctx.set_known_contracts([(
                    address.hash,
                    HashMap::from_iter(Vec::from(e)),
                )]);
            }

            let start_milligas = ctx.gas().milligas().unwrap();
            assert_eq!(interpret(&[instr], &mut ctx, &mut start_stack), Ok(()));
            assert_eq!(start_stack, stack_expect);
            if let Some(exp_gas) = opt_exp_gas {
                assert_eq!(start_milligas - ctx.gas().milligas().unwrap(), exp_gas);
            }
        }

        // Contract calls default entrypoint of type Unit
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye").unwrap();
        run_contract_test(
            addr.clone(),
            Some(&[(Entrypoint::default(), Type::Unit)]),
            stk![V::Address(addr.clone())],
            stk![TypedValue::new_option(Some(V::Contract(addr)))],
            Contract(Type::Unit, Entrypoint::default()),
            Some(
                tc_cost::ty_eq(Type::Int.size_for_gas(), Type::Int.size_for_gas())
                    .unwrap()
                    + tc_cost::FIND_ENTRYPOINT
                    + interpret_cost::CONTRACT
                    + interpret_cost::INTERPRET_RET,
            ),
        );

        // Contract calls default entrypoint of type other than Unit
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye").unwrap();
        run_contract_test(
            addr.clone(),
            Some(&[(Entrypoint::default(), Type::Int)]),
            stk![V::Address(addr.clone())],
            stk![TypedValue::new_option(Some(V::Contract(addr)))],
            Contract(Type::Int, Entrypoint::default()),
            Some(
                tc_cost::ty_eq(Type::Int.size_for_gas(), Type::Int.size_for_gas())
                    .unwrap()
                    + tc_cost::FIND_ENTRYPOINT
                    + interpret_cost::CONTRACT
                    + interpret_cost::INTERPRET_RET,
            ),
        );

        // When there is entrypoint embedded in address but not specified
        // in instruction.
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye%foo").unwrap();
        run_contract_test(
            addr.clone(),
            Some(&[(Entrypoint::try_from("foo").unwrap(), Type::Int)]),
            stk![V::Address(addr.clone())],
            stk![TypedValue::new_option(Some(V::Contract(addr)))],
            Contract(Type::Int, Entrypoint::default()),
            Some(
                tc_cost::ty_eq(Type::Int.size_for_gas(), Type::Int.size_for_gas())
                    .unwrap()
                    + tc_cost::FIND_ENTRYPOINT
                    + interpret_cost::CONTRACT
                    + interpret_cost::INTERPRET_RET,
            ),
        );

        // When there is no entrypoint embedded in address but one was specified
        // in instruction.
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye").unwrap();
        let expected_address: Address = Address {
            entrypoint: Entrypoint::try_from("foo").unwrap(),
            ..addr.clone()
        };
        run_contract_test(
            addr.clone(),
            Some(&[(Entrypoint::try_from("foo").unwrap(), Type::Int)]),
            stk![V::Address(addr)],
            stk![TypedValue::new_option(Some(V::Contract(expected_address)))],
            Contract(Type::Int, Entrypoint::try_from("foo").unwrap()),
            Some(
                tc_cost::ty_eq(Type::Int.size_for_gas(), Type::Int.size_for_gas())
                    .unwrap()
                    + tc_cost::FIND_ENTRYPOINT
                    + interpret_cost::CONTRACT
                    + interpret_cost::INTERPRET_RET,
            ),
        );

        // When there is entrypoint embedded in address and also one was specified
        // in instruction and they does not match.
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye%bar").unwrap();
        run_contract_test(
            addr.clone(),
            Some(&[(Entrypoint::try_from("foo").unwrap(), Type::Int)]),
            stk![V::Address(addr)],
            stk![TypedValue::new_option(None)],
            Contract(Type::Int, Entrypoint::try_from("foo").unwrap()),
            None,
        );

        // When there is no contract at the address.
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye%bar").unwrap();
        run_contract_test(
            addr.clone(),
            None,
            stk![V::Address(addr)],
            stk![TypedValue::new_option(None)],
            Contract(Type::Int, Entrypoint::default()),
            None,
        );

        // When there is a contract at the address but the parameter type is different.
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye").unwrap();
        run_contract_test(
            addr.clone(),
            Some(&[(Entrypoint::default(), Type::String)]),
            stk![V::Address(addr)],
            stk![TypedValue::new_option(None)],
            Contract(Type::Int, Entrypoint::default()),
            None,
        );

        // When there is a contract at the address but the parameter type of the entrypoint is different.
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye").unwrap();
        run_contract_test(
            addr.clone(),
            Some(&[
                (Entrypoint::try_from("bar").unwrap(), Type::Int),
                (Entrypoint::try_from("foo").unwrap(), Type::String),
            ]),
            stk![V::Address(addr)],
            stk![TypedValue::new_option(None)],
            Contract(Type::Int, Entrypoint::try_from("foo").unwrap()),
            None,
        );

        // When there is a contract at the address and the parameter type of the entrypoint is
        // correct.
        let addr = Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye").unwrap();
        let expected_address: Address = Address {
            entrypoint: Entrypoint::try_from("foo").unwrap(),
            ..addr.clone()
        };
        run_contract_test(
            addr.clone(),
            Some(&[
                (Entrypoint::try_from("bar").unwrap(), Type::String),
                (Entrypoint::try_from("foo").unwrap(), Type::Int),
            ]),
            stk![V::Address(addr)],
            stk![TypedValue::new_option(Some(V::Contract(expected_address)))],
            Contract(Type::Int, Entrypoint::try_from("foo").unwrap()),
            None,
        );

        // When the address is implicit.
        let addr: Address =
            Address::try_from("tz3McZuemh7PCYG2P57n5mN8ecz56jCfSBR6").unwrap();
        let expected_address: Address = Address {
            entrypoint: Entrypoint::default(),
            ..addr.clone()
        };
        run_contract_test(
            addr.clone(),
            None,
            stk![V::Address(addr)],
            stk![TypedValue::new_option(Some(V::Contract(expected_address)))],
            Contract(Type::Unit, Entrypoint::default()),
            None,
        );

        // When the address is implicit.and contract type is Ticket
        let addr: Address =
            Address::try_from("tz3McZuemh7PCYG2P57n5mN8ecz56jCfSBR6").unwrap();
        let expected_address: Address = Address {
            entrypoint: Entrypoint::default(),
            ..addr.clone()
        };
        run_contract_test(
            addr.clone(),
            None,
            stk![V::Address(addr)],
            stk![TypedValue::new_option(Some(V::Contract(expected_address)))],
            Contract(Type::new_ticket(Type::Unit), Entrypoint::default()),
            None,
        );

        // When the address is implicit and the Contract calls type is something other then unit
        let addr: Address =
            Address::try_from("tz3McZuemh7PCYG2P57n5mN8ecz56jCfSBR6").unwrap();
        run_contract_test(
            addr.clone(),
            None,
            stk![V::Address(addr)],
            stk![TypedValue::new_option(None)],
            Contract(Type::Int, Entrypoint::default()),
            None,
        );

        // When the address is implicit and contains an entrypoint
        let addr: Address =
            Address::try_from("tz3McZuemh7PCYG2P57n5mN8ecz56jCfSBR6%foo").unwrap();
        run_contract_test(
            addr.clone(),
            None,
            stk![V::Address(addr)],
            stk![TypedValue::new_option(None)],
            Contract(Type::Unit, Entrypoint::default()),
            None,
        );

        // When the address is implicit and contract call contains an entrypoint
        let addr: Address =
            Address::try_from("tz3McZuemh7PCYG2P57n5mN8ecz56jCfSBR6%foo").unwrap();
        run_contract_test(
            addr.clone(),
            None,
            stk![V::Address(addr)],
            stk![TypedValue::new_option(None)],
            Contract(Type::Unit, Entrypoint::try_from("foo").unwrap()),
            None,
        );
    }

    #[test]
    fn level() {
        let mut ctx = Ctx::default();
        ctx.level = 70u32.into();
        let mut stack = Stack::new();
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[Level], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::nat(70),]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::LEVEL + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn min_block_time() {
        let mut ctx = Ctx::default();
        ctx.min_block_time = 70u32.into();
        let mut stack = Stack::new();
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[MinBlockTime], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::nat(70),]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::MIN_BLOCK_TIME + interpret_cost::INTERPRET_RET
        );
    }

    // Regression for !21984 review note 3376564679: on a view-body error
    // the iterative driver `?`-returns before the `AfterView` frame can
    // restore the saved view context, leaving the view's
    // self_address/sender/amount/balance installed. `interpret` now calls
    // `restore_pending_view_context` on the error path. This exercises that
    // helper directly: it must reinstall the *outermost* pending view's
    // saved context (matching the recursive interpreter's unwind), not the
    // innermost.
    #[test]
    fn view_context_restored_on_error_unwind() {
        let mut ctx = Ctx::default();
        let orig_self = ctx.self_address.clone();
        let orig_sender = ctx.sender.clone();
        let orig_amount = ctx.amount;
        let orig_balance = ctx.balance;

        let inner: AddressHash =
            "KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye".try_into().unwrap();

        // Frames as they would look mid-unwind from a nested view: the
        // outermost AfterView (lowest index) carries the original context;
        // an inner AfterView carries an intermediate context. The restore
        // must select the outermost.
        let frames = vec![
            super::InterpFrame::AfterView {
                saved_self_address: orig_self.clone(),
                saved_sender: orig_sender.clone(),
                saved_amount: orig_amount,
                saved_balance: orig_balance,
            },
            super::InterpFrame::AfterView {
                saved_self_address: inner.clone(),
                saved_sender: inner.clone(),
                saved_amount: 1,
                saved_balance: 2,
            },
        ];

        // Live context overridden to a view's values (as set_view_context
        // did on view entry).
        ctx.set_view_context(inner.clone(), inner, 999, 12345);
        assert_ne!(
            ctx.self_address, orig_self,
            "precondition: context overridden"
        );

        super::restore_pending_view_context(&mut ctx, &frames);

        assert_eq!(
            ctx.self_address, orig_self,
            "self_address restored to outermost"
        );
        assert_eq!(ctx.sender, orig_sender);
        assert_eq!(ctx.amount, orig_amount);
        assert_eq!(ctx.balance, orig_balance);
    }

    /// Regression for L2-1659: VIEW must replay L1's two callsite type
    /// equality checks (callee output vs caller-requested return type, and
    /// caller argument type vs callee input type) and push `None` on
    /// mismatch. Before the fix MIR discarded the caller argument type and
    /// never compared the requested return type, so it executed the target
    /// view anyway and returned `Some(value)` where L1 returns `None`.
    #[cfg(feature = "text-parser")]
    #[test]
    fn view_replays_l1_caller_callee_type_checks() {
        use crate::ast::View;
        use crate::parser::test_helpers::parse;

        // Target view, valid on its own: input `nat`, output `string`; the
        // body drops the `(input, storage)` pair and returns "ok".
        let kt1: AddressHash = "KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye".try_into().unwrap();
        let view = View {
            input_type: Type::Nat,
            output_type: Type::String,
            code: parse(r#"{ DROP ; PUSH string "ok" }"#).unwrap(),
        };
        let mut ctx = Ctx::default();
        ctx.views =
            HashMap::from([(kt1.clone(), HashMap::from([("v".to_string(), view)]))]);
        ctx.storage = HashMap::from([(kt1.clone(), (Type::Unit, V::Unit))]);

        let address = V::Address(addr::Address {
            hash: kt1,
            entrypoint: Entrypoint::default(),
        });

        // Input-type mismatch (the PoC): caller passes `unit`, view expects
        // `nat`. L1 returns None; pre-fix MIR returned Some("ok").
        let mut stack = stk![address.clone(), V::Unit];
        interpret(
            &[IView {
                name: "v".to_string(),
                arg_type: Type::Unit,
                return_type: Type::String,
            }],
            &mut ctx,
            &mut stack,
        )
        .unwrap();
        assert_eq!(
            stack,
            stk![V::Option(None)],
            "input-type mismatch must give None"
        );

        // Output-type mismatch: caller requests `nat`, view outputs `string`.
        let mut stack = stk![address.clone(), V::nat(5)];
        interpret(
            &[IView {
                name: "v".to_string(),
                arg_type: Type::Nat,
                return_type: Type::Nat,
            }],
            &mut ctx,
            &mut stack,
        )
        .unwrap();
        assert_eq!(
            stack,
            stk![V::Option(None)],
            "output-type mismatch must give None"
        );

        // Both types match: the view executes and returns Some("ok").
        let mut stack = stk![address, V::nat(5)];
        interpret(
            &[IView {
                name: "v".to_string(),
                arg_type: Type::Nat,
                return_type: Type::String,
            }],
            &mut ctx,
            &mut stack,
        )
        .unwrap();
        assert_eq!(
            stack,
            stk![V::new_option(Some(V::String("ok".into())))],
            "matching types must execute the view"
        );
    }

    #[test]
    fn self_address() {
        let addr =
            super::Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye").unwrap();
        let mut ctx = Ctx::default();
        ctx.self_address = addr.hash.clone();
        let mut stack = Stack::new();
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[SelfAddress], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::Address(addr),]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::SELF_ADDRESS + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn sender() {
        let addr =
            super::Address::try_from("KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye").unwrap();
        let mut ctx = Ctx::default();
        ctx.sender = addr.hash.clone();
        let mut stack = Stack::new();
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[Sender], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::Address(addr),]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::SENDER + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn source() {
        let addr = super::PublicKeyHash::try_from("tz1TSbthBCECxmnABv73icw7yyyvUWFLAoSP")
            .unwrap();
        let mut ctx = Ctx::default();
        ctx.source = addr.clone();
        let mut stack = Stack::new();
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[Source], &mut ctx, &mut stack), Ok(()));
        assert_eq!(
            stack,
            stk![V::Address(super::Address {
                hash: addr.into(),
                entrypoint: Entrypoint::default()
            })]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::SOURCE + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn now() {
        let mut ctx = Ctx::default();
        ctx.now = 7000i32.into();
        let mut stack = Stack::new();
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[Now], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::timestamp(7000),]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::NOW + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn implicit_account() {
        let mut ctx = Ctx::default();
        let key_hash =
            PublicKeyHash::try_from("tz3d9na7gPpt5jxdjGBFzoGQigcStHB8w1uq").unwrap();
        let mut stack = stk![V::KeyHash(key_hash)];
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[ImplicitAccount], &mut ctx, &mut stack), Ok(()));
        assert_eq!(
            stack,
            stk![V::Contract(
                super::Address::try_from("tz3d9na7gPpt5jxdjGBFzoGQigcStHB8w1uq").unwrap()
            ),]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::IMPLICIT_ACCOUNT + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn implicit_account_refuses_tz6() {
        use tezos_crypto_rs::PublicKeyWithHash;
        let mut ctx = Ctx::default();
        let key_hash = crate::slh_dsa_vector::key().pk_hash();
        let mut stack = stk![V::KeyHash(key_hash.clone())];
        assert_eq!(
            interpret(&[ImplicitAccount], &mut ctx, &mut stack),
            Err(InterpretError::ForbiddenImplicitAccount(key_hash))
        );
    }

    #[test]
    fn voting_power() {
        let key_hash_1 =
            PublicKeyHash::try_from("tz3d9na7gPpt5jxdjGBFzoGQigcStHB8w1uq").unwrap();
        let key_hash_2 =
            PublicKeyHash::try_from("tz4T8ydHwYeoLHmLNcECYVq3WkMaeVhZ81h7").unwrap();
        let key_hash_3 =
            PublicKeyHash::try_from("tz3hpojUX9dYL5KLusv42SCBiggB77a2QLGx").unwrap();

        let mut ctx = Ctx::default();
        ctx.set_voting_powers([
            (key_hash_1.clone(), 30u32.into()),
            (key_hash_2.clone(), 50u32.into()),
        ]);
        let mut stack = stk![TypedValue::KeyHash(key_hash_2.clone())];
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[VotingPower], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::nat(50)]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::VOTING_POWER + interpret_cost::INTERPRET_RET
        );

        // When key_hash is not in context.
        let mut ctx = Ctx::default();
        ctx.set_voting_powers([(key_hash_1, 30u32.into()), (key_hash_2, 50u32.into())]);
        let mut stack = stk![TypedValue::KeyHash(key_hash_3)];
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[VotingPower], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::nat(0)]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::VOTING_POWER + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    fn total_voting_power() {
        let key_hash_1 =
            PublicKeyHash::try_from("tz3d9na7gPpt5jxdjGBFzoGQigcStHB8w1uq").unwrap();
        let key_hash_2 =
            PublicKeyHash::try_from("tz4T8ydHwYeoLHmLNcECYVq3WkMaeVhZ81h7").unwrap();
        let mut ctx = Ctx::default();
        ctx.set_voting_powers([(key_hash_1, 30u32.into()), (key_hash_2, 50u32.into())]);
        let mut stack = Stack::new();
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(interpret(&[TotalVotingPower], &mut ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::nat(80)]);
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::TOTAL_VOTING_POWER + interpret_cost::INTERPRET_RET
        );
    }

    #[cfg(feature = "text-parser")]
    #[test]
    fn emit() {
        use crate::ast::annotations::FieldAnnotation;

        let mut ctx = Ctx::default();
        ctx.set_operation_counter(100);

        let mut stack = stk![TypedValue::nat(20)];
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(
            interpret(
                &[Instruction::Emit {
                    tag: Some(FieldAnnotation::from_str_unchecked("mytag")),
                    arg_ty: Left(Type::Nat)
                }],
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![TypedValue::new_operation(
                Operation::Emit(super::Emit {
                    tag: Some(FieldAnnotation::from_str_unchecked("mytag")),
                    value: RcTypedValue::new(TypedValue::nat(20)),
                    arg_ty: Left(Type::Nat)
                }),
                100
            )]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::EMIT + interpret_cost::INTERPRET_RET
        );

        // When type contain annotations
        let mut ctx = Ctx::default();
        ctx.set_operation_counter(100);
        use crate::parser::test_helpers::parse;

        let mut stack = stk![TypedValue::nat(20)];
        let start_milligas = ctx.gas().milligas().unwrap();
        let emit_type_mich = parse("pair (int %f1) (int %f2)").unwrap();
        assert_eq!(
            interpret(
                &[Instruction::Emit {
                    tag: Some(FieldAnnotation::from_str_unchecked("mytag")),
                    arg_ty: Or::Right(emit_type_mich.clone())
                }],
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![TypedValue::new_operation(
                Operation::Emit(super::Emit {
                    tag: Some(FieldAnnotation::from_str_unchecked("mytag")),
                    value: RcTypedValue::new(TypedValue::nat(20)),
                    arg_ty: Or::Right(emit_type_mich)
                }),
                100
            )]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::EMIT + interpret_cost::INTERPRET_RET
        );
    }

    #[test]
    #[cfg(feature = "bls")]
    fn pairing_check() {
        let mut stack = stk![V::List(MichelsonList::from(vec![
            V::new_pair(
                V::new_bls12381_g1(bls::G1::one()),
                V::new_bls12381_g2(bls::G2::one())
            ),
            V::new_pair(
                V::new_bls12381_g1(bls::G1::one()),
                V::new_bls12381_g2(bls::G2::neg_one())
            )
        ]))];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&PairingCheck, ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::Bool(true)]);
        assert!(Ctx::default().gas.milligas().unwrap() > ctx.gas().milligas().unwrap());
    }

    mod mul {
        use super::*;

        #[track_caller]
        fn test_mul(
            overload: overloads::Mul,
            input1: TypedValue,
            input2: TypedValue,
            output: TypedValue,
        ) {
            let mut stack = stk![input2, input1];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&Mul(overload), ctx, &mut stack), Ok(()));
            assert_eq!(stack, stk![output]);
            // assert some gas is consumed, exact values are subject to change
            assert!(
                Ctx::default().gas.milligas().unwrap() > ctx.gas().milligas().unwrap()
            );
        }

        #[cfg(feature = "bls")]
        use crate::bls::*;
        #[cfg(feature = "bls")]
        use TypedValue as V;

        #[cfg(feature = "bls")]
        macro_rules! test {
            ($overload:ident, $i1:expr, $i2:expr, $out:expr $(,)*) => {
                #[test]
                #[allow(non_snake_case)]
                fn $overload() {
                    test_mul(overloads::Mul::$overload, $i1, $i2, $out);
                }
            };
        }

        // NB: actual bls arithmetic is tested in the bls module, here we only
        // need to check the interpreter works.
        #[cfg(feature = "bls")]
        test!(
            Bls12381G1Bls12381Fr,
            V::new_bls12381_g1(G1::one()),
            V::Bls12381Fr(Fr::one()),
            V::new_bls12381_g1(G1::one()),
        );

        #[cfg(feature = "bls")]
        test!(
            Bls12381G2Bls12381Fr,
            V::new_bls12381_g2(G2::one()),
            V::Bls12381Fr(Fr::one()),
            V::new_bls12381_g2(G2::one()),
        );

        #[cfg(feature = "bls")]
        test!(
            Bls12381FrBls12381Fr,
            V::Bls12381Fr(Fr::one()),
            V::Bls12381Fr(Fr::one()),
            V::Bls12381Fr(Fr::one()),
        );

        #[cfg(feature = "bls")]
        test!(
            NatBls12381Fr,
            V::Nat(1u8.into()),
            V::Bls12381Fr(Fr::one()),
            V::Bls12381Fr(Fr::one()),
        );

        #[cfg(feature = "bls")]
        test!(
            IntBls12381Fr,
            V::Int(1.into()),
            V::Bls12381Fr(Fr::one()),
            V::Bls12381Fr(Fr::one()),
        );

        #[cfg(feature = "bls")]
        test!(
            Bls12381FrNat,
            V::Bls12381Fr(Fr::one()),
            V::Nat(1u8.into()),
            V::Bls12381Fr(Fr::one()),
        );

        #[cfg(feature = "bls")]
        test!(
            Bls12381FrInt,
            V::Bls12381Fr(Fr::one()),
            V::Int(1.into()),
            V::Bls12381Fr(Fr::one()),
        );

        macro_rules! test_nats {
            ($overload:ident, $con1:expr, $con2:expr, $con3:expr) => {
                #[test]
                #[allow(non_snake_case)]
                fn $overload() {
                    test_mul(
                        overloads::Mul::$overload,
                        $con1(0),
                        $con2(0),
                        $con3(0u32.into()),
                    );
                    test_mul(
                        overloads::Mul::$overload,
                        $con1(1),
                        $con2(0),
                        $con3(0u32.into()),
                    );
                    test_mul(
                        overloads::Mul::$overload,
                        $con1(0),
                        $con2(1),
                        $con3(0u32.into()),
                    );
                    test_mul(
                        overloads::Mul::$overload,
                        $con1(1),
                        $con2(1),
                        $con3(1u32.into()),
                    );
                    test_mul(
                        overloads::Mul::$overload,
                        $con1(100500),
                        $con2(1),
                        $con3(100500u32.into()),
                    );
                    test_mul(
                        overloads::Mul::$overload,
                        $con1(1),
                        $con2(100500),
                        $con3(100500u32.into()),
                    );
                    test_mul(
                        overloads::Mul::$overload,
                        $con1(100500),
                        $con2(100500),
                        $con3(10100250000i64.try_into().unwrap()),
                    );
                }
            };
        }

        mod naturals {
            use super::*;
            test_nats!(NatNat, V::nat, V::nat, V::nat);
            test_nats!(NatInt, V::nat, V::int, V::Int);
            test_nats!(IntNat, V::int, V::nat, V::Int);
            test_nats!(IntInt, V::int, V::int, V::Int);
            test_nats!(MutezNat, V::Mutez, V::nat, V::Mutez);
            test_nats!(NatMutez, V::nat, V::Mutez, V::Mutez);
        }
        mod negatives {
            use super::*;

            #[test]
            fn int_int() {
                use overloads::Mul::*;
                test_mul(IntInt, V::int(-1), V::int(0), V::int(0));
                test_mul(IntInt, V::int(0), V::int(-1), V::int(0));
                test_mul(IntInt, V::int(-1), V::int(-1), V::int(1));
                test_mul(IntInt, V::int(-100500), V::int(-1), V::int(100500));
                test_mul(IntInt, V::int(-1), V::int(-100500), V::int(100500));
                test_mul(
                    IntInt,
                    V::int(-100500),
                    V::int(-100500),
                    V::int(10100250000i64),
                );
            }

            #[test]
            fn nat_int() {
                use overloads::Mul::*;
                test_mul(NatInt, V::nat(0), V::int(-1), V::int(0));
                test_mul(NatInt, V::nat(1), V::int(-1), V::int(-1));
                test_mul(NatInt, V::nat(100500), V::int(-1), V::int(-100500));
                test_mul(NatInt, V::nat(1), V::int(-100500), V::int(-100500));
                test_mul(
                    NatInt,
                    V::nat(100500),
                    V::int(-100500),
                    V::int(-10100250000i64),
                );
            }
            #[test]
            fn int_nat() {
                use overloads::Mul::*;
                test_mul(IntNat, V::int(-0), V::nat(1), V::int(0));
                test_mul(IntNat, V::int(-1), V::nat(1), V::int(-1));
                test_mul(IntNat, V::int(-100500), V::nat(1), V::int(-100500));
                test_mul(IntNat, V::int(-1), V::nat(100500), V::int(-100500));
                test_mul(
                    IntNat,
                    V::int(-100500),
                    V::nat(100500),
                    V::int(-10100250000i64),
                );
            }
        }
    }

    mod ediv {
        use super::*;

        #[track_caller]
        fn test_ediv(
            overload: overloads::EDiv,
            input1: TypedValue,
            input2: TypedValue,
            output: TypedValue,
        ) {
            let mut stack = stk![input2, input1];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&EDiv(overload), ctx, &mut stack), Ok(()));
            assert_eq!(stack, stk![output]);
            // assert some gas is consumed, exact values are subject to change
            assert!(
                Ctx::default().gas.milligas().unwrap() > ctx.gas().milligas().unwrap()
            );
        }

        macro_rules! test {
            ($name:ident, $overload:ident, $i1:expr, $i2:expr, $out:expr $(,)*) => {
                #[test]
                #[allow(non_snake_case)]
                fn $name() {
                    test_ediv(overloads::EDiv::$overload, $i1, $i2, $out);
                }
            };
        }

        test!(
            IntIntPosPosHigherExact,
            IntInt,
            V::int(35),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(5), V::nat(0)))),
        );

        test!(
            IntIntPosPosHigher,
            IntInt,
            V::int(23),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(3), V::nat(2)))),
        );

        test!(
            IntIntPosPosLower,
            IntInt,
            V::int(4),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(4)))),
        );

        test!(
            IntIntNegPosHigherExact,
            IntInt,
            V::int(-35),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(-5), V::nat(0)))),
        );

        test!(
            IntIntNegPosHigher,
            IntInt,
            V::int(-23),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(-4), V::nat(5)))),
        );

        test!(
            IntIntNegPosLower,
            IntInt,
            V::int(-4),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(-1), V::nat(3)))),
        );

        test!(
            IntIntPosNegHigherExact,
            IntInt,
            V::int(35),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(-5), V::nat(0)))),
        );

        test!(
            IntIntPosNegHigher,
            IntInt,
            V::int(23),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(-3), V::nat(2)))),
        );

        test!(
            IntIntPosNegLower,
            IntInt,
            V::int(4),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(4)))),
        );

        test!(
            IntIntNegNegHigherExact,
            IntInt,
            V::int(-35),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(5), V::nat(0)))),
        );

        test!(
            IntIntNegNegHigher,
            IntInt,
            V::int(-23),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(4), V::nat(5)))),
        );

        test!(
            IntIntNegNegLower,
            IntInt,
            V::int(-4),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(1), V::nat(3)))),
        );

        test!(
            IntIntZeroNeg,
            IntInt,
            V::int(0),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(0)))),
        );

        test!(
            IntIntZeroPos,
            IntInt,
            V::int(0),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(0)))),
        );

        test!(
            IntNatPosPosHigherExact,
            IntNat,
            V::int(35),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::int(5), V::nat(0)))),
        );

        test!(
            IntNatPosPosHigher,
            IntNat,
            V::int(23),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::int(3), V::nat(2)))),
        );

        test!(
            IntNatPosPosLower,
            IntNat,
            V::int(4),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(4)))),
        );

        test!(
            IntNatNegPosHigherExact,
            IntNat,
            V::int(-35),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::int(-5), V::nat(0)))),
        );

        test!(
            IntNatNegPosHigher,
            IntNat,
            V::int(-23),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::int(-4), V::nat(5)))),
        );

        test!(
            IntNatNegPosLower,
            IntNat,
            V::int(-4),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::int(-1), V::nat(3)))),
        );

        test!(
            IntNatZeroPos,
            IntNat,
            V::int(0),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(0)))),
        );

        test!(
            NatIntPosPosHigherExact,
            NatInt,
            V::nat(35),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(5), V::nat(0)))),
        );

        test!(
            NatIntPosPosHigher,
            NatInt,
            V::nat(23),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(3), V::nat(2)))),
        );

        test!(
            NatIntPosPosLower,
            NatInt,
            V::nat(4),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(4)))),
        );

        test!(
            NatIntPosNegHigherExact,
            NatInt,
            V::nat(35),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(-5), V::nat(0)))),
        );

        test!(
            NatIntPosNegHigher,
            NatInt,
            V::nat(23),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(-3), V::nat(2)))),
        );

        test!(
            NatIntPosNegLower,
            NatInt,
            V::nat(4),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(4)))),
        );

        test!(
            NatIntZeroPos,
            NatInt,
            V::nat(0),
            V::int(7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(0)))),
        );

        test!(
            NatIntZeroNeg,
            NatInt,
            V::nat(0),
            V::int(-7),
            V::new_option(Some(V::new_pair(V::int(0), V::nat(0)))),
        );

        test!(
            NatNatPosPosHigherExact,
            NatNat,
            V::nat(35),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::nat(5), V::nat(0)))),
        );

        test!(
            NatNatPosPosHigher,
            NatNat,
            V::nat(23),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::nat(3), V::nat(2)))),
        );

        test!(
            NatNatPosPosLower,
            NatNat,
            V::nat(4),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::nat(0), V::nat(4)))),
        );

        test!(
            NatNatZeroPos,
            NatNat,
            V::nat(0),
            V::nat(7),
            V::new_option(Some(V::new_pair(V::nat(0), V::nat(0)))),
        );

        test!(
            IntIntNegDivZero,
            IntInt,
            V::int(-4),
            V::int(0),
            V::Option(None),
        );

        test!(
            IntIntPosDivZero,
            IntInt,
            V::int(4),
            V::int(0),
            V::Option(None),
        );

        test!(
            NatIntPosDivZero,
            NatInt,
            V::nat(4),
            V::int(0),
            V::Option(None),
        );

        test!(
            IntNatPosDivZero,
            IntNat,
            V::int(4),
            V::nat(0),
            V::Option(None),
        );

        test!(
            IntNatNegDivZero,
            IntNat,
            V::int(-4),
            V::nat(0),
            V::Option(None),
        );

        test!(
            NatNatPosDivZero,
            NatNat,
            V::nat(4),
            V::nat(0),
            V::Option(None),
        );
    }

    mod neg {
        use super::*;

        #[track_caller]
        fn test_neg(overload: overloads::Neg, input: TypedValue, output: TypedValue) {
            let mut stack = stk![input];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&Neg(overload), ctx, &mut stack), Ok(()));
            assert_eq!(stack, stk![output]);
            // assert some gas is consumed, exact values are subject to change
            assert!(
                Ctx::default().gas.milligas().unwrap() > ctx.gas().milligas().unwrap()
            );
        }

        #[cfg(feature = "bls")]
        use crate::bls::*;
        #[cfg(feature = "bls")]
        use TypedValue as V;

        macro_rules! test {
            ($overload:ident, $inp:expr, $out:expr $(,)*) => {
                #[test]
                #[allow(non_snake_case)]
                fn $overload() {
                    test_neg(overloads::Neg::$overload, $inp, $out);
                }
            };
        }

        // NB: actual bls arithmetic is tested in the bls module, here we only
        // need to check the interpreter works.

        #[cfg(feature = "bls")]
        test!(
            Bls12381G1,
            V::new_bls12381_g1(G1::one()),
            V::new_bls12381_g1(G1::neg_one()),
        );

        #[cfg(feature = "bls")]
        test!(
            Bls12381G2,
            V::new_bls12381_g2(G2::one()),
            V::new_bls12381_g2(G2::neg_one()),
        );

        #[cfg(feature = "bls")]
        test!(
            Bls12381Fr,
            V::Bls12381Fr(Fr::one()),
            V::Bls12381Fr(-Fr::one()),
        );

        mod positive {
            use super::*;
            test!(Int, V::int(100500), V::int(-100500));
            test!(Nat, V::nat(100500), V::int(-100500));
        }

        mod negative {
            use super::*;
            test!(Int, V::int(-100500), V::int(100500));
        }

        mod zero {
            use super::*;
            test!(Int, V::int(0), V::int(0));
            test!(Nat, V::nat(0), V::int(0));
        }
    }

    mod lsl {
        use super::*;

        #[track_caller]
        fn test_lsl(
            overload: overloads::Lsl,
            input1: TypedValue,
            input2: TypedValue,
            output: TypedValue,
        ) {
            let mut stack = stk![input2, input1];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&Lsl(overload), ctx, &mut stack), Ok(()));
            assert_eq!(stack, stk![output]);
            // assert some gas is consumed, exact values are subject to change
            assert!(
                Ctx::default().gas.milligas().unwrap() > ctx.gas().milligas().unwrap()
            );
        }

        macro_rules! test {
            ($name:ident, $overload:ident, $i1:expr, $i2:expr, $out:expr $(,)*) => {
                #[test]
                #[allow(non_snake_case)]
                fn $name() {
                    test_lsl(overloads::Lsl::$overload, $i1, $i2, $out);
                }
            };
        }

        test!(
            Case1,
            Bytes,
            V::Bytes(hex::decode("06").unwrap()),
            V::nat(0),
            V::Bytes(hex::decode("06").unwrap()),
        );

        test!(
            Case2,
            Bytes,
            V::Bytes(hex::decode("06").unwrap()),
            V::nat(1),
            V::Bytes(hex::decode("000c").unwrap()),
        );

        test!(
            Case3,
            Bytes,
            V::Bytes(hex::decode("06").unwrap()),
            V::nat(8),
            V::Bytes(hex::decode("0600").unwrap()),
        );

        test!(
            Case4,
            Bytes,
            V::Bytes(hex::decode("0006").unwrap()),
            V::nat(1),
            V::Bytes(hex::decode("00000c").unwrap()),
        );
    }

    mod lsr {
        use super::*;

        #[track_caller]
        fn test_lsr(
            overload: overloads::Lsr,
            input1: TypedValue,
            input2: TypedValue,
            output: TypedValue,
        ) {
            let mut stack = stk![input2, input1];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&Lsr(overload), ctx, &mut stack), Ok(()));
            assert_eq!(stack, stk![output]);
            // assert some gas is consumed, exact values are subject to change
            assert!(
                Ctx::default().gas.milligas().unwrap() > ctx.gas().milligas().unwrap()
            );
        }

        macro_rules! test {
            ($name:ident, $overload:ident, $i1:expr, $i2:expr, $out:expr $(,)*) => {
                #[test]
                #[allow(non_snake_case)]
                fn $name() {
                    test_lsr(overloads::Lsr::$overload, $i1, $i2, $out);
                }
            };
        }

        test!(
            Case1,
            Bytes,
            V::Bytes(hex::decode("06").unwrap()),
            V::nat(1),
            V::Bytes(hex::decode("03").unwrap()),
        );

        test!(
            Case2,
            Bytes,
            V::Bytes(hex::decode("06").unwrap()),
            V::nat(8),
            V::Bytes(hex::decode("").unwrap()),
        );

        test!(
            Case3,
            Bytes,
            V::Bytes(hex::decode("0006").unwrap()),
            V::nat(1),
            V::Bytes(hex::decode("0003").unwrap()),
        );

        test!(
            Case4,
            Bytes,
            V::Bytes(hex::decode("0006").unwrap()),
            V::nat(8),
            V::Bytes(hex::decode("00").unwrap()),
        );

        test!(
            Case5,
            Bytes,
            V::Bytes(hex::decode("001234").unwrap()),
            V::nat(0),
            V::Bytes(hex::decode("001234").unwrap()),
        );

        test!(
            Case6,
            Bytes,
            V::Bytes(hex::decode("001234").unwrap()),
            V::nat(30),
            V::Bytes(hex::decode("").unwrap()),
        );
    }

    #[test]
    fn test_sub_mutez() {
        fn test(v1: i64, v2: i64, res: Option<i64>) {
            let mut stack = stk![V::Mutez(v2), V::Mutez(v1)];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&SubMutez, ctx, &mut stack), Ok(()));
            assert_eq!(stack, stk![V::new_option(res.map(V::Mutez))]);
            // assert some gas is consumed, exact values are subject to change
            assert!(
                Ctx::default().gas.milligas().unwrap() > ctx.gas().milligas().unwrap()
            );
        }
        test(0, 0, Some(0));
        test(0, 1, None);
        test(1, 0, Some(1));
        test(1, 1, Some(0));
        test(1, 2, None);
        test(100500, 100, Some(100400));
        test(100500, 100500, Some(0));
        test(100500, 100500700, None);
    }

    #[test]
    fn test_dig() {
        let mut stack = stk![V::Unit, V::nat(10), V::int(20), V::Bool(true), V::nat(5)];
        let expected_stack =
            stk![V::nat(10), V::int(20), V::Bool(true), V::nat(5), V::Unit,];
        let mut ctx = Ctx::default();
        assert!(interpret_one(&Dig(4), &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn test_dug() {
        let mut stack = stk![V::Unit, V::nat(10), V::int(20), V::Bool(true), V::nat(5)];
        let expected_stack =
            stk![V::nat(5), V::Unit, V::nat(10), V::int(20), V::Bool(true),];
        let mut ctx = Ctx::default();
        assert!(interpret_one(&Dug(4), &mut ctx, &mut stack).is_ok());
        assert_eq!(stack, expected_stack);
    }

    #[test]
    fn unpack() {
        let mut stack = stk![V::Bytes(hex::decode("0500f1a2f3ad07").unwrap())];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&Unpack(Type::Int), ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(Some(V::int(-987654321)))]);
        assert!(ctx.gas().milligas().unwrap() < Ctx::default().gas.milligas().unwrap());
    }

    #[test]
    fn unpack_failure_charges_size_dependent_penalty() {
        // L2-1656: a failing UNPACK of a packed (0x05) payload must charge L1's
        // size-dependent unpack_failed penalty before pushing None. Without the
        // fix only the flat unpack + decode is charged, well below the penalty.
        let check = |payload: Vec<u8>, ty: Type| {
            let len = payload.len() - 1;
            let ctx = &mut Ctx::default();
            let before = ctx.gas().milligas().unwrap();
            let mut stack = stk![V::Bytes(payload)];
            assert_eq!(interpret_one(&Unpack(ty), ctx, &mut stack), Ok(()));
            assert_eq!(stack, stk![V::new_option(None)]);
            let consumed = before - ctx.gas().milligas().unwrap();
            assert!(consumed >= interpret_cost::unpack_failed(len).unwrap());
        };
        // Typecheck failure: a packed int UNPACKed as `string` decodes but
        // fails to typecheck.
        check(hex::decode("0500f1a2f3ad07").unwrap(), Type::String);
        // Binary-decode failure: 0x05 tag followed by an invalid Micheline tag.
        check(hex::decode("05ffffffff").unwrap(), Type::Int);
    }

    #[test]
    fn unpack_failure_without_pack_tag_charges_no_penalty() {
        // L2-1656: the unpack_failed penalty is charged only for packed
        // (0x05) payloads. A non-0x05 payload fails to unpack (no pack tag)
        // and must NOT be charged the penalty, pinning the
        // `bytes.first() == Some(&0x05)` guard.
        let payload = hex::decode("00ffffffff").unwrap();
        let ctx = &mut Ctx::default();
        let before = ctx.gas().milligas().unwrap();
        let mut stack = stk![V::Bytes(payload.clone())];
        assert_eq!(interpret_one(&Unpack(Type::Int), ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(None)]);
        let consumed = before - ctx.gas().milligas().unwrap();
        // No penalty: consumed stays far below unpack_failed, which the guard
        // would otherwise add for a payload of this size.
        assert!(consumed < interpret_cost::unpack_failed(payload.len() - 1).unwrap());
    }

    /// L2-1377: `UNPACK address` must accept entrypoint bytes outside
    /// the Michelson script-source charset, matching Tezos L1. Each
    /// payload below is the optimized PACK of a `tz1...%<ep>` address:
    /// 0x05 (watermark) || 0x0a (Bytes tag) || u32-BE length || 22-byte
    /// address hash || entrypoint bytes.
    #[test]
    fn unpack_address_l2_1377_relaxed_entrypoint() {
        use crate::ast::michelson_address::Address;

        // hash + "!" (one byte ep), L1 accepts; MIR used to reject.
        let payload =
            hex::decode("050a0000001700007b09f782e0bcd67739510afa819d85976119d5ef21")
                .unwrap();
        let mut stack = stk![V::Bytes(payload)];
        let ctx = &mut Ctx::default();
        assert_eq!(
            interpret_one(&Unpack(Type::Address), ctx, &mut stack),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![V::new_option(Some(V::Address(
                Address::from_base58_check("tz1WrbkDrzKVqcGXkjw4Qk4fXkjXpAJuNP1j%!")
                    .unwrap()
            )))]
        );

        // hash + ".foo" (first-char dot, L1 accepts; MIR used to reject).
        let payload = hex::decode(
            "050a0000001a00007b09f782e0bcd67739510afa819d85976119d5ef2e666f6f",
        )
        .unwrap();
        let mut stack = stk![V::Bytes(payload)];
        let ctx = &mut Ctx::default();
        assert_eq!(
            interpret_one(&Unpack(Type::Address), ctx, &mut stack),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![V::new_option(Some(V::Address(
                Address::from_base58_check("tz1WrbkDrzKVqcGXkjw4Qk4fXkjXpAJuNP1j%.foo")
                    .unwrap()
            )))]
        );

        // hash + 0xff (non-UTF-8 ep byte, the issue's `ep_nonascii` case).
        // L1 stores the entrypoint name as a raw byte string and accepts
        // this; MIR now matches. The decoded address is built via
        // `from_bytes` because a non-UTF-8 entrypoint has no readable
        // base58 form.
        let payload =
            hex::decode("050a0000001700007b09f782e0bcd67739510afa819d85976119d5efff")
                .unwrap();
        let mut stack = stk![V::Bytes(payload)];
        let ctx = &mut Ctx::default();
        assert_eq!(
            interpret_one(&Unpack(Type::Address), ctx, &mut stack),
            Ok(())
        );
        let expected = Address::from_bytes(
            &hex::decode("00007b09f782e0bcd67739510afa819d85976119d5efff").unwrap(),
        )
        .unwrap();
        assert_eq!(stack, stk![V::new_option(Some(V::Address(expected)))]);

        // Control: explicit "default" remains forbidden -> None.
        let payload = hex::decode(
            "050a0000001d00007b09f782e0bcd67739510afa819d85976119d5ef64656661756c74",
        )
        .unwrap();
        let mut stack = stk![V::Bytes(payload)];
        let ctx = &mut Ctx::default();
        assert_eq!(
            interpret_one(&Unpack(Type::Address), ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![V::new_option(None)]);

        // Control: > 31 entrypoint bytes is still rejected -> None
        // (shared length bound with L1).
        let mut hex =
            String::from("050a0000003600007b09f782e0bcd67739510afa819d85976119d5ef");
        for _ in 0..32 {
            hex.push_str("71"); // 'q' x 32
        }
        let payload = hex::decode(&hex).unwrap();
        let mut stack = stk![V::Bytes(payload)];
        let ctx = &mut Ctx::default();
        assert_eq!(
            interpret_one(&Unpack(Type::Address), ctx, &mut stack),
            Ok(())
        );
        assert_eq!(stack, stk![V::new_option(None)]);
    }

    #[test]
    fn unpack_bad_input() {
        let mut stack = stk![V::Bytes(hex::decode("05ffff").unwrap())];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&Unpack(Type::Int), ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(None)]);
    }

    #[test]
    fn unpack_bad_type() {
        let mut stack = stk![V::Bytes(hex::decode("0500f1a2f3ad07").unwrap())];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&Unpack(Type::Unit), ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(None)]);
    }

    // L1's string type only accepts newline `\n` (0x0a) and printable ASCII
    // `0x20..=0x7e`. UNPACK string on bytes carrying any other control char
    // (carriage return `\r`, TAB, NUL, ...) must push `None`, not `Some`.
    // Encoding scheme: PACK tag 05, string tag 01, 4-byte big-endian length,
    // payload.
    #[test]
    fn unpack_string_forbidden_char_returns_none() {
        // "a\rb" — the case from L2-1357.
        let cr = hex::decode("050100000003610d62").unwrap();
        // "\t" alone.
        let tab = hex::decode("05010000000109").unwrap();
        // "\0" alone (already exercised by `validate_str`, kept for symmetry).
        let nul = hex::decode("05010000000100").unwrap();
        for payload in [cr, tab, nul] {
            let mut stack = stk![V::Bytes(payload)];
            let ctx = &mut Ctx::default();
            assert_eq!(
                interpret_one(&Unpack(Type::String), ctx, &mut stack),
                Ok(())
            );
            assert_eq!(stack, stk![V::new_option(None)]);
        }
    }

    // Control: a string whose bytes are all in the L1-permitted set still
    // decodes via UNPACK.
    #[test]
    fn unpack_string_allowed_chars_succeeds() {
        // "ab\n~" — all bytes within `0x20..=0x7e ∪ {0x0a}`.
        let payload = hex::decode("05010000000461620a7e").unwrap();
        let mut stack = stk![V::Bytes(payload)];
        let ctx = &mut Ctx::default();
        assert_eq!(
            interpret_one(&Unpack(Type::String), ctx, &mut stack),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![V::new_option(Some(V::String("ab\n~".to_owned())))]
        );
    }

    // Non-canonical zarith encodings must be rejected for every zarith-backed
    // type, matching Tezos L1, which returns `None` for these UNPACK inputs.
    // `0500b9c08100` is `int 12345` with a spurious trailing 0x00 group;
    // `05008100` is `nat 1` encoded non-minimally in two bytes.
    #[test]
    fn unpack_noncanonical_zarith_returns_none() {
        let trailing_zero = || hex::decode("0500b9c08100").unwrap();
        let non_minimal = || hex::decode("05008100").unwrap();
        for ty in [Type::Int, Type::Nat, Type::Mutez, Type::Timestamp] {
            let mut stack = stk![V::Bytes(trailing_zero())];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&Unpack(ty.clone()), ctx, &mut stack), Ok(()));
            assert_eq!(
                stack,
                stk![V::new_option(None)],
                "UNPACK {ty:?} should reject trailing-zero zarith"
            );

            let mut stack = stk![V::Bytes(non_minimal())];
            let ctx = &mut Ctx::default();
            assert_eq!(interpret_one(&Unpack(ty.clone()), ctx, &mut stack), Ok(()));
            assert_eq!(
                stack,
                stk![V::new_option(None)],
                "UNPACK {ty:?} should reject non-minimal zarith"
            );
        }
    }

    // Control: the canonical encoding of `int 12345` (`0500b9c001`) still
    // decodes successfully after the trailing-zero rejection above.
    #[test]
    fn unpack_canonical_zarith_succeeds() {
        let mut stack = stk![V::Bytes(hex::decode("0500b9c001").unwrap())];
        let ctx = &mut Ctx::default();
        assert_eq!(interpret_one(&Unpack(Type::Int), ctx, &mut stack), Ok(()));
        assert_eq!(stack, stk![V::new_option(Some(V::int(12345)))]);
    }

    #[cfg(feature = "text-parser")]
    #[test]
    fn unpack_oversized_annotation() {
        // Regression for L2-1376: UNPACK of a packed lambda
        // `{ DROP ; PUSH @<ann> int 1 }`. L1 caps annotation tokens (sigil
        // included) at 255 bytes, so the 256-byte case must decode to None
        // (matching L1), while 255 still yields Some. The PACK bytes are built
        // directly, since the text parser now rejects oversized annotations.
        fn packed_lambda(ann_len: usize) -> Vec<u8> {
            use crate::parser::test_helpers::parse;
            let mut gas = Gas::default();
            let mut lambda = parse("Lambda_rec { DROP ; DROP ; PUSH int 1 }").unwrap();
            lambda
                .annotate(
                    Annotation::Variable("a".repeat(ann_len - 1).into()),
                    &mut gas,
                )
                .unwrap();
            lambda.encode_for_pack().unwrap().unwrap()
        }

        // 255-byte annotation token: decodes and typechecks -> Some.
        let mut stack = stk![V::Bytes(packed_lambda(255))];
        let ctx = &mut Ctx::default();
        assert_eq!(
            interpret_one(
                &Unpack(Type::new_lambda(Type::Unit, Type::Int)),
                ctx,
                &mut stack
            ),
            Ok(())
        );
        let top = stack
            .pop()
            .expect("UNPACK must leave a result on the stack");
        assert!(
            matches!(&*top, V::Option(Some(_))),
            "255-byte annotation should unpack to Some, got {top:?}"
        );

        // 256-byte annotation token: decode rejects the annotation -> None.
        let mut stack = stk![V::Bytes(packed_lambda(256))];
        let ctx = &mut Ctx::default();
        assert_eq!(
            interpret_one(
                &Unpack(Type::new_lambda(Type::Unit, Type::Int)),
                ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(stack, stk![V::new_option(None)]);
    }

    #[cfg(feature = "text-parser")]
    #[test]
    fn create_contract() {
        use crate::parser::test_helpers::parse;

        let cs_mich = parse(
            "{ parameter unit; storage unit; code { DROP; UNIT; NIL operation; PAIR; }}",
        )
        .unwrap();
        let mut ctx = Ctx::default();
        ctx.set_operation_counter(100);
        let cs = cs_mich
            .split_script(&mut Gas::default())
            .unwrap()
            .typecheck_script(
                ctx.gas(),
                true,
                true,
                crate::context::StatefulAccounts::Enabled,
            )
            .unwrap();
        let expected_addr = "KT1UvfyLytrt71jh63YV4Yex5SmbNXpWHxtg";
        let expected_op = TypedValue::new_operation(
            Operation::CreateContract(super::CreateContract {
                delegate: None,
                amount: 100,
                storage: RcTypedValue::new(TypedValue::Unit),
                code: Rc::new(cs.clone()),
                micheline_code: &cs_mich,
                address: ContractKt1Hash::try_from(expected_addr).unwrap(),
            }),
            100,
        );
        let mut stack = stk![
            TypedValue::Unit,
            TypedValue::Mutez(100),
            TypedValue::new_option(None)
        ];
        let start_milligas = ctx.gas().milligas().unwrap();
        assert_eq!(
            interpret(
                &[CreateContract(Rc::new(cs), &cs_mich)],
                &mut ctx,
                &mut stack
            ),
            Ok(())
        );
        assert_eq!(
            stack,
            stk![
                TypedValue::Address(addr::Address::try_from(expected_addr).unwrap()),
                expected_op
            ]
        );
        assert_eq!(
            start_milligas - ctx.gas().milligas().unwrap(),
            interpret_cost::CREATE_CONTRACT + interpret_cost::INTERPRET_RET
        );
    }

    /// `operation` is duplicable, so a contract can `DUP` one into the
    /// returned `list operation`. Extracting the operations must then not
    /// deep-copy the shared payload once per occurrence: that is unmetered
    /// and unbounded, and a few copies of a large enough parameter exhaust
    /// the kernel's `wasm32` heap, aborting it (L2-1831).
    ///
    /// Asserted on pointer identity — a deep copy still compares equal.
    #[cfg(feature = "text-parser")]
    #[test]
    fn duplicated_outgoing_operations_share_their_parameter() {
        use crate::parser::test_helpers::{parse, parse_contract_script};

        let arena = Arena::new();
        let script = parse_contract_script(
            "parameter bytes;
             storage unit;
             code { DROP ;
                    SELF ; PUSH mutez 0 ; PUSH bytes 0xaabbccdd ;
                    TRANSFER_TOKENS ;
                    NIL operation ; DUP 2 ; CONS ; SWAP ; CONS ;
                    UNIT ; SWAP ; PAIR }",
        )
        .unwrap()
        .split_script(&mut Gas::default())
        .unwrap()
        .typecheck_script(
            &mut Gas::default(),
            true,
            true,
            crate::context::StatefulAccounts::Enabled,
        )
        .unwrap();

        let (ops, _storage) = script
            .interpret(
                &mut Ctx::default(),
                &arena,
                parse("0x").unwrap(),
                &Entrypoint::default(),
                &parse("Unit").unwrap(),
                crate::typechecker::AllowForgedLazyStorageId::No,
            )
            .unwrap();

        let params: Vec<RcTypedValue> = ops
            .map(|op| match op.operation {
                Operation::TransferTokens(tt) => tt.param,
                other => panic!("expected TransferTokens, got {other:?}"),
            })
            .collect();
        assert_eq!(params.len(), 2);
        assert!(
            params[0].ptr_eq(&params[1]),
            "the duplicated operation's parameter was copied"
        );
    }

    #[cfg(feature = "text-parser")]
    #[test]
    fn create_contract_in_parameter_validates_child_views() {
        // L2-1635: a CREATE_CONTRACT reached at runtime through a parameter
        // lambda must have its child views validated like L1 (parse_data ->
        // parse_views), not silently accepted. wrap_parameter is the parameter
        // typecheck site.
        use crate::parser::test_helpers::{parse, parse_contract_script};
        use crate::typechecker::type_props::TypeProperty;
        let arena = Arena::new();
        let script = parse_contract_script(
            "parameter (lambda unit unit); storage unit; code { CDR; NIL operation; PAIR }",
        )
        .unwrap()
        .split_script(&mut Gas::default())
        .unwrap()
        .typecheck_script(&mut Gas::default(), true, false, crate::context::StatefulAccounts::Enabled)
        .unwrap();
        let bad = parse(concat!(
            "{ DROP; UNIT; PUSH mutez 0; NONE key_hash;",
            "  CREATE_CONTRACT",
            "    { parameter unit; storage unit; code { CDR; NIL operation; PAIR };",
            "      view \"bad\" unit (big_map string nat) { DROP; EMPTY_BIG_MAP string nat } };",
            "  DROP; DROP; UNIT }"
        ))
        .unwrap();
        assert_eq!(
            script
                .wrap_parameter(
                    &arena,
                    bad,
                    &Entrypoint::default(),
                    &mut Ctx::default(),
                    AllowForgedLazyStorageId::No,
                )
                .map(|_| ()),
            Err(TcError::InvalidTypeProperty(
                TypeProperty::ViewOutput,
                Type::BigMap(PairBox::new(Type::String, Type::Nat))
            ))
        );
        // A well-formed lambda parameter still typechecks.
        let good = parse("{ DROP; UNIT }").unwrap();
        assert!(script
            .wrap_parameter(
                &arena,
                good,
                &Entrypoint::default(),
                &mut Ctx::default(),
                AllowForgedLazyStorageId::No,
            )
            .is_ok());
    }

    #[cfg(feature = "text-parser")]
    #[test]
    fn three_layered_balanced_entrypoints() {
        use crate::parser::test_helpers::parse;

        let code = r#"{parameter (or (or (or (address %A) (bool %B)) (or (string %C) (key %D))) (or (or (nat %E) (signature %F)) (or (timestamp %G) (unit %H))));
        storage unit ;
        code {
            CDR ;
            NIL operation ;
            PAIR }}"#;

        let cs_mich = parse(code).unwrap();
        let cs = cs_mich
            .split_script(&mut Gas::default())
            .unwrap()
            .typecheck_script(
                &mut Gas::default(),
                true,
                true,
                crate::context::StatefulAccounts::Enabled,
            )
            .unwrap();

        let expected_entrypoints = HashMap::from([
            (
                FieldAnnotation::from_str_unchecked("A"),
                (
                    vec![Direction::Left, Direction::Left, Direction::Left],
                    Type::Address,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("B"),
                (
                    vec![Direction::Left, Direction::Left, Direction::Right],
                    Type::Bool,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("C"),
                (
                    vec![Direction::Left, Direction::Right, Direction::Left],
                    Type::String,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("D"),
                (
                    vec![Direction::Left, Direction::Right, Direction::Right],
                    Type::Key,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("E"),
                (
                    vec![Direction::Right, Direction::Left, Direction::Left],
                    Type::Nat,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("F"),
                (
                    vec![Direction::Right, Direction::Left, Direction::Right],
                    Type::Signature,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("G"),
                (
                    vec![Direction::Right, Direction::Right, Direction::Left],
                    Type::Timestamp,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("H"),
                (
                    vec![Direction::Right, Direction::Right, Direction::Right],
                    Type::Unit,
                ),
            ),
            (
                FieldAnnotation::default(),
                (
                    Vec::new(),
                    Type::new_or(
                        Type::new_or(
                            Type::new_or(Type::Address, Type::Bool),
                            Type::new_or(Type::String, Type::Key),
                        ),
                        Type::new_or(
                            Type::new_or(Type::Nat, Type::Signature),
                            Type::new_or(Type::Timestamp, Type::Unit),
                        ),
                    ),
                ),
            ),
        ]);

        // Check that each entrypoint is parsed correctly
        for (entrypoint, (path, ty)) in expected_entrypoints {
            match cs.annotations.get(&entrypoint) {
                Some((parsed_path, parsed_ty)) => {
                    assert_eq!(
                        parsed_path, &path,
                        "Incorrect path for entrypoint: {entrypoint:?}"
                    );
                    assert_eq!(
                        parsed_ty, &ty,
                        "Incorrect type for entrypoint: {entrypoint:?}"
                    );
                }
                _ => panic!("Entrypoint not parsed: {entrypoint:?}"),
            }
        }
    }

    #[cfg(feature = "text-parser")]
    #[test]
    fn seven_layered_left_pivoted_entrypoint() {
        use crate::parser::test_helpers::parse;

        let code = r#"{parameter (or (address %A) (or (bool %B) (or (string %C) (or (key %D) (or (nat %E) (or (signature %F) (or (timestamp %G) (unit %H))))))));
        storage unit ;
        code {
            CDR ;
            NIL operation ;
            PAIR }}"#;

        let cs_mich = parse(code).unwrap();
        let cs = cs_mich
            .split_script(&mut Gas::default())
            .unwrap()
            .typecheck_script(
                &mut Gas::default(),
                true,
                true,
                crate::context::StatefulAccounts::Enabled,
            )
            .unwrap();

        let parsed_entrypoints = cs.annotations;
        let expected_entrypoints = HashMap::from([
            (
                FieldAnnotation::from_str_unchecked("A"),
                (vec![Direction::Left], Type::Address),
            ),
            (
                FieldAnnotation::from_str_unchecked("B"),
                (vec![Direction::Right, Direction::Left], Type::Bool),
            ),
            (
                FieldAnnotation::from_str_unchecked("C"),
                (
                    vec![Direction::Right, Direction::Right, Direction::Left],
                    Type::String,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("D"),
                (
                    vec![
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Left,
                    ],
                    Type::Key,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("E"),
                (
                    vec![
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Left,
                    ],
                    Type::Nat,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("F"),
                (
                    vec![
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Left,
                    ],
                    Type::Signature,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("G"),
                (
                    vec![
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Left,
                    ],
                    Type::Timestamp,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("H"),
                (
                    vec![
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                        Direction::Right,
                    ],
                    Type::Unit,
                ),
            ),
            (
                FieldAnnotation::default(),
                (
                    Vec::new(),
                    Type::new_or(
                        Type::Address,
                        Type::new_or(
                            Type::Bool,
                            Type::new_or(
                                Type::String,
                                Type::new_or(
                                    Type::Key,
                                    Type::new_or(
                                        Type::Nat,
                                        Type::new_or(
                                            Type::Signature,
                                            Type::new_or(Type::Timestamp, Type::Unit),
                                        ),
                                    ),
                                ),
                            ),
                        ),
                    ),
                ),
            ),
        ]);

        // Check that each entrypoint is parsed correctly
        for (entrypoint, (path, ty)) in expected_entrypoints {
            match parsed_entrypoints.get(&entrypoint) {
                Some((parsed_path, parsed_ty)) => {
                    assert_eq!(
                        parsed_path, &path,
                        "Incorrect path for entrypoint: {entrypoint:?}"
                    );
                    assert_eq!(
                        parsed_ty, &ty,
                        "Incorrect type for entrypoint: {entrypoint:?}"
                    );
                }
                _ => panic!("Entrypoint not parsed: {entrypoint:?}"),
            }
        }
    }

    #[cfg(feature = "text-parser")]
    #[test]
    fn seven_layered_right_pivoted_entrypoint() {
        use crate::parser::test_helpers::parse;

        let code = r#"{parameter (or (or (or (or (or (or (or (timestamp %G) (unit %H)) (signature %F)) (nat %E)) (key %D)) (string %C)) (bool %B)) (address %A));
        storage unit ;
        code {
            CDR ;
            NIL operation ;
            PAIR }}"#;

        let cs_mich = parse(code).unwrap();
        let cs = cs_mich
            .split_script(&mut Gas::default())
            .unwrap()
            .typecheck_script(
                &mut Gas::default(),
                true,
                true,
                crate::context::StatefulAccounts::Enabled,
            )
            .unwrap();

        let parsed_entrypoints = cs.annotations;
        let expected_entrypoints = HashMap::from([
            (
                FieldAnnotation::from_str_unchecked("A"),
                (vec![Direction::Right], Type::Address),
            ),
            (
                FieldAnnotation::from_str_unchecked("B"),
                (vec![Direction::Left, Direction::Right], Type::Bool),
            ),
            (
                FieldAnnotation::from_str_unchecked("C"),
                (
                    vec![Direction::Left, Direction::Left, Direction::Right],
                    Type::String,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("D"),
                (
                    vec![
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Right,
                    ],
                    Type::Key,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("E"),
                (
                    vec![
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Right,
                    ],
                    Type::Nat,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("F"),
                (
                    vec![
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Right,
                    ],
                    Type::Signature,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("G"),
                (
                    vec![
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                    ],
                    Type::Timestamp,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("H"),
                (
                    vec![
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Left,
                        Direction::Right,
                    ],
                    Type::Unit,
                ),
            ),
            (
                FieldAnnotation::default(),
                (
                    Vec::new(),
                    Type::new_or(
                        Type::new_or(
                            Type::new_or(
                                Type::new_or(
                                    Type::new_or(
                                        Type::new_or(
                                            Type::new_or(Type::Timestamp, Type::Unit),
                                            Type::Signature,
                                        ),
                                        Type::Nat,
                                    ),
                                    Type::Key,
                                ),
                                Type::String,
                            ),
                            Type::Bool,
                        ),
                        Type::Address,
                    ),
                ),
            ),
        ]);

        // Check that each entrypoint is parsed correctly
        for (entrypoint, (path, ty)) in expected_entrypoints {
            match parsed_entrypoints.get(&entrypoint) {
                Some((parsed_path, parsed_ty)) => {
                    assert_eq!(
                        parsed_path, &path,
                        "Incorrect path for entrypoint: {entrypoint:?}"
                    );
                    assert_eq!(
                        parsed_ty, &ty,
                        "Incorrect type for entrypoint: {entrypoint:?}"
                    );
                }
                _ => panic!("Entrypoint not parsed: {entrypoint:?}"),
            }
        }
    }

    #[cfg(feature = "text-parser")]
    #[test]
    fn explicit_default_entrypoint() {
        use crate::parser::test_helpers::parse;

        let code = r#"{parameter (or (or (or (address %A) (bool %B)) (or (string %C) (key %D))) (or (or (nat %default) (signature %F)) (or (timestamp %G) (unit %H))));
        storage unit ;
        code {
            CDR ;
            NIL operation ;
            PAIR }}"#;

        let cs_mich = parse(code).unwrap();
        let cs = cs_mich
            .split_script(&mut Gas::default())
            .unwrap()
            .typecheck_script(
                &mut Gas::default(),
                true,
                true,
                crate::context::StatefulAccounts::Enabled,
            )
            .unwrap();

        let parsed_entrypoints = cs.annotations;
        let expected_entrypoints = HashMap::from([
            (
                FieldAnnotation::from_str_unchecked("A"),
                (
                    vec![Direction::Left, Direction::Left, Direction::Left],
                    Type::Address,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("B"),
                (
                    vec![Direction::Left, Direction::Left, Direction::Right],
                    Type::Bool,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("C"),
                (
                    vec![Direction::Left, Direction::Right, Direction::Left],
                    Type::String,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("D"),
                (
                    vec![Direction::Left, Direction::Right, Direction::Right],
                    Type::Key,
                ),
            ),
            (
                FieldAnnotation::default(),
                (
                    vec![Direction::Right, Direction::Left, Direction::Left],
                    Type::Nat,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("F"),
                (
                    vec![Direction::Right, Direction::Left, Direction::Right],
                    Type::Signature,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("G"),
                (
                    vec![Direction::Right, Direction::Right, Direction::Left],
                    Type::Timestamp,
                ),
            ),
            (
                FieldAnnotation::from_str_unchecked("H"),
                (
                    vec![Direction::Right, Direction::Right, Direction::Right],
                    Type::Unit,
                ),
            ),
        ]);

        // Check that each entrypoint is parsed correctly
        for (entrypoint, (path, ty)) in expected_entrypoints {
            match parsed_entrypoints.get(&entrypoint) {
                Some((parsed_path, parsed_ty)) => {
                    assert_eq!(
                        parsed_path, &path,
                        "Incorrect path for entrypoint: {entrypoint:?}"
                    );
                    assert_eq!(
                        parsed_ty, &ty,
                        "Incorrect type for entrypoint: {entrypoint:?}"
                    );
                }
                _ => panic!("Entrypoint not parsed: {entrypoint:?}"),
            }
        }
    }

    #[test]
    fn contract_address_computation() {
        use tezos_crypto_rs::hash::OperationHash;

        assert_eq!(
            compute_contract_address(
                &OperationHash::from_base58_check(
                    "onvsLP3JFZia2mzZKWaFuFkWg2L5p3BDUhzh5Kr6CiDDN3rtQ1D"
                )
                .unwrap(),
                0
            ),
            ContractKt1Hash::try_from("KT1UvfyLytrt71jh63YV4Yex5SmbNXpWHxtg").unwrap(),
        );
    }

    // -- Conversion impls for the formerly-panicking error paths --

    #[test]
    fn stack_oob_converts_to_stack_oob_variant() {
        // Stack errors that spawn in the interpreter propagate directly
        // via `From<StackOob> for InterpretError` (no detour through
        // `TcError`); the value stays structured.
        let err: InterpretError = StackOob.into();
        assert_eq!(err, InterpretError::StackOob(StackOob));
    }

    #[test]
    fn compare_error_incomparable_converts_to_compare_error_variant() {
        let err: InterpretError = CompareError::Incomparable.into();
        assert_eq!(
            err,
            InterpretError::CompareError(CompareError::Incomparable)
        );
    }

    #[test]
    fn test_ed25519_small_order_signature_rejected() {
        let pk = PublicKeyEd25519::try_from_bytes(
            &hex::decode(
                "ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f",
            )
            .unwrap(),
        )
        .unwrap();
        let sig = Ed25519Signature::try_from_bytes(
            &hex::decode("ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f0000000000000000000000000000000000000000000000000000000000000000")
                .unwrap(),
        )
        .unwrap();
        // Raw message bytes "world" (CHECK_SIGNATURE pre-hashes with Blake2b-256).
        let msg = hex::decode("776f726c64").unwrap();

        let mut stack = stk![
            V::Bytes(msg),
            V::Signature(Signature::Ed25519(sig)),
            V::Key(PublicKey::Ed25519(pk)),
        ];
        let mut ctx = Ctx::default();
        interpret_one(&CheckSignature, &mut ctx, &mut stack).unwrap();

        // The small-order key/signature is rejected in MIR.
        assert_eq!(stack, stk![V::Bool(false)]);
    }

    mod address_registry {
        use super::*;
        use crate::ast::byte_repr_trait::ByteReprTrait;
        use crate::gas::interpret_cost;

        fn tz1() -> addr::Address {
            addr::Address::from_base58_check("tz1Nw5nr152qddEjKT2dKBH8XcBMDAg72iLw")
                .unwrap()
        }

        fn kt1() -> addr::Address {
            addr::Address::from_base58_check("KT1BEqzn5Wx8uJrZNvuS9DVHmLvG9td3fDLi")
                .unwrap()
        }

        fn nat(n: u32) -> V<'static> {
            V::Nat(BigUint::from(n))
        }

        fn some_nat(n: u32) -> V<'static> {
            V::new_option(Some(nat(n)))
        }

        fn none_nat() -> V<'static> {
            V::new_option(None)
        }

        #[test]
        fn index_allocates_sequentially_and_is_idempotent() {
            // Index 0 is the pre-registered null address, so user addresses
            // start at 1; re-indexing returns the original index.
            let mut ctx = Ctx::default();
            let mut s = stk![V::Address(tz1())];
            interpret_one(&IndexAddress, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![nat(1)]);
            let mut s = stk![V::Address(kt1())];
            interpret_one(&IndexAddress, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![nat(2)]);
            let mut s = stk![V::Address(tz1())];
            interpret_one(&IndexAddress, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![nat(1)]);
        }

        #[test]
        fn get_returns_none_before_and_some_after_indexing() {
            let mut ctx = Ctx::default();
            let mut s = stk![V::Address(tz1())];
            interpret_one(&GetAddressIndex, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![none_nat()]);
            let mut s = stk![V::Address(tz1())];
            interpret_one(&IndexAddress, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![nat(1)]);
            let mut s = stk![V::Address(tz1())];
            interpret_one(&GetAddressIndex, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![some_nat(1)]);
        }

        #[test]
        fn null_address_has_index_zero() {
            // GET returns Some 0 without any prior registration.
            let mut ctx = Ctx::default();
            let null =
                addr::Address::from_base58_check("tz1Ke2h7sDdakHJQh8WX4Z372du1KChsksyU")
                    .unwrap();
            let mut s = stk![V::Address(null)];
            interpret_one(&GetAddressIndex, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![some_nat(0)]);
        }

        #[test]
        fn get_does_not_register() {
            // GET is read-only: it must not allocate, so the following
            // INDEX_ADDRESS still assigns the first index.
            let mut ctx = Ctx::default();
            let mut s = stk![V::Address(tz1())];
            interpret_one(&GetAddressIndex, &mut ctx, &mut s).unwrap();
            let mut s = stk![V::Address(tz1())];
            interpret_one(&IndexAddress, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![nat(1)]);
        }

        #[test]
        fn entrypoint_is_ignored() {
            // The registry key is the address hash without entrypoint, so
            // addresses differing only in entrypoint share one index.
            let with_do = addr::Address::from_base58_check(
                "KT1BEqzn5Wx8uJrZNvuS9DVHmLvG9td3fDLi%do",
            )
            .unwrap();
            let with_other = addr::Address::from_base58_check(
                "KT1BEqzn5Wx8uJrZNvuS9DVHmLvG9td3fDLi%other",
            )
            .unwrap();
            let mut ctx = Ctx::default();
            let mut s = stk![V::Address(with_do)];
            interpret_one(&IndexAddress, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![nat(1)]);
            let mut s = stk![V::Address(with_other)];
            interpret_one(&GetAddressIndex, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![some_nat(1)]);
            let mut s = stk![V::Address(kt1())];
            interpret_one(&GetAddressIndex, &mut ctx, &mut s).unwrap();
            assert_eq!(s, stk![some_nat(1)]);
        }

        #[test]
        fn index_gas() {
            // Exact budget succeeds; one milligas short fails with OutOfGas and
            // leaves the stack untouched.
            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(interpret_cost::INDEX_ADDRESS);
            assert!(
                interpret_one(&IndexAddress, &mut ctx, &mut stk![V::Address(tz1())])
                    .is_ok()
            );

            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(interpret_cost::INDEX_ADDRESS - 1);
            let mut s = stk![V::Address(tz1())];
            let before = s.clone();
            assert!(matches!(
                interpret_one(&IndexAddress, &mut ctx, &mut s),
                Err(InterpretError::OutOfGas)
            ));
            assert_eq!(s, before);
        }

        #[test]
        fn get_gas() {
            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(interpret_cost::GET_ADDRESS_INDEX);
            assert!(interpret_one(
                &GetAddressIndex,
                &mut ctx,
                &mut stk![V::Address(tz1())]
            )
            .is_ok());

            let mut ctx = Ctx::default();
            ctx.gas = Gas::new(interpret_cost::GET_ADDRESS_INDEX - 1);
            let mut s = stk![V::Address(tz1())];
            let before = s.clone();
            assert!(matches!(
                interpret_one(&GetAddressIndex, &mut ctx, &mut s),
                Err(InterpretError::OutOfGas)
            ));
            assert_eq!(s, before);
        }

        /// OutOfGas routes to `InterpretError::OutOfGas`; host I/O keeps the
        /// dedicated variant.
        #[test]
        fn registry_error_routing_into_interpret_error() {
            use crate::context::AddressRegistryError;
            use crate::gas::OutOfGas;
            assert!(matches!(
                InterpretError::from(AddressRegistryError::OutOfGas(OutOfGas)),
                InterpretError::OutOfGas
            ));
            assert!(matches!(
                InterpretError::from(AddressRegistryError::MissingCounter),
                InterpretError::AddressRegistryError(_)
            ));
        }
    }

    /// Running out of gas while a `VIEW` loads the code of its target is a
    /// resource exhaustion like any other, so the kernel reports it as L1's
    /// `gas_exhausted.operation` rather than as a failure of the script.
    #[test]
    fn view_lookup_out_of_gas_is_out_of_gas() {
        use crate::context::LookupViewError;
        use crate::gas::OutOfGas;
        use crate::typechecker::TcError;
        for error in [
            LookupViewError::OutOfGas(OutOfGas),
            LookupViewError::SplitScript(TcError::OutOfGas(OutOfGas)),
        ] {
            assert!(error.is_out_of_gas(), "{error:?}");
            assert!(InterpretError::ViewLookupError(error).is_out_of_gas());
        }
        let host_error = LookupViewError::HostError("unreadable".to_string());
        assert!(!host_error.is_out_of_gas());
        assert!(!InterpretError::ViewLookupError(host_error).is_out_of_gas());
    }
}
