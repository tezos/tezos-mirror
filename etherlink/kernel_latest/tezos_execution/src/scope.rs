// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The Michelson scopes.
//!
//! A scope is the region between a snapshot being taken and its commit or
//! revert.
//!
//! [`CracOperationScope`] borrows a keyspace handle through
//! [`ScopeRuntimeKeyspace`] and opens a savepoint on the snapshots of its
//! Michelson accounts and big maps, [`ValidationScope`] opens one on the
//! accounts of a handle and closes it itself, while [`OperationScope`] holds a
//! safe copy of the handle (see [`RuntimeKeyspaces::start_safe`]).

use crate::mir_ctx::TcCtx;
use tezos_evm_runtime::runtime_keyspaces::{
    BigMapError, BigMapsTreeHost, RuntimeKeyspaces, SafeCopyError,
};
use tezos_evm_runtime::snapshot::SnapshotError;
use tezos_smart_rollup_keyspace::KeySpaceLoader;
use tezos_tezlink::operation_result::OperationError;
use tezosx_journal::TezosXJournal;

/// Reaches the keyspace handle under one of the kernel's context values.
pub trait ScopeRuntimeKeyspace<'h> {
    /// The durable host under the handle.
    type Host: KeySpaceLoader + 'h;

    /// Returns the keyspace handle.
    fn rk_mut(&mut self) -> &mut RuntimeKeyspaces<'h, Self::Host>;
}

impl<'h, Host: KeySpaceLoader> ScopeRuntimeKeyspace<'h> for RuntimeKeyspaces<'h, Host> {
    type Host = Host;

    fn rk_mut(&mut self) -> &mut RuntimeKeyspaces<'h, Host> {
        self
    }
}

impl<'h, Host: KeySpaceLoader> ScopeRuntimeKeyspace<'h> for TcCtx<'_, 'h, Host> {
    type Host = Host;

    fn rk_mut(&mut self) -> &mut RuntimeKeyspaces<'h, Host> {
        self.rk
    }
}

/// How a scope's body asks it to close. Both variants carry the body's
/// value out to the caller of the scope's `run`.
pub enum Close<T> {
    /// Commit the scope. See each scope's `run` for what is kept.
    Commit(T),
    /// Revert the scope. See each scope's `run` for what is restored.
    Revert(T),
}

/// The scope of the Michelson side of a cross-runtime call.
///
/// Open checkpoints the Michelson accounts and big maps of the keyspace
/// handle through the journal, opening a savepoint on their snapshots; close
/// keeps the writes made under it or restores the accounts and the maps. Only
/// [`Self::run`] opens and closes it, around a body;
/// [`Self::checkpoint_for_parent`] opens one whose close is left to the
/// enclosing code.
pub struct CracOperationScope<'s, C> {
    ctx: &'s mut C,
    journal: &'s mut TezosXJournal,
    index: usize,
}

impl<'s, 'h, C: ScopeRuntimeKeyspace<'h>> CracOperationScope<'s, C> {
    /// Open the scope: checkpoint the Michelson accounts and big maps.
    fn open(
        ctx: &'s mut C,
        journal: &'s mut TezosXJournal,
    ) -> Result<Self, SnapshotError> {
        let index = journal.michelson.checkpoint(ctx.rk_mut())?;
        Ok(Self {
            ctx,
            journal,
            index,
        })
    }

    /// Close the scope on success: `checkpoint_commit`, which releases the
    /// savepoints opened under this scope and keeps its own for the enclosing
    /// EVM frame to revert through.
    fn commit(self) -> Result<(), SnapshotError> {
        let Self {
            ctx,
            journal,
            index,
        } = self;
        journal.michelson.checkpoint_commit(ctx.rk_mut(), index)
    }

    /// Close the scope on failure: `checkpoint_revert`, restoring the accounts
    /// and the big maps as they were at open.
    fn revert(self) -> Result<(), SnapshotError> {
        let Self {
            ctx,
            journal,
            index,
        } = self;
        journal.michelson.checkpoint_revert(ctx.rk_mut(), index)
    }

    /// The context and the journal, for callees that need both at once.
    pub fn parts_mut(&mut self) -> (&mut C, &mut TezosXJournal) {
        (&mut *self.ctx, &mut *self.journal)
    }

    /// Runs `body` under a journal checkpoint of the Michelson accounts and
    /// big maps, then keeps the writes on [`Close::Commit`] or restores the
    /// accounts and the maps on [`Close::Revert`] or a body error.
    ///
    /// A commit leaves the checkpoint to the enclosing EVM frame, which can
    /// still revert it. A close error takes precedence over the body's result.
    pub fn run<T, E: From<SnapshotError>>(
        ctx: &'s mut C,
        journal: &'s mut TezosXJournal,
        body: impl FnOnce(&mut Self) -> Result<Close<T>, E>,
    ) -> Result<T, E> {
        let mut scope = Self::open(ctx, journal)?;
        match body(&mut scope) {
            Ok(Close::Commit(t)) => scope.commit().map(|()| t).map_err(E::from),
            Ok(Close::Revert(t)) => scope.revert().map(|()| t).map_err(E::from),
            Err(e) => {
                scope.revert()?;
                Err(e)
            }
        }
    }

    /// Checkpoints the Michelson accounts and big maps and leaves the
    /// checkpoint to the enclosing code, which closes it through the journal:
    /// an EVM frame's `commit_frame` or `revert_frame`, or
    /// `release_savepoints_from` or `revert_savepoints_from`.
    ///
    /// Fails if the savepoint cannot be opened.
    pub fn checkpoint_for_parent(
        ctx: &'s mut C,
        journal: &'s mut TezosXJournal,
    ) -> Result<(), SnapshotError> {
        let _scope = Self::open(ctx, journal)?;
        Ok(())
    }
}

/// The scope of the writes of the validation of a Michelson batch.
///
/// Open checkpoints the Michelson accounts of the keyspace handle through the
/// journal, opening a savepoint on their snapshot; close releases it, keeping
/// the writes made under it, or restores the accounts. The validation runs
/// outside any EVM frame: the scope closes the savepoint itself, on every
/// path. Only [`Self::run`] opens and closes it, around a body that is lent
/// the accounts only, the one keyspace the savepoint covers.
pub struct ValidationScope<'s, 'h, Host: KeySpaceLoader> {
    rk: &'s mut RuntimeKeyspaces<'h, Host>,
    journal: &'s mut TezosXJournal,
    index: usize,
}

/// The error of a savepoint that cannot be opened or closed.
fn snapshot_error(err: SnapshotError) -> OperationError {
    match err {
        SnapshotError::Loader(err) => OperationError::KeySpace(err),
        SnapshotError::NoSavepoint
        | SnapshotError::ReleaseAboveHeight { .. }
        | SnapshotError::UntrackedSavepoints { .. }
        | SnapshotError::FrameRevertPointReleased { .. } => {
            OperationError::BlockAbort(err.to_string())
        }
    }
}

impl<'s, 'h, Host: KeySpaceLoader> ValidationScope<'s, 'h, Host> {
    /// Open the scope: checkpoint the Michelson accounts.
    fn open(
        rk: &'s mut RuntimeKeyspaces<'h, Host>,
        journal: &'s mut TezosXJournal,
    ) -> Result<Self, SnapshotError> {
        let index = journal.michelson.checkpoint(rk)?;
        Ok(Self { rk, journal, index })
    }

    /// Close the scope on success: release the savepoint, keeping the writes.
    fn commit(self) -> Result<(), SnapshotError> {
        let Self { rk, journal, index } = self;
        journal.michelson.release_savepoints_from(rk, index)
    }

    /// Close the scope on failure: restore the accounts as they were at open.
    fn revert(self) -> Result<(), SnapshotError> {
        let Self { rk, journal, index } = self;
        journal.michelson.revert_savepoints_from(rk, index)
    }

    /// Runs `body` on the Michelson accounts of `rk`, under a savepoint of
    /// them, then keeps the writes on [`Close::Commit`] or restores the
    /// accounts on [`Close::Revert`] or a body error.
    ///
    /// A close error takes precedence over the body's result.
    pub fn run<T, E: From<OperationError>>(
        rk: &'s mut RuntimeKeyspaces<'h, Host>,
        journal: &'s mut TezosXJournal,
        body: impl FnOnce(&mut Host::KeySpace) -> Result<Close<T>, E>,
    ) -> Result<T, E> {
        let scope = Self::open(rk, journal).map_err(snapshot_error)?;
        let closed = match body(scope.rk.tez_accounts_mut()) {
            Ok(Close::Commit(t)) => scope.commit().map(|()| Ok(t)),
            Ok(Close::Revert(t)) => scope.revert().map(|()| Ok(t)),
            Err(e) => scope.revert().map(|()| Err(e)),
        };
        closed.map_err(|err| E::from(snapshot_error(err)))?
    }
}

/// The scope of the application of a Michelson operation.
///
/// It holds a safe copy of the caller's keyspace handle: only
/// [`Self::run`] opens and closes it, around a body, which promotes the copy
/// into the handle or reverts it.
pub struct OperationScope<'s, 'j, Host: KeySpaceLoader> {
    rk: RuntimeKeyspaces<'s, Host>,
    journal: &'j mut TezosXJournal,
}

/// The error of a safe copy that cannot be opened or closed.
fn safe_copy_error(err: SafeCopyError) -> OperationError {
    match err {
        SafeCopyError::Loader(err) | SafeCopyError::BigMap(BigMapError::Loader(err)) => {
            OperationError::KeySpace(err)
        }
        #[cfg(feature = "irmin-compat")]
        SafeCopyError::Storage(_) => OperationError::BlockAbort(err.to_string()),
        SafeCopyError::BigMap(BigMapError::UnsupportedInSafeCopy)
        | SafeCopyError::Path(_)
        | SafeCopyError::KeySpace(_)
        | SafeCopyError::SavepointsOpen(_)
        | SafeCopyError::ResumedUnderSavepoints(_)
        | SafeCopyError::NotACopy
        | SafeCopyError::NoCopy => OperationError::BlockAbort(err.to_string()),
    }
}

/// Clears the EVM journal and the cross-runtime originator of `journal`, and
/// restores its origination index to `origination_index`.
///
/// The safe copy rolls back durable storage only, so the in-memory journal
/// state is restored by hand: the EVM journal, which would otherwise
/// persist the writes of a backtracked operation; the cross-runtime
/// originator, which must not reach the next operation; the origination
/// index, which a backtracked batch must not consume.
fn reset_journal(journal: &mut TezosXJournal, origination_index: u32) {
    journal.evm.clear();
    journal.reset_original_source();
    journal
        .michelson
        .restore_origination_index(origination_index);
}

impl<Host: BigMapsTreeHost> OperationScope<'_, '_, Host> {
    /// Runs `body` in a safe copy of the handle under `ctx`. On every path,
    /// releases the savepoints left open in the copy through the journal,
    /// which brings its count back to the enclosing snapshots'. Then promotes
    /// the copy into the handle on [`Close::Commit`], or reverts it on
    /// [`Close::Revert`] or a body error.
    ///
    /// A revert, and a failed commit, also clear the EVM journal and the
    /// cross-runtime originator, and restore the origination index. A close
    /// error takes precedence over the body's result.
    pub fn run<'h, C, T, E>(
        ctx: &mut C,
        journal: &mut TezosXJournal,
        body: impl FnOnce(&mut OperationScope<'_, '_, Host>) -> Result<Close<T>, E>,
    ) -> Result<T, E>
    where
        Host: 'h,
        C: ScopeRuntimeKeyspace<'h, Host = Host>,
        E: From<OperationError>,
    {
        // No EVM frame covers this path, so nothing rolls the origination
        // index back: it is captured here for the revert to restore.
        let origination_index = journal.michelson.origination_index();
        let parent = ctx.rk_mut();
        let copy = parent.start_safe().map_err(safe_copy_error)?;
        let mut scope = OperationScope {
            rk: copy,
            journal: &mut *journal,
        };
        let result = body(&mut scope);
        let OperationScope { rk: mut copy, .. } = scope;
        let released = journal
            .michelson
            .release_all_savepoints(&mut copy)
            .map_err(|e| {
                OperationError::BlockAbort(format!("Batch savepoints release: {e}"))
            });
        match (result, released) {
            (Ok(Close::Commit(t)), Ok(())) => {
                match copy
                    .into_keyspaces()
                    .and_then(|keyspaces| parent.promote_from(keyspaces))
                {
                    Ok(()) => Ok(t),
                    Err(err) => {
                        reset_journal(journal, origination_index);
                        Err(safe_copy_error(err).into())
                    }
                }
            }
            (result, released) => {
                let reverted = copy.revert_safe().map_err(safe_copy_error);
                reset_journal(journal, origination_index);
                released?;
                reverted?;
                match result? {
                    Close::Commit(t) | Close::Revert(t) => Ok(t),
                }
            }
        }
    }
}

impl<'s, Host: KeySpaceLoader> OperationScope<'s, '_, Host> {
    /// The safe copy and the journal, for callees that need both at once.
    pub fn parts_mut(&mut self) -> (&mut RuntimeKeyspaces<'s, Host>, &mut TezosXJournal) {
        (&mut self.rk, &mut *self.journal)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::{MockRuntimeKeyspaces, TMP_PATH};
    use tezos_smart_rollup_host::path::RefPath;
    use tezos_smart_rollup_host::storage::StorageV1;
    use tezos_smart_rollup_keyspace::{Key, KeySpace};
    use tezosx_interfaces::RuntimeId;

    /// A key of `/tez/tez_accounts`, the keyspace that the Michelson
    /// savepoints back up.
    const PROBE: Key = Key::from_static(b"/probe");

    /// Whether the durable storage holds anything at `path`, read through
    /// `rk`, a handle with no prefix.
    fn is_stored(rk: &mut MockRuntimeKeyspaces<'_>, path: &RefPath) -> bool {
        rk.host_mut()
            .unprefixed_mut()
            .expect("the handle has no prefix")
            .store_has(path)
            .expect("the durable storage is readable")
            .is_some()
    }

    #[test]
    fn commit_keeps_the_writes() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");

        CracOperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, SnapshotError> {
                let (ctx, _journal) = scope.parts_mut();
                ctx.tez_accounts_mut()
                    .set(&PROBE, b"inside")
                    .expect("the write goes through");
                Ok(Close::Commit(()))
            },
        )
        .expect("the scope is committed");

        assert_eq!(
            rk.tez_accounts()
                .get(&PROBE)
                .expect("the probe is readable"),
            b"inside"
        );
    }

    #[test]
    fn revert_restores_the_subtree() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");

        CracOperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, SnapshotError> {
                let (ctx, _journal) = scope.parts_mut();
                ctx.tez_accounts_mut()
                    .set(&PROBE, b"inside")
                    .expect("the write goes through");
                Ok(Close::Revert(()))
            },
        )
        .expect("the scope is reverted");

        assert_eq!(
            rk.tez_accounts().get(&PROBE).expect("the probe survives"),
            b"before"
        );
    }

    #[test]
    fn run_reverts_when_the_body_errs() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");

        let result = CracOperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, SnapshotError> {
                let (ctx, _journal) = scope.parts_mut();
                ctx.tez_accounts_mut()
                    .set(&PROBE, b"inside")
                    .expect("the write goes through");
                Err(SnapshotError::NoSavepoint)
            },
        );

        assert_eq!(result, Err(SnapshotError::NoSavepoint));
        assert_eq!(
            rk.tez_accounts().get(&PROBE).expect("the probe survives"),
            b"before"
        );
    }

    #[test]
    fn run_returns_the_bodys_value_after_a_revert() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");

        let value = CracOperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<u8>, SnapshotError> {
                let (ctx, _journal) = scope.parts_mut();
                ctx.tez_accounts_mut()
                    .set(&PROBE, b"inside")
                    .expect("the write goes through");
                Ok(Close::Revert(42))
            },
        )
        .expect("the scope is reverted");

        assert_eq!(value, 42);
        assert_eq!(
            rk.tez_accounts().get(&PROBE).expect("the probe survives"),
            b"before"
        );
    }

    #[test]
    fn a_checkpoint_for_parent_is_reverted_by_the_enclosing_frame() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");

        journal.michelson.push_external_checkpoint();
        CracOperationScope::checkpoint_for_parent(&mut rk, &mut journal)
            .expect("the checkpoint is taken");
        rk.tez_accounts_mut()
            .set(&PROBE, b"inside")
            .expect("the write goes through");
        journal
            .michelson
            .revert_frame(&mut rk)
            .expect("the frame is reverted");

        assert_eq!(
            rk.tez_accounts().get(&PROBE).expect("the probe survives"),
            b"before"
        );
    }

    /// Runs one validation scope over an account probe holding `before`: the
    /// body writes `inside` to it, then returns `close`. Returns the scope's
    /// result, what the probe holds afterwards, and the journal's savepoint
    /// count.
    fn run_validation_scope(
        close: Result<Close<()>, OperationError>,
    ) -> (Result<(), OperationError>, Option<Vec<u8>>, usize) {
        use tezos_smart_rollup_keyspace::{Key, KeySpace};

        let key = Key::from_static(b"/probe");
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&key, b"before")
            .expect("the probe is written");

        let result = ValidationScope::run(&mut rk, &mut journal, |tez_accounts| {
            tez_accounts
                .set(&key, b"inside")
                .expect("the write goes through");
            close
        });

        (
            result,
            rk.tez_accounts().get(&key),
            journal.michelson.savepoint_count(),
        )
    }

    #[test]
    fn a_committed_validation_scope_keeps_its_writes() {
        let (result, probe, savepoints) = run_validation_scope(Ok(Close::Commit(())));
        assert_eq!(result, Ok(()));
        assert_eq!(probe, Some(b"inside".to_vec()));
        assert_eq!(savepoints, 0);
    }

    #[test]
    fn a_reverted_validation_scope_restores_the_accounts() {
        let (result, probe, savepoints) = run_validation_scope(Ok(Close::Revert(())));
        assert_eq!(result, Ok(()));
        assert_eq!(probe, Some(b"before".to_vec()));
        assert_eq!(savepoints, 0);
    }

    #[test]
    fn a_failed_validation_body_restores_the_accounts() {
        let error = || OperationError::BlockAbort("the body fails".to_owned());
        let (result, probe, savepoints) = run_validation_scope(Err(error()));
        assert_eq!(result, Err(error()));
        assert_eq!(probe, Some(b"before".to_vec()));
        assert_eq!(savepoints, 0);
    }

    #[test]
    fn a_committed_operation_scope_keeps_its_writes() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");

        OperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, OperationError> {
                let (scoped_rk, _) = scope.parts_mut();
                scoped_rk
                    .tez_accounts_mut()
                    .set(&PROBE, b"inside")
                    .expect("the write goes through");
                Ok(Close::Commit(()))
            },
        )
        .expect("the scope is committed");

        assert_eq!(
            rk.tez_accounts()
                .get(&PROBE)
                .expect("the probe is readable"),
            b"inside"
        );
        assert!(
            !is_stored(&mut rk, &TMP_PATH),
            "a committed scope leaves no `/tmp` behind"
        );
    }

    #[test]
    fn a_reverted_application_scope_gives_the_origination_indices_back() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");
        let index_before = journal.michelson.origination_index();

        OperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, OperationError> {
                let (scoped_rk, scoped_journal) = scope.parts_mut();
                scoped_rk
                    .tez_accounts_mut()
                    .set(&PROBE, b"inside")
                    .expect("the write goes through");
                scoped_journal.michelson.next_origination_index();
                Ok(Close::Revert(()))
            },
        )
        .expect("the scope is reverted");

        assert_eq!(
            rk.tez_accounts().get(&PROBE).expect("the probe survives"),
            b"before"
        );
        assert_eq!(journal.michelson.origination_index(), index_before);
    }

    #[test]
    fn a_reverted_application_scope_resets_the_journal() {
        use tezosx_journal::OriginalSource;

        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");

        OperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, OperationError> {
                let (_scoped_rk, scoped_journal) = scope.parts_mut();
                scoped_journal.evm.set_crac_chain_depth(1);
                scoped_journal.set_original_source(OriginalSource::new(
                    RuntimeId::Tezos,
                    "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx".to_string(),
                ));
                Ok(Close::Revert(()))
            },
        )
        .expect("the scope is reverted");

        assert_eq!(journal.evm.crac_chain_depth(), 0);
        assert_eq!(journal.original_source(), None);
    }

    /// Runs one application scope that writes to the `/probe` key of the
    /// `eth_accounts` keyspace it lends, commits or reverts it, and returns
    /// what the live keyspace holds afterwards.
    fn eth_accounts_probe_after(commit: bool) -> Option<Vec<u8>> {
        use tezos_smart_rollup_keyspace::{Key, KeySpace};

        let key = Key::from_static(b"/probe");
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);

        OperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, OperationError> {
                let (scoped_rk, _journal) = scope.parts_mut();
                scoped_rk
                    .eth_accounts_mut()
                    .set(&key, b"inside")
                    .expect("the write goes through");
                Ok(if commit {
                    Close::Commit(())
                } else {
                    Close::Revert(())
                })
            },
        )
        .expect("the scope is closed");

        rk.eth_accounts().get(&key)
    }

    #[test]
    fn a_committed_operation_scope_keeps_the_keyspace_writes() {
        assert_eq!(eth_accounts_probe_after(true), Some(b"inside".to_vec()));
    }

    #[test]
    fn a_reverted_operation_scope_drops_the_keyspace_writes() {
        assert_eq!(eth_accounts_probe_after(false), None);
    }

    #[test]
    fn run_reverts_the_operation_scope_when_the_body_errs() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");
        let index_before = journal.michelson.origination_index();

        let result = OperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, OperationError> {
                let (scoped_rk, scoped_journal) = scope.parts_mut();
                scoped_rk
                    .tez_accounts_mut()
                    .set(&PROBE, b"inside")
                    .expect("the write goes through");
                scoped_journal.michelson.next_origination_index();
                Err(OperationError::BlockAbort("the body fails".into()))
            },
        );

        assert!(matches!(result, Err(OperationError::BlockAbort(_))));
        assert_eq!(
            rk.tez_accounts().get(&PROBE).expect("the probe survives"),
            b"before"
        );
        assert_eq!(journal.michelson.origination_index(), index_before);
        assert!(
            !is_stored(&mut rk, &TMP_PATH),
            "a reverted scope leaves no `/tmp` behind"
        );
    }

    /// The backup of the first savepoint of a safe copy's accounts.
    const COPY_BACKUP: RefPath =
        RefPath::assert_from(b"/tmp/__savepoint/0/tmp/tez/tez_accounts");

    /// Runs one application scope whose body opens a savepoint in the safe
    /// copy on top of the one the caller holds, writes to the accounts and
    /// closes with `close`. Returns the scope's result, what the live
    /// accounts hold at the probe, and the journal's savepoint count.
    fn run_with_a_savepoint_left_open(
        close: Result<Close<()>, OperationError>,
    ) -> (Result<(), OperationError>, Option<Vec<u8>>, usize) {
        let key = Key::from_static(b"/probe");
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&key, b"before")
            .expect("the probe is written");
        journal
            .michelson
            .checkpoint(&mut rk)
            .expect("the caller's savepoint is open");

        let result = OperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, OperationError> {
                let (scoped_rk, scoped_journal) = scope.parts_mut();
                scoped_journal
                    .michelson
                    .checkpoint(scoped_rk)
                    .expect("the copy's savepoint is open");
                assert_eq!(scoped_journal.michelson.savepoint_count(), 2);
                scoped_rk
                    .tez_accounts_mut()
                    .set(&key, b"inside")
                    .expect("the write goes through");
                close
            },
        );

        assert_eq!(rk.michelson_savepoints(), 1);
        assert!(
            !is_stored(&mut rk, &COPY_BACKUP),
            "no backup of the copy is left"
        );
        assert!(!is_stored(&mut rk, &TMP_PATH));
        let value = rk.tez_accounts().get(&key).map(|v| v.to_vec());
        (result, value, journal.michelson.savepoint_count())
    }

    #[test]
    fn a_commit_with_a_savepoint_left_open_keeps_the_writes() {
        let (result, value, count) =
            run_with_a_savepoint_left_open(Ok(Close::Commit(())));
        assert_eq!(result, Ok(()));
        assert_eq!(value, Some(b"inside".to_vec()));
        assert_eq!(count, 1);
    }

    #[test]
    fn a_failing_body_with_a_savepoint_left_open_drops_the_writes() {
        let (result, value, count) = run_with_a_savepoint_left_open(Err(
            OperationError::BlockAbort("the body fails".into()),
        ));
        assert_eq!(
            result,
            Err(OperationError::BlockAbort("the body fails".into()))
        );
        assert_eq!(value, Some(b"before".to_vec()));
        assert_eq!(count, 1);
    }

    /// A nested copy that the body drops without closing it does not reach
    /// the handle: the scope keeps only its own copy's writes.
    #[test]
    fn a_nested_copy_dropped_by_the_body_is_discarded() {
        let nested = Key::from_static(b"/nested");
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");

        OperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, OperationError> {
                let (scoped_rk, _) = scope.parts_mut();
                scoped_rk
                    .tez_accounts_mut()
                    .set(&PROBE, b"outer")
                    .expect("the write goes through");
                let mut copy = scoped_rk.start_safe().expect("the nested copy starts");
                copy.tez_accounts_mut()
                    .set(&nested, b"nested")
                    .expect("the write goes through");
                copy.tez_accounts_mut()
                    .set(&PROBE, b"nested")
                    .expect("the write goes through");
                Ok(Close::Commit(()))
            },
        )
        .expect("the scope is committed");

        assert_eq!(rk.tez_accounts().get(&PROBE).expect("readable"), b"outer");
        assert_eq!(rk.tez_accounts().get(&nested), None);
    }

    /// A savepoint opened in the copy behind the journal's back fails the
    /// release when the scope closes: the scope is reverted, the journal is
    /// reset, and the release error wins over the body's commit.
    #[test]
    fn a_failed_release_reverts_the_scope() {
        use tezosx_journal::OriginalSource;

        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).expect("the handle is built");
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        rk.tez_accounts_mut()
            .set(&PROBE, b"before")
            .expect("the probe is written");
        let index_before = journal.michelson.origination_index();

        let result = OperationScope::run(
            &mut rk,
            &mut journal,
            |scope| -> Result<Close<()>, OperationError> {
                let (scoped_rk, scoped_journal) = scope.parts_mut();
                scoped_rk
                    .michelson_savepoint()
                    .expect("the untracked savepoint is open");
                scoped_rk
                    .tez_accounts_mut()
                    .set(&PROBE, b"inside")
                    .expect("the write goes through");
                scoped_journal.michelson.next_origination_index();
                scoped_journal.evm.set_crac_chain_depth(1);
                scoped_journal.set_original_source(OriginalSource::new(
                    RuntimeId::Tezos,
                    "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx".to_string(),
                ));
                Ok(Close::Commit(()))
            },
        );

        match result {
            Err(OperationError::BlockAbort(msg)) => {
                assert!(msg.starts_with("Batch savepoints release"), "{msg}")
            }
            other => panic!("expected a release error, got {other:?}"),
        }
        assert_eq!(rk.tez_accounts().get(&PROBE).expect("readable"), b"before");
        assert_eq!(rk.michelson_savepoints(), 0);
        assert!(!is_stored(&mut rk, &COPY_BACKUP));
        assert!(!is_stored(&mut rk, &TMP_PATH));
        assert_eq!(journal.michelson.origination_index(), index_before);
        assert_eq!(journal.evm.crac_chain_depth(), 0);
        assert_eq!(journal.original_source(), None);
    }
}
