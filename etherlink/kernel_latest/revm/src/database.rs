// SPDX-FileCopyrightText: 2025-2026 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2025 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

use crate::error::EvmDbError;
use crate::storage::{
    block::{block_index_key, BLOCKS_STORED},
    code::CodeStorage,
    sequencer_key_change::{
        read_sequencer_change_counter, store_sequencer_key_change,
        write_sequencer_change_counter,
    },
    world_state_handler::{
        read_sequencer, read_ticketer, AccountInfo, AccountOrigin, StorageAccount,
        GOVERNANCE_SEQUENCER_UPGRADE_KEY, NATIVE_TOKEN_TICKETER_KEY, SEQUENCER_KEY_KEY,
    },
};
use evm_inspectors::HasCommonWorldState;
use evm_types::{
    DatabaseCommitPrecompileStateChanges, DatabasePrecompileStateChanges,
    FaDepositWithProxy, PrecompileStateChanges, PrecompileStateError,
};
use michelson_types::Withdrawal;
use revm::{
    primitives::{
        Address, AddressMap, HashMap, StorageKey, StorageValue, B256, KECCAK_EMPTY, U256,
    },
    state::{
        Account, AccountInfo as RevmAccountInfo, Bytecode, EvmStorage, EvmStorageSlot,
    },
    Database as RevmDatabase, DatabaseCommit,
};
use tezos_crypto_rs::{hash::ContractKt1Hash, public_key::PublicKey};
use tezos_ethereum::block::BlockConstants;
use tezos_ethereum::keyspace::KeySpaceExtHash;
use tezos_evm_logging::{log, tracing::instrument, Level};
use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_keyspace::{KeySpace, KeySpaceError, KeySpaceLoader, ReadKind};
use tezosx_interfaces::{AliasInfo, Origin, Registry};
use tezosx_types::StorageReadErrorKind;

pub struct EtherlinkVMDB<'a, 'host, Host: KeySpaceLoader, R> {
    pub registry: &'a R,
    /// Runtime keyspaces handle. Durable access goes through
    /// `self.rk.host()` / `self.rk.host_mut()` (the wrapped storage).
    pub rk: &'a mut RuntimeKeyspaces<'host, Host>,
    /// Constants for the current block
    pub(crate) block: &'a BlockConstants,
    /// Commit guard, the `DatabaseCommit` trait and in particular
    /// its `commit` function does NOT return errors.
    /// We need this guard to change if there's an unrecoverable
    /// error and we need to revert the changes made to the durable
    /// storage.
    commit_status: bool,
    /// Withdrawals accumulated by the current execution and consumed at the end of it
    withdrawals: Vec<Withdrawal>,
    /// Storage access to address zero aka the system address
    system: StorageAccount,
    /// Account info snapshot (origin included) taken when read, to
    /// avoid re-writing it if it hasn't changed and only the storage
    /// has been touched, and to thread the existing classification
    /// through the commit write.
    original_account_infos: HashMap<Address, AccountInfo>,
    /// Caller to classify as Native at commit when still unclassified.
    /// Set for user-input (natively signed) transactions; the caller's
    /// info record is rewritten anyway (nonce bump), so the
    /// classification write is free.
    classify_native: Option<Address>,
    /// Alias classifications staged by the journal and flushed by the
    /// precompile-state commit; the account commit consumes them when
    /// writing the info record, and the leftovers (alias staged for an
    /// account untouched by the EVM run) are written at the end of the
    /// commit.
    staged_alias_origins: HashMap<Address, AliasInfo>,
}

impl<'a, 'host, Host: KeySpaceLoader, R> HasCommonWorldState
    for EtherlinkVMDB<'a, 'host, Host, R>
{
    type KeySpace = Host::KeySpace;

    fn common_world_state_mut(&mut self) -> &mut Self::KeySpace {
        self.rk.common_world_state_mut()
    }
}

enum AccountState {
    Touched((RevmAccountInfo, EvmStorage)),
    SelfDestructed,
}

impl<'a, 'host, Host, R> EtherlinkVMDB<'a, 'host, Host, R>
where
    Host: StorageV1 + KeySpaceLoader,
{
    #[instrument(skip_all)]
    pub fn new(
        rk: &'a mut RuntimeKeyspaces<'host, Host>,
        registry: &'a R,
        block: &'a BlockConstants,
        classify_native: Option<Address>,
    ) -> Result<Self, EvmDbError> {
        let system = StorageAccount::from_address(&Address::ZERO)?;
        Ok(EtherlinkVMDB {
            rk,
            registry,
            block,
            commit_status: true,
            withdrawals: vec![],
            system,
            original_account_infos: HashMap::default(),
            classify_native,
            staged_alias_origins: HashMap::default(),
        })
    }
}

macro_rules! abort_on_error {
    ($obj:expr, $expr:expr, $msg:expr) => {
        if let Err(err) = $expr {
            $obj.abort();
            log!(Level::Error, "{} error: {err:?}", $msg);
            return;
        }
    };
}

impl<Host, R: Registry<Journal = tezosx_journal::TezosXJournal>>
    EtherlinkVMDB<'_, '_, Host, R>
where
    Host: StorageV1 + KeySpaceLoader,
{
    #[instrument(skip_all)]
    pub fn commit_status(&self) -> bool {
        self.commit_status
    }

    pub fn take_withdrawals(&mut self) -> Vec<Withdrawal> {
        std::mem::take(&mut self.withdrawals)
    }

    fn abort(&mut self) {
        self.commit_status = false;
    }

    /// Origin classification currently persisted for `address`. Read
    /// from the snapshot taken in `basic`; accounts committed without
    /// a prior `basic` on this instance (external cross-runtime
    /// commits) fall back to one durable read — never on the
    /// user-input hot path.
    fn existing_origin(
        &mut self,
        address: &Address,
    ) -> Result<AccountOrigin, EvmDbError> {
        match self.original_account_infos.get(address) {
            Some(info) => Ok(info.origin.clone()),
            None => {
                let storage_account = StorageAccount::from_address(address)?;
                Ok(storage_account
                    .info_without_migration(self.rk.eth_accounts())?
                    .map(|info| info.origin)
                    .unwrap_or_default())
            }
        }
    }

    /// Code hash of `address` before this commit: the cached original
    /// info when the run loaded the account, otherwise the durable record,
    /// which the commit has not overwritten yet.
    fn previous_code_hash(
        &mut self,
        address: &Address,
    ) -> Result<Option<B256>, EvmDbError> {
        match self.original_account_infos.get(address) {
            Some(info) => Ok(Some(info.code_hash)),
            None => {
                let storage_account = StorageAccount::from_address(address)?;
                Ok(storage_account
                    .info_without_migration(self.rk.eth_accounts())?
                    .map(|info| info.code_hash))
            }
        }
    }

    fn update_account(&mut self, address: Address, account_state: AccountState) {
        let existing_origin = match self.existing_origin(&address) {
            Ok(origin) => origin,
            Err(err) => {
                self.abort();
                log!(
                    Level::Error,
                    "DatabaseCommit `existing_origin` error: {err:?}"
                );
                return;
            }
        };
        match StorageAccount::from_address(&address) {
            Ok(mut storage_account) => match account_state {
                AccountState::Touched((mut info, storage)) => {
                    if let Some(code) = info.code.take() {
                        abort_on_error!(
                            self,
                            CodeStorage::add(
                                self.rk.eth_accounts_mut(),
                                code.original_byte_slice(),
                                Some(info.code_hash)
                            ),
                            "DatabaseCommit `CodeStorage::add`"
                        );
                    }
                    // Decide the classification persisted with this
                    // commit. Existing classifications always survive;
                    // unclassified accounts become Native when they
                    // signed this transaction (`classify_native`) or
                    // carry code — at zero host-call cost since the
                    // origin travels with the info write below. An
                    // alias staged by ensure_alias takes precedence:
                    // its forwarder account is being created in this
                    // very commit.
                    let staged_alias = self.staged_alias_origins.remove(&address);
                    // An alias materialized over an account that holds
                    // code (a rescue account deployed before the guard,
                    // RFC-26051) replaces that code: release its
                    // reference so the hash-consed code storage stays
                    // accurate.
                    if staged_alias.is_some() {
                        let previous_code_hash = match self.previous_code_hash(&address) {
                            Ok(previous_code_hash) => previous_code_hash,
                            Err(err) => {
                                self.abort();
                                log!(
                                    Level::Error,
                                    "DatabaseCommit `previous_code_hash` error: {err:?}"
                                );
                                return;
                            }
                        };
                        if let Some(previous_code_hash) = previous_code_hash {
                            if previous_code_hash != KECCAK_EMPTY
                                && previous_code_hash != info.code_hash
                            {
                                abort_on_error!(
                                    self,
                                    CodeStorage::delete(
                                        self.rk.eth_accounts_mut(),
                                        &previous_code_hash
                                    ),
                                    "DatabaseCommit `CodeStorage::delete`"
                                );
                            }
                        }
                    }
                    let has_code = info.code_hash != KECCAK_EMPTY;
                    let final_origin = if let Some(alias_info) = staged_alias {
                        AccountOrigin::Alias(alias_info)
                    } else if existing_origin != AccountOrigin::Unclassified {
                        existing_origin
                    } else if self.classify_native == Some(address) || has_code {
                        AccountOrigin::Native
                    } else {
                        AccountOrigin::Unclassified
                    };
                    let info = AccountInfo::with_origin(info, final_origin);
                    // Avoid rewriting the account info if it hasn't changed
                    let unchanged = matches!(
                        self.original_account_infos.get(&address),
                        Some(original_info) if *original_info == info
                    );
                    if !unchanged {
                        // The commit funnel: revm owns the balances it
                        // computed, this writes them out. Every
                        // EVM-internal move lands here and nowhere else.
                        #[allow(clippy::disallowed_methods)]
                        let written = storage_account
                            .set_info_without_code(self.rk.eth_accounts_mut(), info);
                        abort_on_error!(
                            self,
                            written,
                            "DatabaseCommit `set_info_without_code`"
                        );
                    }

                    for (
                        key,
                        EvmStorageSlot {
                            original_value,
                            present_value,
                            ..
                        },
                    ) in storage
                    {
                        if original_value != present_value {
                            abort_on_error!(
                                self,
                                storage_account.set_storage(
                                    self.rk.eth_accounts_mut(),
                                    &key,
                                    &present_value,
                                ),
                                "DatabaseCommit `set_storage`"
                            );
                        }
                    }
                }
                AccountState::SelfDestructed => {
                    // The classification survives a selfdestruct. The
                    // balance is the one revm computed, emptied by the
                    // selfdestruct.
                    #[allow(clippy::disallowed_methods)]
                    let written = storage_account.set_info_without_code(
                        self.rk.eth_accounts_mut(),
                        AccountInfo {
                            origin: existing_origin,
                            ..AccountInfo::default()
                        },
                    );
                    abort_on_error!(
                        self,
                        written,
                        "DatabaseCommit `set_info_without_code`"
                    );
                }
            },
            error => {
                abort_on_error!(self, error, "DatabaseCommit `get_or_create_account`")
            }
        }
    }
}

// A precompile read that returns a `PrecompileStateError` aborts only on a
// runtime error other than a missing path. `ticketer` returns a `KeySpaceError`,
// which the outbox precompile turns into an abort.
impl<Host, R: Registry<Journal = tezosx_journal::TezosXJournal>>
    DatabasePrecompileStateChanges for EtherlinkVMDB<'_, '_, Host, R>
where
    Host: StorageV1 + KeySpaceLoader,
{
    fn log_node_message(&mut self, level: Level, message: &str) {
        log!(level, "{message:?}");
    }

    fn global_counter(&self) -> Result<U256, PrecompileStateError> {
        self.system.read_global_counter(self.rk.eth_accounts())
    }

    fn ticket_balance(
        &self,
        ticket_hash: &U256,
        owner: &Address,
    ) -> Result<U256, PrecompileStateError> {
        self.system
            .read_ticket_balance(self.rk.eth_accounts(), ticket_hash, owner)
    }

    fn deposit_in_queue(
        &self,
        deposit_id: &U256,
    ) -> Result<FaDepositWithProxy, PrecompileStateError> {
        self.system
            .read_deposit_from_queue(self.rk.eth_accounts(), deposit_id)
    }

    fn ticketer(&self) -> Result<ContractKt1Hash, KeySpaceError<StorageReadErrorKind>> {
        let common_world_state = self.rk.common_world_state();
        read_ticketer(common_world_state)?.ok_or_else(|| {
            KeySpaceError::read(
                common_world_state.name(),
                &NATIVE_TOKEN_TICKETER_KEY,
                ReadKind::Ext(StorageReadErrorKind::NotFound),
            )
        })
    }

    fn sequencer(&self) -> Result<PublicKey, KeySpaceError<StorageReadErrorKind>> {
        let common_world_state = self.rk.common_world_state();
        read_sequencer(common_world_state)?.ok_or_else(|| {
            KeySpaceError::read(
                common_world_state.name(),
                &SEQUENCER_KEY_KEY,
                ReadKind::Ext(StorageReadErrorKind::NotFound),
            )
        })
    }

    fn governance_sequencer_upgrade_exists(&self) -> bool {
        self.rk
            .common_world_state()
            .contains(&GOVERNANCE_SEQUENCER_UPGRADE_KEY)
    }

    fn sequencer_change_counter(&self) -> U256 {
        read_sequencer_change_counter(self.rk.common_world_state())
    }
}

impl<Host, R> RevmDatabase for EtherlinkVMDB<'_, '_, Host, R>
where
    Host: StorageV1 + KeySpaceLoader,
{
    type Error = EvmDbError;

    fn basic(
        &mut self,
        address: Address,
    ) -> Result<Option<RevmAccountInfo>, Self::Error> {
        let storage_account = StorageAccount::from_address(&address)?;
        let account_info = storage_account.info(self.rk.eth_accounts_mut())?;

        self.original_account_infos
            .insert(address, account_info.clone());

        Ok(Some(account_info.into()))
    }

    fn code_by_hash(&mut self, code_hash: B256) -> Result<Bytecode, Self::Error> {
        let code_storage = CodeStorage::new(&code_hash)?;
        let bytecode = code_storage.get_code(self.rk.eth_accounts())?;
        Ok(bytecode.unwrap_or_default())
    }

    fn storage(
        &mut self,
        address: Address,
        index: StorageKey,
    ) -> Result<StorageValue, Self::Error> {
        let storage_account = StorageAccount::from_address(&address)?;
        storage_account.get_storage(self.rk.eth_accounts(), &index)
    }

    fn block_hash(&mut self, number: u64) -> Result<B256, Self::Error> {
        // return 0 when block number not in valid range
        // Ref. https://www.evm.codes/?fork=prague#40 (opcode 0x40)

        match self.block.number.checked_sub(number.into()) {
            Some(block_diff)
                if block_diff <= BLOCKS_STORED.into() && !block_diff.is_zero() =>
            {
                let evm_world_state = self.rk.evm_world_state();
                let key = block_index_key(number);
                match evm_world_state.get_b256(&key) {
                    Some(hash) => Ok(hash),
                    None => Err(KeySpaceError::read(
                        evm_world_state.name(),
                        &key,
                        ReadKind::Ext(StorageReadErrorKind::NotFound),
                    )
                    .into()),
                }
            }
            _ => Ok(B256::ZERO),
        }
    }
}
impl<Host, R: Registry<Journal = tezosx_journal::TezosXJournal>>
    DatabaseCommitPrecompileStateChanges for EtherlinkVMDB<'_, '_, Host, R>
where
    Host: StorageV1 + KeySpaceLoader,
{
    fn commit(&mut self, etherlink_data: PrecompileStateChanges) {
        self.withdrawals = etherlink_data.withdrawals;
        if let Some(new_sequencer_key_change) = etherlink_data.sequencer_key_change {
            abort_on_error!(
                self,
                store_sequencer_key_change(
                    self.rk.common_world_state_mut(),
                    new_sequencer_key_change,
                ),
                "DatabaseCommitPrecompileStateChanges `store_sequencer_key_change`"
            );
        }
        // Persist the replay counter finalized by the layered state. The bump
        // happens at store-time (see `LayeredState::store_sequencer_key_change`)
        // so the counter -- like the change itself -- is rolled back by a
        // reverting transaction, and `commit` only writes the finalized value
        // rather than doing a durable read-modify-write. This is the only bump
        // on the precompile path (application via `store_sequencer` does not bump
        // again), so a single change advances the counter by exactly one.
        if let Some(sequencer_change_counter) = etherlink_data.sequencer_change_counter {
            abort_on_error!(
                self,
                write_sequencer_change_counter(
                    self.rk.common_world_state_mut(),
                    &sequencer_change_counter
                ),
                "DatabaseCommitPrecompileStateChanges `write_sequencer_change_counter`"
            );
        }
        if let Some(global_counter) = etherlink_data.global_counter {
            abort_on_error!(
                self,
                self.system
                    .write_global_counter(self.rk.eth_accounts_mut(), &global_counter),
                "DatabaseCommitPrecompileStateChanges `write_global_counter`"
            );
        }
        for ((owner, ticket_hash), amount) in etherlink_data.ticket_balances {
            if amount.is_zero() {
                abort_on_error!(
                    self,
                    self.system.delete_ticket_balance(
                        self.rk.eth_accounts_mut(),
                        &ticket_hash,
                        &owner
                    ),
                    "DatabaseCommitPrecompileStateChanges `delete_ticket_balance`"
                );
            } else {
                abort_on_error!(
                    self,
                    self.system.write_ticket_balance(
                        self.rk.eth_accounts_mut(),
                        &ticket_hash,
                        &owner,
                        &amount
                    ),
                    "DatabaseCommitPrecompileStateChanges `write_ticket_balance`"
                );
            }
        }
        for (deposit_id, deposit) in etherlink_data.deposits.iter() {
            abort_on_error!(
                self,
                self.system.write_deposit(
                    self.rk.eth_accounts_mut(),
                    deposit_id,
                    deposit
                ),
                "DatabaseCommitPrecompileStateChanges `write_deposit`"
            );
        }
        for deposit_id in etherlink_data.removed_deposits {
            abort_on_error!(
                self,
                self.system
                    .remove_deposit_from_queue(self.rk.eth_accounts_mut(), &deposit_id),
                "DatabaseCommitPrecompileStateChanges `remove_deposit_from_queue`"
            );
        }
        // Hand the staged alias classifications over to the account
        // commit, which runs right after on the same instance: the
        // alias payload is written inside the forwarder's info record.
        for (address, origin) in etherlink_data.created_aliases {
            match origin {
                Origin::Alias(alias_info) => {
                    self.staged_alias_origins.insert(address, alias_info);
                }
                // The journal only stages Alias classifications.
                Origin::Native => {
                    self.abort();
                    log!(
                        Level::Error,
                        "DatabaseCommitPrecompileStateChanges: staged Native origin for {address}"
                    );
                    return;
                }
            }
        }
    }
}

impl<Host, R: Registry<Journal = tezosx_journal::TezosXJournal>> DatabaseCommit
    for EtherlinkVMDB<'_, '_, Host, R>
where
    Host: StorageV1 + KeySpaceLoader,
{
    fn commit(&mut self, changes: AddressMap<Account>) {
        for (address, account) in changes {
            // The account isn't marked as touched, the changes are not commited
            // to the database.
            if !account.is_touched() {
                continue;
            }

            // The account is touched and marked as selfdestructed, we clear the
            // account.
            if account.is_selfdestructed() {
                self.update_account(address, AccountState::SelfDestructed);
                continue;
            }

            // The account is touched, the changes are naturally commited to the database.
            self.update_account(
                address,
                AccountState::Touched((account.info, account.storage)),
            );
        }
        // Aliases staged for addresses the EVM run never touched
        // (ensure_alias Branch 2: forwarder already deployed) still
        // need their classification written into the info record.
        for (address, alias_info) in std::mem::take(&mut self.staged_alias_origins) {
            abort_on_error!(
                self,
                write_alias_origin(self.rk.eth_accounts_mut(), &address, alias_info),
                "DatabaseCommit `write_alias_origin`"
            );
        }
        self.original_account_infos.clear();
    }
}

/// Read-modify-write of the info record setting the alias
/// classification, creating a default record if the account does not
/// exist yet.
fn write_alias_origin(
    eth_accounts: &mut impl KeySpace,
    address: &Address,
    alias_info: AliasInfo,
) -> Result<(), EvmDbError> {
    let mut storage_account = StorageAccount::from_address(address)?;
    storage_account
        .info_update(eth_accounts)?
        .with_origin(AccountOrigin::Alias(alias_info))
        .apply()
}
