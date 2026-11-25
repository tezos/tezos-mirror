Protocol Ushuaia2
=================

Protocol Ushuaia2 (U026) is an emergency successor of Ushuaia (U025),
deployed through a user-activated upgrade. This page lists the changes brought
by Ushuaia2 with respect to Ushuaia (see :ref:`naming_convention`).
For the list of changes brought by Ushuaia with respect to Tallinn, see
:doc:`./025_ushuaia`.

An overview of breaking changes and deprecations introduced in
protocol Ushuaia2 can be found :ref:`here <ushuaia2_breaking_changes>`.

The code is available in directory :src:`src/proto_026_PtUSHuai` of
the ``master`` branch of Octez and the full documentation in
:doc:`this page <../ushuaia2/index>`.

Environment Version
-------------------

Protocol Ushuaia2 uses environment version V17, based on V16 (used by Ushuaia).

- Fixed the verification of chest keys, which accepted some invalid keys. With
  such a key, ``OPEN_CHEST`` returned ``Some 0x`` (a malformed chest) instead
  of ``None`` (an invalid key); it now returns ``None``. Honest chest keys are
  not affected.

- ``Timelock.chest_key_nonce`` is exposed, to bound the nonce of chest keys.

- ``Timelock.open_chest`` returns ``Bogus_opening`` instead of raising on a
  non-positive time bound.

- ``Sapling.UTXO.max_amount`` and ``Sapling.UTXO.valid_balance`` are exposed,
  to bound the balance of Sapling transactions.

Smart Rollups
-------------

- Add the 7th version of the WASM PVM, which bounds the payload of
  ``store_write`` before reading it.

Data Availability Layer
-----------------------

- Attestations are no longer emptied during the first ``attestation_lag``
  blocks following a protocol activation (temporary Ushuaia workaround for
  issue :gl:`#8065`, tagged to be reverted in the successor protocol).

- The one-time migration of the DAL attestation history from the legacy to the
  dynamic-lag representation is dropped: U026 is only ever reached from
  Ushuaia, whose history is already in the dynamic representation.

- DAL entrapment evidence is always validated along the multi-lag path: the
  ``lag_index`` field is required.

Breaking Changes
----------------

- A ``chest_key`` whose nonce exceeds 128 bits is no longer a valid Michelson
  value, so such values that are already on chain stop typechecking. A contract
  that stored one, or whose code pushes one as a literal, before this protocol
  is activated can no longer be called. ``UNPACK chest_key`` of such a key
  returns ``None``, so packed values lock nothing. See the Bug Fixes section for
  the reason for this restriction.

- When the ``tz5_account_enable`` feature flag is disabled, as on mainnet,
  ML-DSA-44 public keys, ``tz5`` public key hashes and ML-DSA-44 signatures
  are no longer valid Michelson values, so such values that are already on
  chain stop typechecking. A contract that stored one, or whose code pushes one
  as a literal, before this protocol is activated cannot be called until the
  flag is enabled. Until then, ``UNPACK`` of such a value returns ``None``. See
  the Bug Fixes section for the reason for this restriction.

- ``stake`` operations from an external staker whose amount is too small to
  mint any staking pseudotoken are now valid and fail at application time with
  the new ``operations.stake_amount_too_small`` error, so they can be included
  in a block and their fees are paid. In Ushuaia, the plugin refused them
  during block validation with the
  ``block_validation_plugin.stake_amount_too_small`` error. See the Bug Fixes
  section.

- ``stake`` operations from a delegate that has been slashed recently are now
  valid and take the staked amount from the delegate's liquid balance, as was
  already the case for a delegate that has been denounced and is about to be
  slashed. In Ushuaia, the plugin refused them with the
  ``block_validation_plugin.delegate_cannot_stake_during_finalization_of_slashed_period``
  error. See the Bug Fixes section.

- Fee validation of a manager operation now refuses the operation when paying
  the fees would empty the fee payer and the payer is kept in the storage only
  by frozen rollup bonds or by unstake requests. Such a payer can no longer
  submit its own operations, including a zero-fee ``finalize_unstake`` on its
  own account. Its unstake requests stay recoverable: any other account can
  finalize them for it, which credits the amount.

Bug Fixes
---------

- A ``chest_key`` whose nonce exceeds 128 bits, the size produced by
  ``octez-client`` and Taquito, is no longer a valid Michelson value: it is
  rejected when it is parsed. Such a key previously made ``OPEN_CHEST`` perform
  modular exponentiation whose cost the gas model did not account for. This is
  also a **Breaking change**, see the Breaking Changes section.

- ML-DSA-44 public keys, ``tz5`` public key hashes and ML-DSA-44 signatures
  are now gated behind the ``tz5_account_enable`` feature flag, as ``tz5``
  addresses already are. When the flag is disabled, as on mainnet, they are
  rejected when they are parsed as Michelson values, with the error raised for
  ``tz5`` addresses, so that the gas costs of parsing these values and of the
  instructions using them (such as ``CHECK_SIGNATURE``, ``HASH_KEY``,
  comparisons and ``UNPACK``) can be set before the flag is enabled. Strings
  with the base58 prefix of ML-DSA-44 public keys (``mdpk``) or signatures
  (``mdsig``) are rejected with this error without being decoded. This error,
  ``michelson_v1.tz5_account_disabled``, is now registered, so it is rendered
  with its id, title and location in RPC responses and receipts, for ``tz5``
  addresses too. This is also a **Breaking change**, see the Breaking Changes
  section.

- Michelson strings longer than any valid public key, key hash or address are
  now rejected before being decoded, to keep their parsing cost in line with
  its gas cost. These strings were already rejected, after being decoded, so no
  valid value is rejected.

- ``OPEN_CHEST`` with a time bound of ``0`` is now a failed opening
  (``None``). Previously, ``Timelock.open_chest`` raised ``Invalid_argument``,
  which made block application fail.

- Fixed a non-total ``is_reveal_enabled_predicate`` that raised
  ``Assert_failure`` on ``Request_adal_page`` reveals, which could make block
  application fail; such reveals are now rejected gracefully.

- Double baking evidence is refused when a denounced block header announces
  one level in its shell and another in its fitness, reported by a new
  ``Inconsistent_denounced_block_header`` error.

- ``stake`` operations from an external staker whose amount is too small to
  mint any staking pseudotoken at the delegate's current tez/pseudotoken rate
  now fail at application time with a new
  ``operations.stake_amount_too_small`` error. In Ushuaia, such operations
  were instead refused by the plugin, during block validation and in the
  simulation RPCs, with the
  ``block_validation_plugin.stake_amount_too_small`` error (same message), so
  they could not be included in a block. They can now be included in a block
  as failed operations, in which case their fees are paid. Simulation still
  reports the error, so clients that simulate operations before injecting them
  still refuse to inject them.
  This is also a **Breaking change**, see the Breaking Changes section.

- A delegate that has been slashed recently can no longer stake from its
  unstake requests, which may still be slashed: the staked amount is taken from
  its liquid balance instead, as was already the case for a delegate that has
  been denounced and is about to be slashed. In Ushuaia, the plugin instead
  refused any ``stake`` operation from a recently slashed delegate, during block
  validation and in the simulation RPCs, with the
  ``block_validation_plugin.delegate_cannot_stake_during_finalization_of_slashed_period``
  error. Such operations are now valid, and are applied if the delegate's
  liquid balance is high enough.
  This is also a **Breaking change**, see the Breaking Changes section.

- A ``sapling_transaction`` whose balance is outside ``[-max_amount;
  max_amount]`` is now rejected when it is parsed, with the error
  ``sapling.transaction_balance_out_of_bounds``. Previously,
  ``SAPLING_VERIFY_UPDATE`` raised on it, which made block application fail.

- The gas cost of ``AND`` on an ``int`` and a ``nat`` now accounts for the
  allocation of its result, which can be as large as the ``nat`` operand.
  Previously only the time model, bounded by the smaller operand, was charged.

- A baker with no own frozen stake no longer receives the frozen part of the
  rewards of its stakers: it goes to its stakers, as in protocol 024. Since
  protocol 025, such a baker received all of it, because its staking cap,
  which is zero, was tested before its own frozen stake.

Internal
--------

- Made refutation-game DAL page proof verification overflow-safe: an
  externally-supplied published level that overflowed ``int32`` used to raise
  ``Assert_failure``; such page ids are now treated as invalid.

- ``Increase_paid_storage`` operations whose amount does not fit in an
  ``int64`` are now rejected directly by the protocol, instead of the
  plugin previously in Ushuaia. The error message remains the same.

- Fixed an inbox level-confusion soundness gap in smart-rollup refutation
  games: ``Sc_rollup_inbox_repr.verify_proof`` now binds the level claimed by
  an inbox proof to the level proven by its inclusion proof, so a refuter can
  no longer pass a real message from one inbox level off as belonging to
  another. This enforces in the consensus code the mitigation previously
  applied only in the block-validation plugin.

- Smart-rollup refutation and outbox-execution operations whose PVM proof makes
  the Irmin proof replay raise an exception are now rejected directly by the
  protocol, instead of the plugin previously in Ushuaia. Such an operation is
  no longer dropped at baking time: it is included in a block, where the
  refutation move is applied and the outbox execution fails.

- Smart rollup refutation ``Proof`` moves played during the ``Dissecting``
  phase on a section spanning more than one tick, or on a section whose agreed
  start state is absent, are now rejected by the protocol itself, instead of
  the block validation plugin previously in Ushuaia. The observable behaviour
  changes: such an operation used to be kept out of blocks by the baker, and
  is now included with a failed result (``Dissection_unexpected_section_size``
  or the new ``smart_rollup_proof_on_missing_start_state``), so its author pays
  the fees. Since the protocol applies each move against the real game state,
  the plugin no longer limits a block to one refutation operation per
  refutation game.

- Double baking evidence whose two block headers differ only in their
  signature is now rejected directly by the protocol, instead of the plugin
  previously in Ushuaia. Such an evidence is still never included in a block.
  The error is now ``validate.block.invalid_double_baking_evidence``, instead
  of the plugin error ``block_validation_plugin.invalid_double_baking_evidence``.

- Added the permanent error ``unreachable_error``. Some code paths that the
  protocol considers unreachable, and that used to raise an exception, now
  fail with this error instead.
