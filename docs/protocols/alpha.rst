.. TODO #2170: search shifted protocol name/number & adapt

Protocol Alpha
==============

This page documents the changes brought by protocol Alpha with respect
to Ushuaia2 (see :ref:`naming_convention`).

For changes brought by Ushuaia2 with respect to Ushuaia, see :doc:`../protocols/026_ushuaia2`.

The code can be found in directory :src:`src/proto_alpha` of the ``master``
branch of Octez.

Environment Version
-------------------

Protocol Alpha uses environment version V18, a copy of environment V17.

Smart Rollups
-------------

- The protocol can now designate a canonical rollup per chain, which
  can send signals to activate rollup-specific features without
  requiring a protocol amendment. The first supported signal,
  ``WASM_PVM_ENABLE_NEW_DURABLE_STORAGE``, enables the WASM PVM to use
  a new backend for its durable storage. (MR :gl:`!21634`)

- Rollups originated before Ushuaia2 now upgrade from version 6 to version 7
  of the WASM PVM when Alpha activates. Version 7 bounds the payload of
  ``store_write`` before reading it. In Ushuaia2, only the rollups
  originated after its activation use version 7.

Data Availability Layer
-----------------------

Enshrined Liquid Staking
------------------------

- Updated allocation agorithm of sTEZ rights at cycle end. The algorithm
  greedily allocates to bakers in increasing fee order. In case of a tie, the
  rights are distributed proportionally to their available space for the bakers
  with equal fees. (MR :gl:`!21994`)


Adaptive Issuance
-----------------


Gas improvements
----------------

Breaking Changes
----------------

- Removed the ``Drain_delegate`` operation: the active consensus key
  of a delegate can no longer transfer the spendable balance of the
  delegate to another account. The operation tag ``9`` is no longer
  used. The ``drain delegate`` commands of ``octez-client`` are
  removed accordingly. (MR :gl:`!349`)

RPC Changes
-----------

- The operation kind ``drain_delegate`` no longer appears in the schemas
  of the RPCs that accept or return operations or operation receipts,
  following the removal of the ``Drain_delegate`` operation. (MR
  :gl:`!349`)

Operation receipts
------------------

- Removed the receipt of the ``Drain_delegate`` operation, which no
  longer exists. (MR :gl:`!349`)


Errors
------

- Removed the errors of the ``Drain_delegate`` operation, which no
  longer exists: ``operation.drain_delegate_key_on_unregistered_delegate``,
  ``operation.invalid_drain.inactive_key``,
  ``operation.invalid_drain.no_consensus_key``,
  ``operation.invalid_drain.noop``,
  ``operation.invalid_drain.insufficient_funds_for_burn_or_fees`` and
  ``validate.operation.conflicting_drain``. (MR :gl:`!349`)

- The error ``validate.operation.negative_storage_input``, for an
  ``Increase_paid_storage`` operation with a null or negative amount, is now
  permanent instead of temporary, so the mempool refuses such operations.


Protocol parameters
-------------------

- Added ``smart_rollup_canonical_rollup_address``, identifying the
  canonical rollup for the current chain. (MR :gl:`!21634`)

- Removed ``allow_tz4_delegate_enable`` and ``aggregate_attestation`` from the
  parametric constants. Both feature flags had been ``true`` since their
  introduction (in protocols 022 and 023 respectively) and the conditional
  logic they gated was dead code. (MR :gl:`!21007`)

Bug Fixes
---------

- Included the block round in the protocol cache nonce computed by
  ``cache_nonce_from_block_header``, so that two blocks sharing the same
  payload but baked at different rounds obtain distinct nonces. (MR
  :gl:`!22462`)

Minor Changes
-------------

Internal
--------
