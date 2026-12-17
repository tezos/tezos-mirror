.. TODO #2170: search shifted protocol name/number & adapt

.. Notes for the editors of this changelog, humans and agents alike.

   - Put each entry in the section of the topic it changes, in the
     order of the sections below. A large feature may get its own
     section, with ``^^^`` subsections if needed. Feature flags, and
     their removal, go in "Protocol parameters" > "Feature flags",
     even when the feature has its own section.
   - Prefer short entries starting with a past-tense verb (Added,
     Removed, Changed, Fixed...). For complex changes, use the sentence
     structure that best explains their effect on users. End each
     sentence with a period. Focus on what bakers, wallets, indexers
     and tool developers can observe. Keep implementation details in
     "Internal".
   - Prefix with ``**Breaking change**`` every entry that may break a
     tool or a setup: a removed or changed operation, receipt,
     encoding, RPC, error (including its kind) or parametric constant.
     Prefix deprecations with ``**Deprecation**``. Describe each of
     them, with more context, in the section of this protocol in
     docs/introduction/breaking_changes.rst. Pay attention to
     everything that indexers such as TzKT parse: operations,
     receipts, RPCs.
   - Reference public tezos/tezos merge requests at the end of the
     entry, as ``(MR :gl:`!12345`)``. Reference merge requests of the
     private repository at the end of the entry, with one RST comment
     per merge request,
     ``.. MR: nomadic-labs/private/tezos!123``, since :gl: links to
     tezos/tezos.
   - Do not add an entry for a change to behaviour that was never
     released, such as a fix of a feature added earlier in this
     protocol: update the entry that introduced it, if any.
   - Say in the section title or in the entry when a feature is under
     a feature flag that is off on mainnet.
   - No internal references (issue trackers, bug bounties) in entries.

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

- Environment V18 adds BLS48-581 signatures (``tz7`` addresses, ``B8pk``
  public keys, ``B8sig`` signatures; public keys of 73 bytes, signatures of
  584 bytes): the constructors ``Bls48`` of the types of module
  ``Signature``, the module ``Bls48`` (aggregation, as for ``Bls``) and the
  function ``Signature.pop_verify_bls48``, whose optional message is raw
  bytes (``Signature.pop_verify`` refuses a message for a ``tz7`` key). The
  binary encoding of ``tz7`` public keys only checks their length; their
  point is checked by the functions which use them, and by
  ``Bls48.check_public_key``. Protocol Alpha does not accept these keys yet:
  see the protocol parameters below.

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

.. _governance_alpha_changes:

Governance
----------

- **Breaking change**: the amendment process skips the Exploration and
  Cooldown periods: Proposal → Promotion → Adoption. Promotion is the only
  vote, with unchanged quorum and supermajority rules. An amendment takes
  three voting periods (about 6 weeks on Mainnet) instead of five (about 10
  weeks).

  This applies to networks migrating from Ushuaia to this protocol, including
  Mainnet, through the new ``compact`` value of the ``governance_model``
  parameter (see :doc:`../alpha/voting`). A network migrating during
  Exploration or Cooldown (user-activated upgrade on a test network) still goes
  through Cooldown and Promotion. Networks started from genesis keep the
  ``full`` model unless their parameters say otherwise.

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

- Companion keys and their hashes, in the RPCs
  ``/chains/<chain_id>/blocks/<block_id>/context/delegates/<pkh>``,
  ``.../delegates/<pkh>/companion_key`` and
  ``/chains/<chain_id>/blocks/<block_id>/helpers/validators``, can be
  ``tz4`` or ``tz7`` keys. Their JSON is unchanged for ``tz4`` keys, but
  their binary encoding is now the one of any public key (hash), whose
  first byte is the tag of its scheme: binary clients of these RPCs must be
  updated.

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

- Added the feature flags ``tz7_account_enable`` and
  ``tz7_consensus_key_enable`` of BLS48-581 (``tz7``) keys, both ``false``.
  While ``tz7_account_enable`` is unset, a manager operation from or to a
  ``tz7`` account fails with ``validate.operation.tz7_account_disabled``,
  and a BLS48-581 key, key hash, address or signature in Michelson with
  ``michelson_v1.tz7_account_disabled``. Once it is set,
  ``CHECK_SIGNATURE`` checks ``tz7`` signatures. A ``tz7`` signature is
  decoded lazily: any 584 bytes make a ``signature`` value, and whether
  they encode a point of the curve is checked by ``CHECK_SIGNATURE``, which
  returns ``False`` if not. ``tz7`` keys and signatures have gas costs of
  their own, from snoop benchmarks not yet run on the reference machine:
  decoding 990 gas (public keys) and 76 gas (signatures in Base58Check;
  0.11 gas in binary), Base58Check encoding of a signature 250 gas, and
  ``CHECK_SIGNATURE`` 110,000 gas plus 0.019 gas per byte of message (a
  message whose hash is not cached). ``tz7_consensus_key_enable``, set in
  the sandbox and test parameters, gates ``tz7`` consensus keys: once it is
  set, ``Update_consensus_key`` accepts a ``tz7`` key with a proof of
  possession of its scheme, and the bootstrap parameters a ``tz7``
  consensus key (without a proof, as a ``tz4`` one). While it is unset,
  such a key fails with ``delegate.consensus_key.tz7``. A block carries one
  attestation aggregate and one preattestation aggregate per BLS scheme
  (``tz4`` and ``tz7``), and bakers with a ``tz7`` consensus key count
  towards the activation of All Bakers Attest. The flag also gates ``tz7``
  companion keys, set by ``Update_companion_key`` with a proof of
  possession: a (pre)attestation with DAL content needs a companion key of
  the scheme of its consensus key. A ``tz7`` account cannot be a delegate
  (``delegate.tz7_cannot_be_a_delegate``), whatever the flags. A ``tz7``
  public key is decoded lazily from
  binary, so that an operation is not charged its check before it is
  validated: a ``Reveal`` checks it (for 990 gas), and fails with
  ``validate.operation.invalid_tz7_public_key`` if it is not a point of the
  curve, as a Michelson ``key`` in bytes does with
  ``michelson_v1.invalid_syntactic_constant``.

- Added ``governance_model`` (``full`` or ``compact``). See
  :ref:`governance_alpha_changes`.

Bug Fixes
---------

- Included the block round in the protocol cache nonce computed by
  ``cache_nonce_from_block_header``, so that two blocks sharing the same
  payload but baked at different rounds obtain distinct nonces. (MR
  :gl:`!22462`)

Minor Changes
-------------

- A denunciation of a double (pre)attestation refuses an aggregate whose
  committee holds a slot that is not the first slot of its delegate, as a
  (pre)attestation aggregate in a block does. This bounds the cost of
  checking its signature by the number of delegates. (MR :gl:`!534`)

Internal
--------
