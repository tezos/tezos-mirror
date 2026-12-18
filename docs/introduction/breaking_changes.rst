Breaking Changes
================

This section presents the breaking changes that users may encounter
between successive protocols or successive Octez versions. It
complements the respective :ref:`protocol changelogs
<protocol_changelogs>` and :doc:`Octez changelog <../CHANGES>` by
gathering all breaking changes in one place and providing more context
when appropriate. Deprecated features are also presented here.

In the particular case of RPC changes, you may consult complementary
information on :ref:`RPC versioning <rpc_versioning>`, covering how
new versions are introduced, the deprecation policy, and a concrete
calendar of RPCs planned to be removed.

This page contains the breaking changes and deprecated features of
current or recent protocols, protocol proposals, and Octez versions:

- :ref:`vienna_breaking_changes`
- :ref:`ushuaia2_breaking_changes`
- :ref:`ushuaia_breaking_changes`
- :ref:`tallinn_breaking_changes`
- :ref:`seoul_breaking_changes`
- :ref:`v26_breaking_changes`
- :ref:`v25_breaking_changes`
- :ref:`v24_breaking_changes`
- :ref:`v23_breaking_changes`
- :ref:`v22_breaking_changes`

as well as a preview of future breaking changes and deprecated
features in upcoming releases:

- :ref:`alpha_breaking_changes`
- :ref:`octez_dev_breaking_changes`

For features deprecated or broken in older protocols and Octez
versions, see :doc:`past_breaking_changes`.

.. toctree::
   :hidden:

   past_breaking_changes

.. _vienna_breaking_changes:

Protocol Vienna
---------------

:doc:`Full Protocol Vienna Changelog<../protocols/027_v027>`

Proof of possession for all consensus keys
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Setting a consensus or companion key of any scheme requires a proof of
possession of the new key, bound to the delegate and to the chain (see
:ref:`consensus key <consensus_key_v027>`), so its secret key is
needed once. For a tz4 key, the proof made by ``octez-client create
bls proof`` is no longer accepted: use ``octez-client create consensus
key proof for <key> and delegate <mgr>``. Remote signers must handle
the new proof requests for all supported schemes and enable
``--allow-to-prove-possession``. See :ref:`consensus_key_details`.

The errors of ``Update_consensus_key`` for a missing or incorrect proof
are now ``validate.operation.missing_consensus_key_proof`` and
``validate.operation.incorrect_consensus_key_proof``, for keys of any
scheme, instead of ``validate.operation.missing_bls_proof``,
``validate.operation.incorrect_bls_proof`` and
``validate.operation.unused_bls_proof``. These three BLS errors remain in
use for ``Reveal`` and keyring operations. In the schemas of the RPCs that
accept or return operations, the ``proof`` field of
``update_consensus_key`` and ``update_companion_key`` is now a signature
of any scheme instead of a BLS signature.


Removal of the ``Drain_delegate`` operation
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Protocol V027 removes the ``Drain_delegate`` operation: the active
consensus key of a delegate can no longer transfer the spendable balance
of the delegate to another account. Its operation tag ``9`` is no longer
used, and the operation kind ``drain_delegate`` no longer appears in the
schemas of the RPCs that accept or return operations or operation
receipts. Its receipt and its errors
(``operation.drain_delegate_key_on_unregistered_delegate``,
``operation.invalid_drain.*`` and
``validate.operation.conflicting_drain``) are removed, and so are the
``drain delegate`` commands of ``octez-client``. Indexers and tools that
decode or produce this operation should drop it.


Maximal size of an operation raised to 64 KiB
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

The maximal size of an operation (``max_operation_data_length``, reported
by the ``constants`` RPC) is raised from 32768 to 65536 bytes, to make
room for large post-quantum signatures, and the quota of the voting
validation pass from 32 KiB to 64 KiB. Tools that check the size of
operations against the previous limit, or that assume an operation fits
in 32 KiB, should be updated. The quota of the manager operations pass of
a block is unchanged.


Simulation of operations from stateful accounts
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Wallets and other tools that estimate fees with ``run_operation`` or
``simulate_operation`` should supply a dummy named-key signature for
stateful accounts. Include the current keyring hash and the name of
the key that will sign the operation.

Unsigned simulations still work for upgraded accounts while the
``default`` key is the original key of the address. Rotating or removing
that key breaks unsigned fee estimation. New ``tza`` accounts always
require a signature. Non-stateful accounts are unaffected.


Binary encoding of implicit account addresses
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Indexers and smart rollup kernels that decode implicit account addresses
must accept a new tag in place of the public key hash scheme. Tag ``255``
(``0xff``) identifies a ``tza`` account and is followed by its 20-byte
account hash. Decoders that expect a public key hash can reject valid
manager operations or ``Transfer`` inbox messages when the ``source`` is
a ``tza`` account. Existing ``tz1`` through ``tz4`` encodings are unchanged.


Binary encoding of companion keys in RPCs
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Companion keys and their hashes, in the RPCs
``/chains/<chain_id>/blocks/<block_id>/context/delegates/<pkh>``,
``.../delegates/<pkh>/companion_key`` and
``/chains/<chain_id>/blocks/<block_id>/helpers/validators``, can now be
``tz4`` or ``tz7`` keys. Their JSON is unchanged for ``tz4`` keys, but
their binary encoding is now the one of any public key (hash), whose
first byte is the tag of its scheme: binary clients of these RPCs must be
updated.


Removed parametric constants
^^^^^^^^^^^^^^^^^^^^^^^^^^^^

The following parametric constants no longer appear in the output of
the ``constants`` RPC, nor in protocol parameter files:

- ``allow_tz4_delegate_enable`` and ``aggregate_attestation``, which had
  been ``true`` on mainnet since Seoul;

- ``tz5_account_enable``: ML-DSA-44 keys can no longer be implicit
  accounts (``tz5``). Existing ``tz5`` accounts (on chains where they
  were enabled, not on mainnet) keep their balances, which stay frozen:
  no key can sign their operations.

Tools that classify errors can drop ``delegate.consensus_key.tz4``,
``delegate.forbidden_tz4`` and ``validate.aggregate_disabled``. The
protocol also removed ``validate.operation.tz5_account_disabled`` and
``michelson_v1.tz5_account_disabled``. Michelson now accepts ML-DSA-44
keys, key hashes and signatures on mainnet. Using a ``tz5`` key hash
with ``IMPLICIT_ACCOUNT`` or parsing a ``tz5`` address outside legacy
mode now fails with ``signature_policy.forbidden_signature_scheme``.


Increase of paid storage with a non-positive amount
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

The error ``validate.operation.negative_storage_input``, for an
``Increase_paid_storage`` operation with a null or negative amount, is now
permanent instead of temporary, so the mempool refuses such operations.


Compact governance
^^^^^^^^^^^^^^^^^^

On networks which migrate to this protocol, the amendment process skips the
Exploration and Cooldown periods: a proposal goes from Proposal to Promotion,
then to Adoption.


.. _ushuaia2_breaking_changes:

Protocol Ushuaia2
-----------------

:doc:`Full Protocol Ushuaia2 Changelog<../protocols/026_ushuaia2>`


Stricter parsing of chest keys and ML-DSA-44 values
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Protocol Ushuaia2 rejects the following Michelson values when they are parsed:

- a ``chest_key`` whose nonce exceeds 128 bits, whose opening was not
  correctly accounted for in gas;

- when the ``tz5_account_enable`` feature flag is disabled, as on mainnet,
  ML-DSA-44 public keys, ``tz5`` public key hashes and ML-DSA-44 signatures,
  whose gas costs are not set yet. They are rejected with the error
  ``michelson_v1.tz5_account_disabled``, already used for ``tz5`` addresses.

Such values that are already on chain stop typechecking: a contract that
stores one, or whose code pushes one as a literal, can no longer be called
(until the flag is enabled, for ML-DSA-44 values), and ``UNPACK`` returns
``None`` on them. Chest keys produced by ``octez-client`` and Taquito with
their default parameters are not affected.


Stake operations too small to be credited
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

In protocol Ushuaia, a ``stake`` operation from an external staker whose
amount was too small to be credited anything was refused by the block
validation plugin, with the error
``block_validation_plugin.stake_amount_too_small``, so it could not be
included in a block. Starting in protocol Ushuaia2, such an operation can be
included in a block, where it fails with the new error
``operations.stake_amount_too_small``, and its fees are paid.

Simulation still reports the error, so clients that simulate operations
before injecting them still refuse to inject them. Tools matching on the
error id should be updated.


Stake operations from recently slashed delegates
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

In protocol Ushuaia, the block validation plugin refused any ``stake``
operation from a delegate slashed recently, with the error
``block_validation_plugin.delegate_cannot_stake_during_finalization_of_slashed_period``.
Starting in protocol Ushuaia2, such an operation is valid: the staked amount
is taken from the delegate's liquid balance. Tools matching on the error id
should be updated.


Error for double baking evidence differing only by signature
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Double baking evidence whose two block headers differ only in their
signature is now refused by the protocol itself, with the error
``validate.block.invalid_double_baking_evidence``, instead of the plugin error
``block_validation_plugin.invalid_double_baking_evidence`` in protocol
Ushuaia. Such an evidence is still never included in a block.


Fee payers emptied by their fees
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Starting in protocol Ushuaia2, a manager operation is refused when paying its
fees would empty the fee payer, unless the payer delegates to itself or has a
non-zero staked balance. In protocol Ushuaia, frozen smart rollup bonds or
unstake requests also kept such a payer in the storage, but another operation
of the same block could remove them.

Such a payer can no longer submit its own operations, including a zero-fee
``finalize_unstake`` on its own account. Its unstake requests stay
recoverable: any other account can finalize them for it, which credits the
amount.


Gas cap for view simulation RPCs
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

The ``POST chains/<chain>/blocks/<block>/helpers/scripts/run_script_view``
and ``POST chains/<chain>/blocks/<block>/helpers/scripts/run_view`` RPCs of
protocol Ushuaia2 now cap the gas of a view simulation at the per-operation
hard gas limit, also with ``unlimited_gas`` or a larger explicit ``gas``. A
view that needs more gas than one operation can use now fails with a
gas-exhaustion error, also with the ``--unlimited-gas`` or ``--gas`` options
of ``octez-client``. See the :doc:`Octez changelog <../CHANGES>`.


.. _v26_breaking_changes:

Octez Version 26
----------------

:doc:`Full Octez Version 26 Changelog<../releases/version-26>`

Removal of Octez packages
^^^^^^^^^^^^^^^^^^^^^^^^^

Octez v26 no longer ships the Debian and Ubuntu packages nor the Homebrew
formula, deprecated in Octez v25. See :ref:`octez_packages_v26` for the
alternatives.

Smart rollup node no longer in the Octez suite
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

The Octez suite no longer ships ``octez-smart-rollup-node``. The node is
`released on its own <https://octez.tezos.com/releases/octez-smart-rollup-node/>`__,
from a dated tag ``octez-smart-rollup-node-vYYYYMMDD``. Install it with
octez-manager, the standalone static binaries, or the
``tezos/tezos-bare:octez-smart-rollup-node-latest`` Docker image; a
docker-compose file is provided at :src:`scripts/docker/smart-rollup-node.yml`.
The ``octez-smart-rollup-node`` Debian package is removed, like the other Octez
packages. This mirrors how ``octez-evm-node`` is already released.

Node metrics no longer served on the RPC listener
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

The ``octez-node`` ``/metrics`` endpoint is no longer served on the
``--rpc-addr`` (or ``--external-rpc-addr``) listener; querying
``/metrics`` on the RPC port now returns ``404``. Metrics are served
only by the dedicated metrics server enabled with ``--metrics-addr``.
This removes an ACL bypass by which metrics were exposed even under the
``secure`` RPC ACL policy, and aligns the node with the smart rollup and
DAL nodes. Setups scraping ``/metrics`` on the RPC port must now run the
node with ``--metrics-addr``.


.. _ushuaia_breaking_changes:

Protocol Ushuaia
----------------

:doc:`Full Protocol Ushuaia Changelog<../protocols/025_ushuaia>`

(No breaking changes yet.)


.. _v25_breaking_changes:

Octez Version 25
----------------

:doc:`Full Octez Version 25 Changelog<../releases/version-25>`

Octez v25 deprecates Octez packages, and Octez v26 removes them (see :ref:`octez_packages_v26`).
Instead, the new ``octez-manager`` tool included in the Octez suite (see https://octez-manager.tezos.com) will handle installation, configuration, and running of static binaries in a more user-friendly way than source or binary packages.

Thus, in Octez v25, installing packages would display a warning about the deprecation and would link to ``octez-manager``.

Alternatively, Debian and Ubuntu packages built along the same lines as the Octez packages, called Tzinit packages, are available.
See :doc:`tzinit-packages` for instructions on how to migrate to these packages.

Octez v25.3 also deprecates the Homebrew formula, which is removed in Octez v26.
Homebrew formulae providing prebuilt binaries for macOS, called Tzinit formulae, are available instead.
See :doc:`tzinit-homebrew` for instructions on how to migrate to these formulae.


Removal of Adaptive Issuance vote argument from the baker
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Octez v25 removes the optional baker argument
``--adaptive-issuance-vote <vote>``, as well as the
``adaptive_issuance_vote`` field of the per-block-vote configuration
file. Both have been deprecated in Octez v24. This per-block vote was
meant to decide the activation of the Adaptive Issuance feature, and
has had no effects since the Paris protocol has been voted in.

.. _v25_dal_breaking:

DAL node configuration commands
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

``octez-dal-node config init`` now fails if a configuration file already
exists. The new command ``octez-dal-node config reset`` should be used
instead to overwrite an existing configuration file.

``octez-dal-node config update`` now fails if no configuration file
exists. Run ``octez-dal-node config init`` first.


Default RPC server of DAL node
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

The DAL node RPC server now binds to ``127.0.0.1:10732`` by default instead of ``0.0.0.0:10732``.
Operators who need to expose the RPC interface publicly must explicitly pass ``--rpc-addr 0.0.0.0:10732`` (or ``[::]:10732``).
When bound to a non-loopback address, a warning is emitted and a restrictive ACL is applied (only safe/read-only endpoints are accessible).
The ACL can be overridden per-bind-address via the new ``acl`` field in ``config.json``, using the same policy syntax as the L1 node's ``rpc.acl``.


.. _v24_breaking_changes:

Octez Version 24
----------------

:doc:`Full Octez Version 24 Changelog<../releases/version-24>`

Deprecation of protocol-specific bakers and accusers
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Octez v24 deprecates the ``octez-baker-<protocol>`` and
``octez-accuser-<protocol>`` binaries. They will be removed in a
future version. Please use the protocol-independent binaries
``octez-baker`` and ``octez-accuser`` instead, which automatically
handle protocol switches.


Deprecation of Adaptive Issuance vote in the baker
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Octez v24 deprecates the optional argument ``--adaptive-issuance-vote
<vote>`` of the baker. This argument will be removed in a future
version. It was meant to decide the activation of the Adaptive
Issuance feature, and has had no effects since the Paris protocol has
been voted in, so it can already be removed without any impact on the
baker.

The ``adaptive_issuance_vote`` field of the per-block-vote
configuration file is similarly deprecated.


Node events
^^^^^^^^^^^

As of Octez v24, the following node events contain the short hash of
blocks instead of the full hash:

- from the block validator: events
  ``validation_or_application_failed``, ``application_failed``,
  ``application_failure_after_validation``, ``validation_failure``,
  ``validation_canceled``, ``commit_block_failure``,
  ``validated_block``, ``validation_and_application_success`` and
  ``updated_to_checkpoint``,

- from the prevalidator: event ``request_completed_info``,

- and from the store: ``<block_hash> (level: <level>)`` has become
  ``<short_block_hash> (level: <level>)``.

The level of event ``validator.block.validating_block`` has changed
from ``Debug`` to ``Info``, so it now appears in the daily logs by
default. Moreover, this event now shows the long block hash, level,
predecessor, fitness, and timestamp of the block.

The level of event ``validator.chain.block_info`` has changed from
``Info`` to ``Debug``, so it no longer appears in the daily logs by
default.


DAL node RPCs
^^^^^^^^^^^^^

As of Octez v24, the
``/levels/<slot_level>/slots/<slot_index>/status`` RPC answers with
``unpublished`` status for unpublished slots instead of a 404 empty
response.

Slots status are not stored in dedicated files on disk anymore, but
found in a cache and the skip list. A consequence of this is that the
``/levels/<slot_level>/slots/<slot_index>/status`` RPC now only works
with nodes that store the skip list, and therefore not with observer
nodes. Also, the RPC now answers with a 500 error if querying a level
at which the DAL was not supported, instead of a 404 error.



.. _tallinn_breaking_changes:

Protocol Tallinn
----------------

:doc:`Full Protocol Tallinn Changelog<../protocols/024_tallinn>`


6s Block Time
^^^^^^^^^^^^^

Protocol Tallinn reduces the block time from 8 seconds to 6 seconds on
mainnet. That is, a block can be produced with a delay of 6 seconds
with respect to the previous block, if the latter is at round 0.

Multiple protocol and smart rollup parameters have been updated in
consequence, to ensure that their duration in terms of
minutes/hours/weeks remains the same as in protocol Seoul. A full list
of affected parameters with their old and new values can be found
:ref:`here<6s_block_time_parameters_tallinn>`.

Unlike other parameters, the value of parameter
``smart_rollup_max_active_outbox_levels`` remains unchanged in terms
of blocks. This means that the actual duration of the maximal allowed
:ref:`period of withdrawal <withdrawal_period>` has decreased from ~14 days in protocol Seoul to
~10 days in protocol Tallinn.

Consensus changes
^^^^^^^^^^^^^^^^^

With the All Bakers Attest feature implemented in protocol Tallinn come changes to
the consensus. Most of these changes will take effect only when the feature activates,
but in some cases, the format of operations or RPCs have been updated to include
more information.

In particular, the attestation and preattestation receipts metadata have been updated.
The ``consensus_power`` field is now divided in two parts: an integer field ``slots``,
which corresponds to the number of slots attributed to the delegate, and represents
its consensus power until "All Bakers Attest" activates, and an optional string field
``baking_power`` parsed as an int64, which is the baking power of the delegate, and represents its consensus power
once "All Bakers Attest" activates. This last field is not in the receipt until
"All Bakers Attest" activates.

To track the activation status of the "All Bakers Attest" feature, the field
``all_bakers_attest_activation_level`` has been added in the block metadata.
It returns the activation level of the feature if it is set to activate.
The field remains ``null`` otherwise.

Additionally, fields related to the consensus were added in the block metadata:
``attestations`` and ``preattestations``. They can be ``null`` when the corresponding
consensus operations are not required in the block. Otherwise, they contain three fields:
the ``total_committee_power`` and ``threshold``, as described in
:ref:`the consensus documentation<tb_validator>`, and the
``recorded_power``, summing the power of all (pre)attestations
of the block.

Breaking changes to RPCs
^^^^^^^^^^^^^^^^^^^^^^^^

Among the :ref:`RPC changes<tallinn_RPC_changes>` brought by protocol
Tallinn, the following are potentially breaking:

- Updated RPC ``GET
  /chains/<chain_id>/blocks/<block_id>/helpers/validators`` to group
  delegates by level. The returned list contains one element for each
  queried level (by default, only the current level), and contains
  five fields: the ``level`` itself, the ``consensus_threshold``
  required for the current level, the ``consensus_committee`` of the
  current level, the ``all_bakers_attest_activated`` which indicates the
  activation status of the "All Bakers Attest" feature, and
  ``delegates`` which is the list of validators for
  that level. Each element of this last list contains the fields
  present in the previous version of this RPC: ``delegate``, "slots"
  which have been renamed to ``rounds``, ``consensus_key``, and
  ``companion_key`` (optional).  Also include new fields for
  delegates, ``attesting_power``, with their attesting power for the
  level, and ``attestation_slot``, their slot for the given level.

- Updated RPC ``GET
  /chains/<chain_id>/blocks/<block_id>/context/issuance/expected_issuance``.
  Output field ``baking_reward_bonus_per_slot`` has been replaced with
  ``baking_reward_bonus_per_block``, and ``attesting_reward_per_slot``
  with ``attesting_reward_per_block``. Their respective values are
  consequently 7000 times as high as before (since there are 7000
  slots per block).


Removed obsolete fields from the block header and block receipts
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

The obsolete field ``adaptive_issuance_vote`` has been removed from
the block header in protocol Tallinn, and fields
``adaptive_issuance_vote_ema`` and
``adaptive_issuance_activation_cycle`` from the block metadata.

Note that the adaptive issuance activation cycle (which is 748 on
mainnet) can still be queried via the RPC ``GET
/chains/<chain>/blocks/<block>/context/adaptive_issuance_launch_cycle``.


Very slight increase in gas cost when calling smart contracts
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Protocol Tallinn fixes a minor bug that caused some gas costs to be
omitted in cache functions. As a result, gas costs for smart contract
calls has increased by at most 2 units of gas each time the cache is
accessed.


.. _v23_breaking_changes:

Octez Version 23
----------------

:doc:`Full Octez Version 23 Changelog<../releases/version-23>`

Operation encoding changes
^^^^^^^^^^^^^^^^^^^^^^^^^^

Multiple client commands and RPCs in Octez v23 are affected by the
:ref:`operation encoding changes in protocol Seoul described
below<operation_encodings_s>`. It is recommended to update any tool
producing or processing reveal operations to a Seoul-compatible
version.


Unique baker executable and unique accuser executable
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Starting with Octez v23, the single executable ``octez-baker``
(previously named ``octez-experimental-agnostic-baker``) is no longer
experimental, and should be preferred over the protocol-suffixed
executables ``octez-baker-<proto-hash>``, which will be deprecated in
``v24``, and will be removed in a later version.

Similarly, Octez v23 also introduces a single executable
``octez-accuser`` meant to gradually replace the protocol-suffixed
executables ``octez-accuser-<proto-hash>``.


Stricter validation for JSON configuration files
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Previously, the parser would silently ignore any content that appeared
after the first valid JSON object. Starting with Octez v23.0~rc2, any
extraneous data in a configuration file will cause the function to
return an error.

This change affects the configuration files of the node, client,
signer, baker, accuser, smart rollup node, and DAL node.



.. _seoul_breaking_changes:

Protocol Seoul
--------------

:doc:`Full Protocol Seoul Changelog<../protocols/023_seoul>`

.. _operation_encodings_s:

Operation encoding changes
^^^^^^^^^^^^^^^^^^^^^^^^^^

Protocol Seoul adds new operations and changes the encoding of some
existing operations, for instance by adding new fields.
These changes are related to the support for tz4 BLS addresses and their aggregated signatures.

Backward compatibility
~~~~~~~~~~~~~~~~~~~~~~

Most of the changes in the encodings of existing operations are either purely added operations (e.g. ``update_companion_key``) or optional fields that should not break (e.g., for operations ``reveal`` and ``update_consensus_key``).

.. warning::

  However, tool providers which do not use encodings but rather :doc:`p2p message
  format <../shell/p2p_api>` may experience some issues. For example, the ``reveal``
  operation has a new boolean field to mark the presence of the optional ``proof`` for
  tz4 revelation.
  Users of such tools should check that they are operating versions compatible with the changes introduced by the Seoul protocol, and upgrade them if needed.

Breaking changes
~~~~~~~~~~~~~~~~

Starting in protocol Seoul, the ``Double_preattestation_evidence`` and
``Double_attestation_evidence`` operations are replaced with a
new ``Double_consensus_operation_evidence`` operation,
in order to enable denunciations of aggregated consensus operations. This new
operation contains a denounced slot and two denounced consensus
operations. For the evidence to be valid, the denounced operations
must both be preattestations (each one may be aggregated or not) or
both be attestations. Moreover, both must involve the denounced
slot, that is, be either a standalone operation for this slot or an
aggregate whose committee includes this slot.
The receipts for these operations have also been reworked, see :ref:`seoul_receipts_changes`.

All existing tz4 addresses are being unrevealed when protocol S is adopted, and they must provide a proof of possession to be revealed again, see :ref:`seoul_changelog_breaking_changes`.
This proof may be generated using the client command::

	octez-client create bls proof for <alias>


.. _v22_breaking_changes:

Octez Version 22
----------------

:doc:`Full Octez Version 22 Changelog<../releases/version-22>`

Baker: Explicit choice on using DAL or not via the CLI
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Octez ``v21.3`` introduces the new ``--without-dal`` option for the baker daemon.
In Octez ``v21.3``, this option is not mandatory and will only trigger a warning.

Starting from Octez ``v22``, launching a baker daemon requires an explicit mention of the DAL.
The recommended approach is to run a DAL node and start the baker using the ``--dal-node <uri>`` option.
If you do not wish to use a DAL node, you can opt-out by using the ``--without-dal`` option.



Upcoming Changes
================

.. warning::

   Changes described in this section concern code that has been merged into the master branch but **has not been released yet**!
   They are meant as a heads-up for developers wanting to known in advance how future releases and protocols may impact developers and users.
   Note that they may also be modified or discarded before being released.

.. _octez_dev_breaking_changes:

Upcoming Octez Release
----------------------

.. This section gathers the breaking changes and deprecations listed
   in the development changelog:
   https://octez.tezos.com/docs/CHANGES-dev.html (file CHANGES.rst at
   the root of the tezos repository) -- not to be confused with the
   released changelog https://octez.tezos.com/docs/CHANGES.html (file
   docs/CHANGES.rst)

   When releasing the changes described here, don't forget to:
   - move them to a new section "Octez Version X" at the top of this page
   - add a link to the new "releases/version-X" page, cf other sections
   - in the introduction of the current page, add a link to the new section
   - update tense used to present/past if needed
   - reset the content of the "Upcoming Octez Release" section to just
     "N/A" (unless there are already changes planned for the version
     after the newly released one, of course)

N/A


.. _alpha_breaking_changes:

Development Protocol Alpha
--------------------------

:doc:`Full Protocol Alpha Changelog<../protocols/alpha>`

.. This section gathers the entries of the protocol Alpha changelog
   (docs/protocols/alpha.rst) tagged with **Breaking change** or
   **Deprecation**, with more context when useful: what breaks, who is
   affected, and what to do. Keep it in sync with that changelog: every
   tagged entry has a subsection here, possibly shared with related
   entries.

   When protocol Alpha is snapshotted, this section becomes the section
   of the new protocol, with links to and from its changelog, and a new
   empty section for protocol Alpha is created.

(No breaking changes yet.)
