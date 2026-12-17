Stateful accounts and post-quantum keys
=======================================

This page describes how protocol Alpha prepares user accounts for
cryptographic breaks, quantum or otherwise:

- *stateful accounts* are no longer tied to a single public key: they
  hold a *keyring* of named keys, possibly of different signature
  schemes, and can rotate them without changing their address
  (:ref:`keyrings_v027`). Implicit accounts keep working as before, and
  can upgrade to stateful accounts in place;
- keyrings can hold post-quantum keys: ML-DSA-44 and SLH-DSA
  (:ref:`pq_schemes_v027`);
- every stateful account has a hash-based *rescue key*, which never
  authorizes operations but lets its owner prove their identity if a
  future amendment has to stop the chain and retire a broken scheme: a
  last-resort, post-quantum rescue of funds, not a way to recover a lost
  key (:ref:`rescue_keys_v027`).

.. _keyrings_v027:

Stateful accounts
-----------------

Implicit accounts (``tz1`` to ``tz5``) are unchanged: their operations
are signed by their manager key, with the same formats, checks and gas as
before. Existing accounts, tools and signers keep working, and new
implicit accounts can still be created: exchanges and wallets which create
or use plain implicit accounts need no change. Upgrading is opt-in.

The manager operations of a *stateful account* are authorized by its
*authenticator*, a contract at the account's own address. The only
authenticator for now is the *keyring*, a native contract (implemented by
the protocol, like CLST) whose storage is a list of named public keys,
of type ``list (pair string key)``. The protocol checks the signature of
every manager operation of a stateful account against the key of its
keyring which it names, as it checks the signatures of implicit accounts:
without running a script, possibly in parallel in the mempool. The design
admits other authenticators later.

The keyring also exposes the on-chain view ``%authenticate_manager``, of
type ``pair bytes bytes``: signed bytes and a signature envelope (the
*witness*: ``0x01`` followed by the ``PACK`` of a signature by the key
``default``, or ``0x02`` followed by the ``PACK`` of the pair of a key
name and a signature by that key). It returns ``Unit``
if the signature of the bytes is valid, and fails otherwise, so that
contracts can check signatures by the keys of a stateful account.

The keyring is changed by the entrypoints ``%set_keys``, ``%add_key`` and
``%remove_key``, which can only be called by the account itself (the
protocol rejects these calls unless ``sender = destination``). The names
of the keys of a keyring are distinct, one of them is named
``default``: it is the manager key of the account (``manager_key`` RPC),
which other keys can be added next to, and one is named ``rescue_key``,
a key which never signs (see :ref:`rescue_keys_v027`). The protocol rejects a call, or an initial keyring, which would
break these rules. ``%remove_key`` of a name absent from the keyring
fails (``FAILWITH "authenticator: unknown_key_name"``): a typo in the
name of a key being revoked does not silently leave it in place. The
failures of these entrypoints, and of the view ``%authenticate_manager``
(e.g. ``authenticator: invalid_key_name`` for an envelope naming a key
with a non-printable character), are errors of the keyring: they report
no contract address, as the keyring runs at the implicit address of its
account. To rotate a key, use ``%set_keys``, or ``%add_key``
then ``%remove_key`` (or ``%set_keys`` with a new ``default`` key).

.. _keyring_bls_proofs_v027:

**Proofs of possession.** Each key supplied to ``Init_account``,
``%add_key`` or ``%set_keys`` requires a proof of possession. The upgrader
installs the account's already revealed key without asking for a new
account-bound proof. The signer concatenates the ASCII string
``Tezos proof of possession``, the chain identifier (4 bytes), the account
(21 bytes including its tag) and the tagged public key, without length
prefixes or a watermark. BLS and BLS48 use their respective proof-of-possession domains.
All other schemes sign these bytes with their usual signing algorithm.

- ``%add_key`` takes a ``pair (string %name) (key %key) (signature %proof_of_possession)``.
  ``%set_keys`` takes a list of these entries, including a proof for each
  retained key, ``rescue_key`` included. An invalid proof fails the call with
  ``authenticator: invalid_keyring_proof``.
- For ``Init_account``, derive the ``tza`` address first, then sign for
  that address. Its ``initial_keyring`` has the type of the argument of
  ``%set_keys``, the list of these entries, in Optimized form
  (``{ Pair "<name>" (Pair 0x<key> 0x<proof>) ; ... }``, the key and the
  proof as their binary encodings): each key comes with its proof. A
  keyring which is not of this form is rejected at validation
  (``authenticator.invalid_initial_storage``). Validation checks the
  signature formats and reserves gas. Application verifies each proof. An invalid
  proof fails the operation with ``validate.operation.invalid_keyring_proof``
  and leaves the account uninitialized. Proofs are neither stored in the
  keyring nor included in the address derivation.
- the upgrader takes the proof of the rescue key it installs (see
  :ref:`upgrader_v027`). It installs the revealed key of the account
  without a proof: a BLS key was
  revealed with its proof (the ``tz4`` accounts revealed before protocol
  S, without a proof, were unrevealed by its migration), and needs no
  other. The exception, as for their consensus keys, are the bootstrap
  accounts of a new chain, whose keys are revealed at genesis without
  proof: they are chosen by whoever sets up the chain, who is trusted
  anyway.

The client requests a proof from the wallet signer of each supplied key
(see :ref:`pq_client_v027`). On a remote signer, the same
``--allow-to-prove-possession`` option enables both consensus and keyring
proof requests.

**Operation size.** A keyring can store ten keys, but the complete signed
operation must fit in 64 KiB. Each SLH-DSA proof takes 7,856 bytes.
For example, a standalone ``%set_keys`` with short key names and an
Ed25519 operation signature can fit eight SLH-DSA proofs. With an SLH-DSA
operation signature, at most seven fit. Other keys and batched operations
also take space. Check the encoded size of the whole operation before
submitting it.

An account becomes a stateful account in one of two ways, and sets its
rescue key (see :ref:`rescue_keys_v027`) at the same time:

- an implicit account (``tz1`` to ``tz4``) *upgrades in place* by calling
  the upgrader contract (see :ref:`upgrader_v027`): it keeps its address,
  balance, delegate and counter; its keyring replaces its manager key.
  The call is signed by its manager key, which must be revealed (the
  ``Reveal`` may precede the call in its batch);
- a ``tza`` account, which is *counterfactual*, is created by the
  manager operation ``Init_account`` (tag 116): its address is the hash
  of the code hash of the keyring (``authenticator_code_hash``), of its
  initial storage (the keyring: the list of the names and of the keys,
  ``{ Pair "<name>" 0x<key> ; ... }``) and of a salt (at
  most 32 bytes), so it can be computed, shared and funded before the
  account exists on chain. The operation carries the keyring with the
  proofs of possession of its keys (``initial_keyring``, of the type of
  the argument of ``%set_keys``, see
  :ref:`proofs of possession <keyring_bls_proofs_v027>`): the proofs are
  not part of the address, which the protocol computes from the names
  and the keys only.
  The operation is signed by one of the keys it commits. A ``tza`` address says nothing about the keys that control
  it: an address is a handle, keys are attached to it. ``Init_account``
  must be the first operation of its batch, and may contain other
  operations after it. ``Init_account`` is only for ``tza`` accounts: an
  ``Init_account`` whose source is not a ``tza`` account is rejected
  (error ``validate.operation.init_account_requires_tza``).

.. warning::

   Computing a ``tza`` address only requires public data. Before funding it,
   make sure the initial keyring is valid and you can obtain a proof of
   possession for every key, including ``rescue_key``. If you can never
   provide these proofs, the funds are permanently locked. You cannot
   spend them before initialization or substitute a different keyring.

   A ``tza`` address commits to its keyring and salt with a 20-byte
   Blake2b hash, like the other Tezos address hashes. Someone who builds
   or salts a keyring for others could search (about 2^80 hash
   evaluations) for two different keyrings with the same address, and
   initialize the one they prefer: the first ``Init_account`` wins. Never
   fund or rely on a ``tza`` address whose keyring and salt were chosen by
   an untrusted party, unless you initialize it yourself. This is to be
   revisited if shared or threshold authorization code is added.

.. _upgrader_v027:

The upgrader
~~~~~~~~~~~~

The upgrader is a native contract (its behavior is part of the protocol:
it has no Michelson code) at the fixed address
``KT1UpgradeToStatefuLAccountNow2YZN5k``, the same on every chain,
originated at the activation of the protocol (it does not depend on
``native_contracts_enable``). This address was chosen for readability,
as the burn address ``tz1burnburn...``: no contract can be originated
at it, as that would need a preimage of its hash. The RPC ``GET
/chains/<chain>/blocks/<block>/context/upgrader/contract_hash`` returns
its address; the ``script`` and ``entrypoints`` RPCs of the contract show
its interface. It has no storage (``unit``), and a single entrypoint,
``upgrade`` (the root, hence also ``default``), of type::

  pair (key %rescue_key)
       (pair (signature %rescue_proof) (signature %acknowledgment))

where ``rescue_key`` is the rescue key of the account, a
SLH-DSA-SHA2-128s key, ``rescue_proof`` its proof of possession for the
account, the same as for any key entering a keyring (see :ref:`proofs of
possession <keyring_bls_proofs_v027>`), and ``acknowledgment`` the
acknowledgment of the account (see below). An account upgrades with a
transaction of 0 tez to the upgrader: any wallet able to call a smart
contract can upgrade an account, without supporting a new kind of
operation.

The upgrader takes no keys but the rescue key: it checks the proof of
the rescue key, then installs the keyring ``{default: <the revealed key
of the account>; rescue_key: <the rescue key>}``, whose ``default`` key
is the key which signs the call. Other keys are added afterwards, with
the keyring entrypoints, by a named-key signature (see
:ref:`keyring_changes_v027`). The account burns the storage of the
keyring,
which the receipt of the transaction shows (``paid_storage_size_diff``
and its balance updates), within its storage limit. Its reads of the
context are charged as storage reads.

**Acknowledgment.** Since any wallet can make the call, a dapp could have a
user sign it unknowingly. The call therefore carries a signature, by the
key of the account (its revealed key), of a readable statement, which
the protocol rebuilds and checks. The statement is the Michelson string,
on a single line::

  Tezos: upgrade account <account> on chain <chain_id> to a stateful account with rescue key <rescue_public_key>. The rescue key cannot recover a lost key. It can be used to recover the funds of this account if the network deprecates an insecure signature scheme.

where ``<account>`` and ``<chain_id>`` are in Base58Check (``tz1...``,
``Net...``) and ``<rescue_public_key>`` is the rescue key in Base58Check
(``SLpk...``). The signed bytes are
its Michelson ``PACK``: ``0x05`` followed by the binary encoding of the
Micheline string (``0x01``, its length on 4 bytes, its bytes), with no
watermark, as ``CHECK_SIGNATURE`` checks packed data. Wallets sign such
bytes with their generic payload signing (e.g. Beacon's
``requestSignPayload`` with the ``MICHELINE`` type), which shows the
text: a user is asked to sign a statement which says what it does. A
dapp builds the call by computing the statement and its packed bytes,
having the wallet sign them, and calling ``upgrade`` with the rescue key,
its proof and this signature. The check is charged as ``PACK`` and
``CHECK_SIGNATURE``.

The call fails if:

- the sender of the call is not its source, an implicit account
  (``upgrader.not_direct_call``): an account is only upgraded by its own
  transaction, never by a contract it calls;
- tez are sent (``upgrader.non_zero_amount``): the upgrader holds none;
- the account is a ``tza`` account (``upgrader.tza_source``) or a
  stateful account already (``upgrader.already_stateful``), or its key is
  not revealed (``upgrader.unrevealed_key``);
- the acknowledgment is not a signature of the statement by its key
  (``upgrader.invalid_acknowledgment_signature``);
- the rescue key is not a SLH-DSA-SHA2-128s key
  (``rescue_key.invalid_scheme``), or its proof does not check
  (``authenticator: invalid_keyring_proof``).

A call to the upgrader changes how its source is authorized: it must be
the last operation of its batch
(``validate.operation.upgrader_call_not_last``).

.. _keyring_changes_v027:

Key changes need a named-key signature
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The batch of a stateful account which changes its keys, i.e. which calls
its own ``%set_keys``, ``%add_key`` or ``%remove_key``, or contains an
``Update_consensus_key`` or an
``Update_companion_key``, must be signed by a named key of its keyring:
with a plain signature, it is rejected at validation
(``validate.operation.keyring_change_requires_named_key_signature``, a
``Branch`` error: whether the source is stateful depends on the branch),
whether its signature is checked or not. The consensus and companion keys
of a delegate are covered too: a consensus key set by a phished legacy
wallet would bake and attest for the delegate, could have it slashed for
double signing, and would survive any later rotation of its keyring. It
could not spend the balance of the delegate, though: no consensus key can
drain its delegate (see :ref:`pq_bakers_v027`). The plain signatures of an
upgraded account (see :ref:`signatures_v027`) are made by wallets which
do not know stateful accounts: these wallets keep working for
transactions, but a dapp cannot have them hand the control of the account
over by signing a call to ``%set_keys``. Only a wallet which knows
stateful accounts can change keys.

The residual risk of a phished upgrade is bounded: it installs the key
of the account itself, and a rescue key of the attacker's choice, which
has no power today (a rescue key never authorizes an operation), and
which the owner replaces with a wallet which knows stateful accounts
(``%set_keys`` with a new ``rescue_key``, with a named-key signature).

For now, a ``tza`` account cannot be named where the protocol needs the
hash of a key: delegates, voters, consensus keys, smart rollup stakers
and refutation opponents, whitelists, and the L1 destinations of zk
rollup operations are public key hashes, so an operation or a message
naming a ``tza`` account in one of these fields does not decode. Nor can
a ``tza`` account originate a smart rollup, publish a commitment or play
a refutation game, send zk rollup operations, publish DAL slots, or hold
CLST tokens: rollups identify the sources of these operations by public
key hashes, and CLST redeems tokens to a key hash. These operations fail
with ``signature_policy.forbidden_tza_account``, which names the account
and its role. The other smart rollup operations name no source, so a
``tza`` account may send them, and may call a contract which sends a
message to a smart rollup: it is then the source of the inbox message,
whose encoding is that of an implicit account (tag 255 for a ``tza``
account). ``Signature_policy.account_allowed`` alone decides which of
these roles a ``tza`` account may play, so that one can be opened to
``tza`` accounts once the code it needs supports them; opening a key
role (for a delegate, with an explicit consensus key) would change the
type of its field. The rollup node and the injector
sign the operations of stateful accounts with the ``default`` key of
their keyring, so operator accounts may be upgraded (they cannot be
``tza`` accounts); after a rotation of that key, its secret key must be
in their wallet, while the secret key of the address of the operator is
no longer needed (nor decrypted, nor its signer reached): its address
alone identifies it. The rollup node makes its batches of messages
smaller by the size beyond 64 bytes of the signatures of the current
signing key of each batching operator: for a stateful account, the
``default`` key of its keyring (a named-key signature); otherwise, the key
of its address (for a ``tz6`` address, the parameter set of the key in the
wallet of the rollup node, or else of its revealed key), and at most the
largest signatures (SLH-DSA-256f). This size is
read at startup and again at every block, so that a batching operator may
upgrade to a stateful account or rotate its key at any time, with or
without its rollup node running. Until it is read (at startup or after a
protocol change), the largest size is assumed (after a failed read, the
last size read is kept); in both cases full batches are only made at the
next block, when the size is read again. A batch packed before a change of
key (e.g. in the block which includes it, before the size is read again)
may no longer fit in an operation once signed by the new key: the
injector then splits it in two batches, which keep its place in the
queue, so that the messages are included in order (which costs an
operation more: to avoid it, change the key of a batching operator once
the batches it queued are included, when its queue is empty). The
injector also splits an operation grouping several batches which would
exceed the maximal size of an operation once signed. The test publication of DAL slots by the DAL node
(``--publish-slots-regularly``) takes the publishing account as an
optional fourth field, whose ``default`` key must be the given secret
key.

.. _signatures_v027:

Signatures of stateful accounts
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The signature of an operation of a stateful account is a *named-key
signature* (``For_auth``): the name of a key of the keyring, the
signature by that key, and the *authenticator hash*, the 32-byte Blake2b
hash of the identifier and storage of the authenticator of the account.
The signed bytes are the watermarked operation followed by
the byte ``0xfe``, a case byte ``0x00``, and the binary encoding of the
chain identifier, of the authenticator hash and of the key name. A
signature therefore only holds on one chain, for the keyring it was signed against and for
the key name it carries: nobody can change the name or the hash of a
signed operation (and so its hash) without invalidating it. The protocol checks the hash on every validation,
even when the signature check is skipped because the node already
validated the operation (possibly on another branch, against another
keyring), so that nodes cannot disagree on the validity of a block.
An implicit account upgraded in place may also sign with a plain
signature, as before its upgrade, as long as its ``default`` key is the
key of its address. This is a deliberate choice: upgrading to a stateful
account (to provision a rescue key, or to add post-quantum keys under
other names) must not penalize its owner by breaking the wallets and
tools which do not know stateful accounts yet. They keep working, with
compatible signatures and sizes, and the same gas while the keyring is
the key of its address alone, besides its rescue key (see
:ref:`pq_gas_v027`), until the owner
rotates the default key; from then on, the operations of the account
carry the authenticator hash, which such wallets must support. Once
other keys are added, a plain signature is also charged the access to
the keyring: wallets should estimate the gas of their operations
again. It is safe: the key of an address
never changes, so a plain signature by that key holds against any
keyring of the account whose default key it is, and the protocol checks
on every validation (even when the signature check is skipped) that the
default key is still the key of the address. It does not weaken the
account either: while the default key is the address key, a named-key
signature by that key authorizes the same operations, except changes of
keys, which need a named-key signature (see :ref:`keyring_changes_v027`). A tza account,
which has no address key, always signs with named-key signatures. The
batch whose ``Init_account`` creates it is authenticated like any batch
of a stateful account, by the keyring which the ``Init_account``
installs instead of a stored one: it is signed by a key of that keyring,
and carries the hash of that keyring, the hash with which it is stored.
Ballots and proposals follow the same rule: a named-key signature
carrying the hash of the keyring (by any key of the keyring), or a plain
signature by the key of the address while it is the default key. As for
manager operations, the rule is checked on every validation, so the check
of the signature itself may be skipped. A simulation (RPCs
``run_operation`` and ``simulate_operation``) takes the operation with
its signature, unchecked: clients fill it with a dummy named-key
signature carrying the hash of the keyring and the name of the key which
will sign. An unsigned operation (or vote) of a stateful account is
refused (``missing_signature``), except in a simulation of an implicit
account upgraded in place: wallets which do not know stateful accounts
estimate their operations unsigned, so the simulation signs it with a
dummy plain signature, valid while the default key is the key of the
address. Unsigned operations are still refused in the mempool and in
blocks.

- in binary, a ``For_auth`` signature appends to the contents of the
  operation an element of tag ``0xfe`` carrying a case byte ``0x00`` (a
  key of a keyring; the other values are refused, and reserved for other
  kinds of authenticators), the authenticator hash, the key name (at most
  255 bytes, one length byte) and, for schemes whose signatures are longer
  than 64 bytes, the signature prefix; the last 64 bytes of the signature
  are the usual 64-byte signature suffix. This is the same scheme as for BLS, ML-DSA-44 and
  SLH-DSA plain signatures;
- in JSON, a ``For_auth`` signature is an object ``{"authenticator_hash":
  ..., "key_name": ..., "signature": ...}``; a plain signature is still a
  Base58Check string.

The RPC ``GET
/chains/<chain>/blocks/<block>/context/contracts/<contract>/authenticator_hash``
returns the authenticator hash of an account (null for an implicit
account). Implicit accounts which are not stateful keep plain signatures:
a ``For_auth`` signature is only accepted from a stateful account.

.. _signed_bytes_v027:

What each signature covers
~~~~~~~~~~~~~~~~~~~~~~~~~~

The table lists the bytes signed by each signature of stateful accounts
and rescue keys (``‖`` is concatenation; ``op`` is the binary encoding of
the unsigned operation, its branch then its contents, as signed by
implicit accounts). The test vectors of these formats are listed in
:ref:`pq_test_vectors_v027`.

.. list-table::
   :header-rows: 1
   :widths: 20 40 20 20

   * - Signature
     - Signed bytes
     - Signed by
     - Where
   * - Plain signature
     - ``0x03 ‖ op``
     - an implicit account's key; or, for an upgraded account, the key of
       its address while it is its ``default`` key
     - manager operations, ballots and proposals (unchanged format)
   * - Named-key signature (``For_auth``)
     - ``0x03 ‖ op ‖ 0xfe ‖ 0x00 ‖ chain_id ‖ hash ‖ name``, where
       ``0x00`` is the case byte, ``chain_id`` is 4 bytes, ``hash`` is the
       32-byte authenticator hash, and ``name`` is the key name prefixed by
       its length on **4** bytes (big-endian). The binary operation encodes
       these fields differently: no chain identifier, and a 1-byte length
       before the name
     - the key of the keyring which ``name`` names
     - manager operations, ballots and proposals of stateful accounts,
       including the batch of an ``Init_account``, whose hash is the hash
       of the keyring it installs
   * - Upgrade acknowledgment
     - ``0x05 ‖ 0x01 ‖ len ‖ statement``: the ``PACK`` of the Michelson
       string of the statement (see :ref:`upgrader_v027`), with a 4-byte
       length, no watermark
     - the key of the upgrading account (its revealed key)
     - parameter ``acknowledgment`` of the upgrader
   * - Keyring proof of possession
     - ``"Tezos proof of possession" || chain_id || account || public_key``
       (see :ref:`proofs of possession <keyring_bls_proofs_v027>`)
     - Each key entering the keyring, ``rescue_key`` included
     - ``Init_account``, ``%set_keys``, ``%add_key``, and the upgrader
       (``rescue_proof``)
   * - Consensus or companion key proof of possession
     - ``"Tezos consensus key" ‖ chain_id ‖ delegate ‖ public_key``,
       with no additional watermark. The chain ID is 4 bytes, the
       delegate is its 21-byte tagged public key hash and the new
       public key includes its scheme tag.
     - the proposed key, using the :ref:`proof for its scheme
       <consensus_key_v027>`
     - ``Update_consensus_key`` and ``Update_companion_key``
   * - Witness of ``%authenticate_manager``
     - bytes chosen by the calling contract, with no suffix
     - ``default`` (``0x01`` envelope) or a named key (``0x02``)
     - contracts checking a signature by a stateful account

What each binding stops:

- **watermark** ``0x03`` (generic operation): a signature of an operation
  cannot be taken for a signature of a block, of a consensus operation,
  or of Michelson data (``0x05``), and conversely. The upgrade acknowledgment is
  signed as Michelson data (``0x05``): it is not an operation, and a
  wallet shows it as text. This only holds if wallets never sign raw
  bytes chosen by others which start with a watermark: see the witness
  of ``%authenticate_manager`` below.
- **tag** ``0xfe``: it is not the tag of any operation contents, so
  ``op ‖ 0xfe ‖ ...`` is not the encoding of an unsigned operation: a
  named-key signature cannot be presented as the plain signature of
  another, longer, operation. The case byte which follows it separates
  the kinds of named-key signatures, as in the binary encoding.
- **chain identifier** (named-key signatures, acknowledgment, proof of
  possession): the same account can exist on several chains (mainnet, a
  test network, Tezos X) with the same keys; a signature made for one
  chain is invalid on the others. A plain signature only commits to its
  branch, as before.
- **authenticator hash** (named-key signatures): the signature holds
  only for the keyring it was signed against. After a change of keys,
  operations signed before it (e.g. by a revoked key, or by another key
  later given the same name) are invalid, as long as the keyring does
  not come back to the same content (the hash only depends on the
  content: if a removed key is added back with the same name, at the
  same position, the operations it signed before become valid again if
  their counters are still unused); and since the hash is checked
  on every validation, even when the node skips the signature check of
  an operation it already validated on another branch, nodes cannot
  disagree on the validity of a block. The hash is 32 bytes long, not 20
  as an address: the owner of an account chooses its keyrings, so two
  keyrings with the same hash (a collision, which takes about 2^80 work
  for a 20-byte hash) would be enough for the owner to make nodes
  disagree.
- **key name** (named-key signatures): the protocol checks one key, the
  one named, rather than all keys (bounded gas); the name is part of the
  operation hash and of the signed bytes, so nobody can make a second
  valid operation, with another hash, by changing it.
- **plain signatures of upgraded accounts**: they carry no hash, but are
  only valid while ``default`` is the key of the address, which the
  protocol checks on every validation. They cannot change keys: a batch
  changing keys must carry a named-key signature (see
  :ref:`keyring_changes_v027`), so that a wallet which does not know
  stateful accounts cannot be phished into handing over the account.
- **Init_account**: the ``tza`` address commits to the keyring and the
  salt, so that nobody can initialize the account with other keys
  (``validate.operation.init_account_address_mismatch``). The signature
  is by a key of that keyring other than ``rescue_key`` and covers the
  whole batch, including the proofs of possession in ``initial_keyring``.
  The proofs are excluded from the address. Only a holder of a signing
  key of the keyring can initialize the account. The signature carries the
  hash of that keyring as it will be stored (without the proofs), as any
  operation of a stateful account: the same rule applies to every
  operation of a stateful account, the keyring being read from the
  ``Init_account`` rather than from the context.
- **acknowledgment statement**: the call to the upgrader is a plain transaction,
  which any wallet can make, so a dapp could have a user sign it
  unknowingly; the acknowledgment is a readable statement, which names the
  account, the chain and the rescue key, signed by the key of the account.
  An acknowledgment for one account, chain or rescue key is invalid for any
  other.
- **the rescue key cannot sign**: a named-key signature by
  ``rescue_key`` is refused, so the theft of a rescue key puts no funds
  at risk today. Its proof of possession, as for any keyring key, stops
  the installation of a key that nobody holds, or of the key of someone
  else, which a future rescue would then credit to the wrong owner. A
  key held under ``rescue_key`` and under another name signs under that
  other name, with its full authority.
- **Keyring proof of possession** binds a key to one account on one
  chain. The key name is outside the proof, so renaming a key does not
  change the signed bytes. Consensus key proofs use a distinct prefix.
- **Consensus or companion key proof**: the chain ID and delegate prevent
  use on another chain or by another delegate. The proof contains no
  counter or role. The same delegate can reuse it on the same chain for
  the same key, including for either role when the scheme permits both.
- **witness** of ``%authenticate_manager``: the protocol adds no context
  to the signed bytes, and no watermark: a witness of bytes starting
  with ``0x03`` (an operation, possibly followed by the suffix of a
  named-key signature) is a valid signature of that operation. Wallets
  must only make witnesses of Michelson data (bytes starting with
  ``0x05``, which they display), never of bytes starting with another
  watermark, as for any generic payload signing. The contract must
  include its own context (e.g. its address, the chain identifier and a
  nonce) to stop replays.

The layout of a named-key signature is identified by its tag ``0xfe``
and its case byte, in the binary encoding of operations and in the signed
suffix alike. The only case is ``0x00``, a key of a keyring, whose
authenticator hash is mandatory. Should an amendment add another kind of
authenticator, or sign other fields (for example, drop the hash), it can
introduce another case under the same tag, so that signatures of the two
layouts cannot be confused, without using another of the tags reserved
for elements which are not operations (from ``0xfd``).

.. _pq_schemes_v027:

Signature schemes
-----------------

Environment V18 uses version 4 of the signature module, which adds
SLH-DSA. The roles a scheme may play are decided by a single function of
the protocol, ``Signature_policy.allowed``:

.. list-table::
   :header-rows: 1

   * - Scheme
     - Keyring key, ``CHECK_SIGNATURE``
     - Implicit account (``tzN``)
     - Delegate, consensus key
     - Companion key
   * - Ed25519, Secp256k1, P-256
     - yes
     - yes
     - yes
     - no
   * - BLS
     - yes
     - yes
     - yes
     - yes
   * - ML-DSA-44
     - yes
     - no
     - no
     - no
   * - SLH-DSA
     - yes
     - no
     - no
     - no

Post-quantum keys (ML-DSA-44 and SLH-DSA) only live in keyrings and in
Michelson: no ``tz5`` or ``tz6`` implicit account can be created (the
``tz5_account_enable`` constant of previous protocols is removed), so that
new post-quantum accounts are stateful accounts, whose keys can be rotated.

SLH-DSA
~~~~~~~

`SLH-DSA <https://csrc.nist.gov/pubs/fips/205/final>`_ (FIPS 205) is the
stateless hash-based signature standard: its security only relies on hash
functions. Tezos uses its SLH-DSA-SHA2-128s parameter set (security
category 1, small signatures):

- public keys (32 bytes), secret keys (64 bytes) and signatures (7856
  bytes) are those of FIPS 205;
- prefixes: ``SLpk`` (public keys), ``SLsk`` (secret keys), ``SLesk``
  (encrypted secret keys), ``SLsig`` (multipart signatures), ``tz6``
  (public key hashes, which cannot be account addresses);
- signing is hedged, with fresh randomness (FIPS 205, pure interface,
  empty context); what is signed is the Blake2b digest of the watermarked
  message.

SLH-DSA signatures are encoded in several Base58Check parts, because
Base58 decoding is quadratic in the length of its input: parts of bounded
length keep the decoding of a signature cheap. They use the *multipart*
Base58Check encoding: the prefix followed by the signature is cut in parts
of 1024 bytes, each part is Base58Check-encoded (so only the first one
starts with the prefix), and the parts are joined with ``.``. The other
encodings do not change.

The implementation is the RustCrypto
`slh-dsa <https://github.com/RustCrypto/signatures/tree/master/slh-dsa>`__
crate (pure Rust), bound to OCaml in ``src/rust_slh_dsa`` as libcrux-ml-dsa
is for ML-DSA-44, and checked against NIST ACVP vectors.

.. warning::

   The slh-dsa crate has not been independently audited.

.. _pq_gas_v027:

Gas
~~~

The gas of ``CHECK_SIGNATURE`` with SLH-DSA keys is benchmarked as for the
other schemes, then scaled to its worst case. The verification makes at
most 3929 hash calls (FIPS 205: one for the message digest,
``k (a + 1) + 1`` for the FORS signature, and, on each of the ``d``
layers, ``15 len`` for the WOTS+ chains, one for the WOTS+ public key and
``h'`` for the authentication path, with ``len = 2n + 3``), but about 2124
on average: the lengths of the WOTS+ chains depend on the randomness of
the signer, who can grind them. The benchmark measures random signatures,
so its constant term is multiplied by 15/8, above 3929 / 2124: 1509 gas
without the message term, which is the same 1.125 milligas per byte of the
message as for the other schemes.

The parsing and unparsing of the keys and signatures of each scheme, in
binary and in Base58Check form, are charged the benchmarked costs of that
scheme. A binary signature of 64 bytes, whose scheme is not known, is
charged the largest cost of the schemes of that size. Key hashes cost the
same for every scheme.

``HASH_KEY`` is charged by the scheme of its key: more for ML-DSA-44 keys
(1312 bytes) and for ``tz2`` keys, whose point is serialised first. The
comparison of two ML-DSA-44 keys pays for the copies of their bytes.

The signature checks of implicit accounts cost exactly as before, so as
not to break wallets: the lookups of the authentication state of the
source (read once per batch) are a fixed work covered by the base cost of
manager operations. So does the *legacy path*: a plain signature of an
upgraded account whose keyring is the key of its address alone (named
``default``), besides its rescue key, costs exactly what the same
operation costs from an
implicit account which is not stateful. Otherwise, the
authorization of a manager operation of a stateful account costs the
check of its signature, as for an implicit account (over the operation
and the signed suffix: chain, authenticator hash and key name), plus the
read and decoding of the keyring (a few hundred gas, growing with the
size of the keyring). The simulation of an operation, whose dummy
signature names the key which will sign, is charged the signature check
of that key. The read
of the hash of the authenticator is also charged, as a storage read. The
batch of an ``Init_account`` is charged, instead of the read of the
keyring, the hash of the keyring it installs.

The access to the keyring makes the gas of a plain signature depend on
the branch (whether the account is stateful, and whether its keyring is
the key of its address alone, besides its rescue key): an operation
whose gas limit lacks only
this access is refused with the ``Branch`` error
``validate.operation.insufficient_gas_for_keyring_access``, so that the
mempool may still include it on a branch where it is valid.

``VIEW`` on an implicit address reads whether the account is stateful
(a stateful account has views, such as ``%authenticate_manager``): that
read is charged as a storage read. On an implicit account which is not
stateful, ``VIEW`` returns ``None``, as before.

.. _rescue_keys_v027:

Rescue keys
--------------

A rescue key is a SLH-DSA-SHA2-128s key (FIPS 205, the scheme of
``tz6`` keys, see :ref:`pq_schemes_v027`) which every keyring holds
under the reserved name ``rescue_key``. Its security only relies on
SHA-256.

A rescue key never authorizes an operation: the protocol refuses a
named-key signature by ``rescue_key`` (error ``rescue_key.cannot_sign``),
for manager operations, for changes of keys, and for ballots and
proposals. It is a last-resort, post-quantum rescue of funds: should a
scheme used by keyrings, or by consensus keys, be broken, an amendment
can stop the chain, retire the scheme, and let the owners of accounts
prove their identity with their rescue key to provision new keys (for
bakers, likely post-quantum consensus keys). Because it cannot sign
today, its theft puts no funds at risk.

A rescue key is **not** a recovery mechanism for lost keys. As the
upgrade acknowledgment statement says, it can only be used to recover the funds
of the account if the network deprecates an insecure signature scheme.
No protocol lets a rescue key sign, replace a key, or move funds today:
the owner of an account whose other keyring keys are all lost cannot get
its funds back with its rescue key, and a future rescue, if ever needed,
is only foreseen in that case, through an amendment. Against the loss of
a key, use the keyring:

- hold a second key in the keyring, e.g. kept offline, under another
  name: it can sign the operations of the account, including changes of
  keys, if the ``default`` key is lost;
- a lost key is revoked by another key of the keyring, with a named-key
  signature by that other key, without changing the address of the
  account: ``%remove_key`` for a key other than ``default`` and
  ``rescue_key``, ``%set_keys`` for those two.

Every key of a keyring, except ``rescue_key``, has the full authority of
the account, including changes of keys: a second key protects against
the loss of a key, not against its theft, since whoever steals a key can
also remove the others.

Every keyring has a ``rescue_key``, whose scheme is SLH-DSA-SHA2-128s
(errors ``rescue_key.missing`` and ``rescue_key.invalid_scheme``
otherwise). The same key can also be held under another name, e.g. a
``tz6`` key which signs operations under the name ``pq``: a rescue key
does not need its own seed. The rescue key enters a keyring like any
other key, with the proof of possession of keyring keys (see
:ref:`proofs of possession <keyring_bls_proofs_v027>`). It is set:

- by ``Init_account``, which includes it with its proof in
  ``initial_keyring`` (see :ref:`keyrings_v027`);
- by the upgrader, from its parameters ``rescue_key`` and
  ``rescue_proof`` (see :ref:`upgrader_v027`);
- by ``%set_keys``, which replaces it: ``%set_keys`` must keep a
  ``rescue_key`` entry, with its proof, even when the key does not
  change. ``%add_key`` and ``%remove_key`` cannot change it:
  ``%add_key`` of a ``rescue_key`` entry fails, as for any name already
  in the keyring, and ``%remove_key`` cannot remove it (error
  ``rescue_key.missing``).

SLH-DSA is stateless: unlike the one-time leaves of a hash-based
stateful scheme, its key can sign several messages. So the protocol does
not record which rescue keys were ever provisioned, and the same rescue
key can be set for several accounts, or on several chains. Using one
rescue key for many accounts ties their rescue together: generate one
per account unless you want that.

The RPC ``GET
/chains/<chain>/blocks/<block>/context/contracts/<contract>/rescue_key``
returns the rescue key of an account, read from its keyring.

.. _pq_transition_v027:

Transition
----------

- Existing ``tz1`` to ``tz4`` users keep their address: they upgrade in
  place (a ``Reveal`` if their key is not revealed yet, then the call to
  the upgrader), and then, in a following operation, rotate their
  ``default`` key to a post-quantum key with a wallet which knows
  stateful accounts. After the rotation, plain (e.g. Ed25519) signatures
  by the key of the address are refused. This is also how an exchange
  keeps withdrawing to a familiar ``tz1`` address, and how the hot
  wallets of an exchange upgrade without changing their signing stack:
  plain signatures stay valid as long as ``default`` is the key of the
  address (see :ref:`signatures_v027`).

For integrators adopting ``tza`` addresses:

- the Base58Check prefix of a ``tza`` address is ``tza``, and an address
  is 36 characters long (the Base58Check encoding of a 20-byte Blake2b
  hash), like a ``tz1`` address;
- in binary, an implicit account (e.g. a ``public_key_hash`` field of an
  operation, or the ``source`` of a manager operation) is a one-byte tag
  followed by 20 bytes: tags 0 to 3 for ``tz1`` to ``tz4`` (as before),
  and tag 255 (``0xff``) for ``tza``. A contract (e.g. the ``destination``
  of a transaction) adds the usual tag ``0x00`` (implicit) or ``0x01``
  (originated) in front: a ``tza`` contract is ``0x00ff`` followed by its
  20-byte hash;
- an example of a regular expression accepting ``tz1`` to ``tz4``,
  ``tza`` and ``KT1`` addresses:
  ``^(tz[1-4a]|KT1)[1-9A-HJ-NP-Za-km-z]{33}$``.

.. _pq_bakers_v027:

Bakers
------

Consensus keys work as before, except for the initial consensus key of
a stateful delegate (below). Delegates upgrade to stateful accounts
like any other account, and so have a rescue key. The rescue key
never signs consensus operations: it is only an identity anchor, to
provision new keys after a chain stop.

Every delegate has a consensus key, stored apart from its keyring, and
set when it registers (self-delegates). An account which is not stateful
registers with the key of its address. A stateful account (``tz1`` to
``tz4``) registers whatever its keyring, even after a rotation: its
keyring authorizes the account, whatever the key of its address. Its
initial consensus key is the ``default`` key of its keyring if its
scheme may be a consensus key (Ed25519, secp256k1, P-256 or BLS),
otherwise the first key of its keyring, in
their order, whose scheme may. A keyring without such a key (only
post-quantum keys) cannot register, with error
``delegate.no_consensus_capable_key``: add a classical key to the
keyring, register, then rotate the keyring. As by
``Update_consensus_key``, the initial consensus key cannot be the key of
another delegate, nor a consensus key, active or pending, of another
delegate, and the key of its address cannot be a consensus key of
another delegate. Registration does not require a separate consensus
key proof. For a subsequent rotation, the delegate must provide a proof
from the new key. A remote signer generating that proof must support
``key_proof`` and enable ``--allow-to-prove-possession``. Its baking
magic-byte filter can stay in place.

A ``tza`` account cannot be a delegate for now. The keys of the
keyring of a delegate sign its ballots and proposals, as its manager
operations; they may be of any scheme a keyring accepts, including
post-quantum ones.
As a consequence:

- rotating the keyring does not rotate the consensus key: a baker whose
  key is compromised must also update its consensus key
  (``Update_consensus_key``);
- denunciations of double signing are checked against the consensus key
  active at the level of the offence, and slashing applies to the
  delegate: rotating keyring or consensus keys does not escape them.
- a consensus key cannot drain its delegate: the ``Drain_delegate``
  operation is removed. Only the keys of the keyring spend the balance of
  a stateful delegate: a baker whose keyring holds only post-quantum keys
  does not lose its liquid balance if its consensus key, of a classical
  scheme, is broken. The consensus key still bakes and attests, and its
  double signing still slashes the stake of the delegate.

.. _pq_test_vectors_v027:

Test vectors
------------

The file ``src/proto_027_PtVienna/lib_client/test/pq_test_vectors.json`` holds
test vectors for wallets and SDKs, on mainnet (``NetXdQprcVkpaWU``),
from keys derived from fixed seeds:

- ``keys``: the keys used (Ed25519, BLS, ML-DSA-44, SLH-DSA-SHA2-128s,
  and the SLH-DSA rescue key of every keyring), with their seeds, secret
  and public keys, and the binary encodings of the public keys;
- ``signatures``: a signature by each key of the same message, with the
  watermark of operations (``0x03``), and what the scheme signs: the
  Blake2b digest of the watermarked message (``signed_digest``), or, for
  BLS, the watermarked message itself (``signed_bytes``);
- ``keyring``, ``tza_addresses``: keyrings (their keys, their storage in
  Micheline and in binary, their authenticator hash) and the ``tza``
  addresses they commit with a salt (Base58Check and binary);
- ``init_account``: an ``Init_account`` (tag 116), signed by the
  ``default`` key and by the key ``pq``, with the authenticator hash of
  the keyring the ``Init_account`` installs; and the
  ``Init_account`` of an account
  whose keyring holds a BLS key, whose ``Init_account`` carries the
  proofs of possession of its keys (in its ``initial_keyring``), signed by
  the BLS key;
- ``keyring_changes``: two alternative calls, from the same keyring, to
  ``%add_key`` (a BLS key with its proof of possession) and ``%set_keys``
  (a new keyring with a BLS key, its proof, and an SLH-DSA key), their
  parameters in Michelson and Micheline, and the
  proof of possession of the BLS key;
- ``named_key_signatures``: a transaction of a stateful account signed by
  each of its keys, with the authenticator hash, and by the SLH-DSA key
  of the keyring installed by ``%set_keys``;
- ``upgrade``: the rescue key of an upgrade, its proof of possession and
  the message it signs, the acknowledgment statement, its packed bytes, its
  signature, and the parameter of the call to the upgrader.

Each operation comes with its JSON and binary encodings, the bytes
signed (and the suffix of a named-key signature), and its hash. Its
signature and encodings are checked, but it is not validated: its branch,
fee, counter, gas and storage limits are placeholders. The keys are
derived from their seeds as Octez derives them; for SLH-DSA keys, this
derivation is specific to Octez, so SDKs should start from the secret
keys. The seeds are public: never use these keys
on any chain. The
ML-DSA-44 and SLH-DSA signatures use the deterministic variants of FIPS
204 (zero randomness) and FIPS 205 (``PK.seed`` as randomness), so that
they can be reproduced; Octez signs with fresh randomness (hedged mode),
so its signatures differ, and both verify.

The vectors are generated from the code of the client and of the
protocol, which also checks every signature, by the test
``src/proto_027_PtVienna/lib_client/test/test_pq_test_vectors.ml``: it fails if
the file is not what the code generates. After a deliberate change of a
format, regenerate the file with ``dune exec
src/proto_027_PtVienna/lib_client/test/main.exe -- --file
test_pq_test_vectors.ml -a regenerate=true``.

.. _pq_indexers_v027:

For indexers
------------

**Recognising accounts.** An account is *stateful* iff the RPC ``GET
/chains/<chain>/blocks/<block>/context/contracts/<account>/authenticator_hash``
returns a hash (it returns ``null`` for the other implicit accounts, and
fails for originated contracts); the RPC
``.../authenticator_keys`` returns its keyring, a list of ``{"name":
..., "public_key": ...}`` objects (``null`` if it is not stateful). An
account stays stateful once it is, and is never deallocated: when its
balance reaches zero, it stays allocated with a zero balance, as a
delegate does. It keeps its counter, it is still listed among the
contracts, and crediting it again pays no allocation burn. With a zero
balance, it can still submit operations whose fee is zero, as a delegate
can; an operation whose fees it cannot pay fails with
``contract.balance_too_low``. The ``manager_key`` RPC returns the
``default`` key of the keyring of a stateful account, which counts as
revealed. A ``tza`` account is recognised by its address
(Base58Check prefix ``tza``; binary tag ``0xff``, see
:ref:`pq_transition_v027`); it has no key until its ``Init_account``,
and is never the source of a ``Reveal``
(``validate.operation.reveal_with_tza_source``).

**Becoming stateful.** An account becomes stateful by one of:

- a successful transaction of 0 tez from an implicit account ``tz1`` to
  ``tz4`` to the upgrader ``KT1UpgradeToStatefuLAccountNow2YZN5k`` (RPC
  ``GET /chains/<chain>/blocks/<block>/context/upgrader/contract_hash``),
  entrypoint ``upgrade`` (or ``default``), whose parameter carries the
  rescue public key, its proof and the acknowledgment (see
  :ref:`upgrader_v027`). Its receipt is a transaction receipt, whose
  ``paid_storage_size_diff`` and balance updates show the burn of the
  storage of the keyring. The keyring is ``{default: <the key of the
  account>; rescue_key: <the rescue key>}``;
- a successful manager operation of kind ``init_account`` (binary tag
  116), fields ``authenticator_code_hash``, ``initial_keyring`` (the
  keyring with the proofs of possession of its keys: a Michelson list of
  ``Pair "<name>" (Pair 0x<key> 0x<proof>)`` entries, the Optimized form
  of the argument of ``%set_keys``, see :ref:`proofs of possession
  <keyring_bls_proofs_v027>`) and ``salt``, whose source is the ``tza``
  account it creates. Its result has
  the fields ``balance_updates`` (the burn of the storage of the keyring), ``consumed_milligas`` and
  ``storage_size``. It is the first operation of its batch.

**Keyring changes** are transactions from a stateful account to itself,
with the entrypoint ``set_keys``, ``add_key`` or ``remove_key`` (the
parameter is a list of entries, an entry, or a name; an entry is a
``pair (string %name) (key %key) (signature %proof_of_possession)``).
Their receipt is
a transaction receipt whose ``storage`` is the new keyring, without the
proofs; the simplest way to follow keyrings is to read
``authenticator_keys`` at the blocks which contain such transactions,
``init_account`` operations or calls to the upgrader. The ``proof`` field of
``update_consensus_key`` and ``update_companion_key`` carries the
proposed key's proof of possession (see :ref:`signed_bytes_v027`).

**Rescue keys** are the keys named ``rescue_key`` in keyrings: they
change with the keyring. The RPC ``GET .../contracts/<account>/rescue_key``
returns the current rescue key of an account, as a public key in
Base58Check (``null`` if it is not stateful).

**Signatures.** The ``signature`` of an operation of a stateful account
is, in JSON, either a Base58Check string (a plain signature) or an
object ``{"authenticator_hash": ..., "key_name": ..., "signature":
...}`` (a named-key signature). The ``key_name`` identifies the key which
signed, in the keyring whose hash the signature carries (the keyring of
the account before the batch; for the batch of an ``Init_account``, the
keyring it installs). In
binary, a named-key signature is a last element of the contents list,
of tag ``0xfe`` (see :ref:`signatures_v027`). Ballots and proposals of
stateful delegates are signed the same way.

**Other changes.** Stateful implicit accounts have the view
``%authenticate_manager``. The RPCs of the script cache
(``.../context/cache/contracts/...``) only list originated contracts,
though the cache also holds keyrings.

.. _pq_client_v027:

Client
------

- ``octez-client gen keys <alias> --sig slhdsa [--seed <seed>]``
  generates an SLH-DSA-SHA2-128s key; ``--seed`` (32 bytes) derives any
  key deterministically.
  Give the seed as ``file:<path>`` (a file holding it in hexadecimal) or
  as ``-`` (prompted for, without echo): a seed written in hexadecimal on
  the command line is visible to the other users of the machine and stays
  in the shell history, and is only meant for tests. The wallet files are
  shared by the clients of all protocols: a client from this release reads
  a wallet holding SLH-DSA (or tza) entries for every protocol, ignoring the
  entries it cannot read and keeping them when it writes; an older
  octez-client cannot read such a wallet at all. Use an up-to-date
  octez-client, or a separate wallet directory, for SLH-DSA keys.
- A rescue key is an SLH-DSA key of the wallet, made with ``octez-client
  gen keys <alias> --sig slhdsa``. The wallet signs its proof of
  possession for each account, as for the other keys of a keyring. The
  same rescue key can serve many accounts (see :ref:`rescue_keys_v027`).
- ``octez-client upgrade <account> to stateful account with rescue key
  <alias>`` upgrades an implicit account: it calls the upgrader, with
  the acknowledgment signed by the key of the account, and the proof of
  possession of the rescue key; its keyring holds its key as ``default``
  and the rescue key as ``rescue_key``. Other keys are set afterwards
  with ``set keys for``. If the key of the account is not revealed and no
  fee is given (``--fee``), the client reveals it first, in the same
  operation. Before anything is signed, the command prints
  the acknowledgment statement and asks on stdin whether to sign it
  (``y`` to go on). ``--yes`` (``-y``) skips the question, for scripts;
  without ``--yes``, a stdin which gives no answer (e.g. closed) makes
  the command fail. The question is printed on stdout, with the output of
  the command, and the password of an encrypted key is read from the same
  stdin as the answer: scripts pass ``--yes``.
- ``octez-client show upgrade acknowledgment for <account> with rescue
  key <alias>`` prints the acknowledgment statement and its packed
  bytes, without signing anything. ``octez-client show upgrade parameter
  for <account> with rescue key <alias> [--acknowledgment-signature
  <signature>]`` prints the address of the upgrader and the parameter of
  the call which upgrades the account, for any wallet to make (e.g.
  ``octez-client sign bytes <bytes> for <account>``, then ``octez-client
  transfer 0 from <account> to <upgrader> --entrypoint upgrade --arg
  '<parameter>' --burn-cap 1``); the acknowledgment is the given
  signature, or signed with the key of the account if the wallet holds
  it. When it prints a parameter, the wallet also signs the proof of
  possession of the rescue key for the account; without an
  acknowledgment (the wallet does not hold the key of the account and no
  ``--acknowledgment-signature`` is given) it prints the acknowledgment
  statement and its bytes only and signs nothing.
- ``octez-client compute tza address from keys <name>=<key> ...`` and
  ``octez-client init tza account <alias> with keys <name>=<key> ...
  --salt <hex>`` create ``tza`` accounts. The keys include the rescue
  key, as ``rescue_key=<alias>``, and ``compute tza address`` refuses a
  keyring which the protocol refuses. The
  account pays the fees of its ``Init_account``, so fund the computed
  address first, and pass the same salt to ``init tza account``. The
  alias must not be the name of a key alias (unless ``--force``):
  otherwise ``transfer`` would designate the tza account and the manager
  commands the key account by the same name.
- ``set keys for``, ``add key`` and ``init tza account`` give each key
  with its proof of possession (see :ref:`proofs of possession
  <keyring_bls_proofs_v027>`). Each key needs a signer in the wallet,
  including with ``--dry-run``. A remote signer needs to support the
  ``keyring`` purpose of ``key_proof`` and enable
  ``--allow-to-prove-possession``. The signer builds the proof message
  from the chain ID, account and public key. Its magic-byte filter for
  ordinary signing can stay unchanged.
- ``set keys for`` replaces the rescue key when its keys include a
  ``rescue_key=<alias>`` entry, and keeps the current rescue key, with a
  new proof, otherwise.
- ``set keys``, ``add key``, ``remove key`` and ``list keys`` manage
  keyrings; ``--key-name`` signs with a named key (stateful accounts
  only). The source of these commands is a key alias (or a public key
  hash), or else a tza address or the alias of a tza account: a contract
  alias does not shadow a key alias; ``key:<alias>`` and
  ``contract:<alias>`` designate the key alias or the contract alias
  explicitly, and a tza address can be given in a file
  (``file:<path>``). ``--key-name`` also applies to a managed contract
  (``manager.tz``) source, whose operations are signed by its manager.
  ``--payer`` of ``run script`` (and the other script and view commands)
  accepts tza accounts. The client signs the operations of stateful accounts with the
  key of their keyring (by default, ``default``), the chain identifier,
  the authenticator hash and the key name.
- A smart rollup node (or injector) whose operator is a stateful account
  checks at startup the active (``default``) key of its keyring when it
  differs from the key of its address: its secret key must be in the
  wallet, encrypted keys are decrypted then (with
  ``--password-filename`` if given), and remote signers must be
  reachable.
