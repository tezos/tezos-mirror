Development Changelog
'''''''''''''''''''''

**NB:** The changelog for releases can be found at: https://octez.tezos.com/docs/CHANGES.html


This file lists the changes added to each version of octez-node,
octez-client, and the other Octez executables. The changes to the economic
protocol are documented in the ``docs/protocols/`` directory; in
particular in ``docs/protocols/alpha.rst``.

When you make a commit on master, you can add an item in one of the
following subsections (node, client, …) to document your commit or the
set of related commits. This will ensure that this change is not
forgotten in the final changelog, which can be found in ``docs/CHANGES.rst``.
By having your commits update this file you also make it easy to find the
commits which are related to your changes using ``git log -p -- CHANGES.rst``.
Relevant items are moved to ``docs/CHANGES.rst`` after each release.

Only describe changes which affect users (bug fixes and new features),
or which will affect users in the future (deprecated features),
not refactorings or tests. Changes to the documentation do not need to
be documented here either.

Breaking changes and deprecated features should be prefixed with the
appropriate tag **Breaking change** or **Deprecation**, and also added
to the breaking changes page in
``docs/introduction/breaking_changes.rst``, section "Upcoming Octez
Release".


General
-------

- The Ushuaia protocol (025) has been frozen. The ``octez-baker-PsUshuai`` and
  ``octez-accuser-PsUshuai`` executables have been removed.

- Bounded the read that follows the rejection of an oversized RPC request
  body: the remainder is discarded within a bounded time and number of
  bytes, after which the connection is released rather than held for as
  long as the client keeps sending. Without this bound, one endless upload
  per connection slot would suffice to exhaust the server's active
  connection slots. As a consequence, a client still uploading more than
  twice the cap when its request is rejected may see its connection reset
  instead of reading the 413 response. (MR :gl:`!22629`)

- An RPC request body within the cap must now arrive within 60 seconds, with
  no pause over 10 seconds, or the server answers with HTTP 408 and closes the
  connection. Sending a body at the default cap thus takes an upload rate of at
  least about 273 KiB/s on the node and the DAL node (16 MiB cap), and 546 KiB/s
  on the smart rollup node (32 MiB cap). (MR :gl:`!22629`)

- An RPC request whose body ends before the length declared in its
  ``Content-Length`` is now answered with HTTP 400, where the truncated body
  used to be handed to the RPC as if complete. (MR :gl:`!22629`)

Node
----

- The RPC server now rejects with HTTP 413 requests whose body exceeds the cap
  set by the new ``--rpc-max-request-body`` option (in bytes, 16 MiB by
  default).

- The ``sources`` argument of the ``pending_operations`` and
  ``monitor_operations`` RPCs of the mempool accepts the addresses of tza
  accounts, which identify the operations of these accounts.

Client
------

- Added the BLS48-581 signature scheme (``tz7`` addresses, ``B8pk`` public
  keys, ``B8sk`` secret keys, ``B8esk`` encrypted secret keys, ``B8sig``
  signatures): ``octez-client gen keys <alias> -s bls48``. Protocol Alpha
  does not accept these keys yet: they are behind feature flags
  (``tz7_account_enable``, ``tz7_consensus_key_enable``) which are unset.

- **Breaking change** For protocol V027, ``octez-client`` requests a proof
  for every key when initializing a keyring, adding a key or replacing
  the keyring. Replacing a keyring also requires proofs for retained keys.
  Each signer must be reachable, even for a dry run. Remote signers need
  the keyring purpose of ``Key_proof`` and ``--allow-to-prove-possession``.
  (MR :gl:`!586`)

- Added a ``--seed <hex>`` option to ``gen keys``, which derives the key pair
  from a 32-byte seed, for every signature scheme. Anyone who knows the seed
  knows the secret key.

- **Breaking change** For protocol V027, the commands of ``octez-client``
  that set a consensus or companion key include a proof of possession of the
  new key whatever its scheme, bound to the delegate and to the chain. They
  need the secret key of the new key, or a proof given with
  ``--consensus-key-pop`` or ``--companion-key-pop``, made by the new command
  ``create consensus key proof for <key> and delegate <mgr>``; proofs made by
  ``create bls proof`` are no longer accepted for these keys.

- For protocol V027, the participants of an aggregated or threshold tz4
  key make this proof with option ``--override-public-key`` of ``create
  consensus key proof``, and combine their proofs with option
  ``--delegate`` of ``aggregate bls proofs`` or of the new command
  ``threshold bls proofs``.

Signer
------

- Added the ``bls48_prove_possession`` request (HTTP service
  ``/bls48_prove_possession/<pkh>``, socket request tag 9): the proof of
  possession of a BLS48-581 (``tz7``) key, over its public key. It is
  answered by a signer started with ``--allow-to-prove-possession``, and
  authenticated as the other requests by a signer started with
  ``--require-authentication``. A signer of an earlier version answers it
  with a missing service (HTTP) or a closed connection (socket).

- Added the signer request ``Key_proof`` (``POST /key_proof/<pkh>`` over HTTP)
  for tz1 through tz4 and tz7 consensus keys, and tz4 and tz7 companion
  keys. It requires
  ``--allow-to-prove-possession``. The signer reconstructs the message from
  the chain ID, delegate and proposed key. The magic-byte filter and high
  watermark still apply to ordinary signing requests.

Baker
-----

Accuser
-------

Proxy Server
------------

Protocol Compiler And Environment
---------------------------------

Codec
-----

Docker Images
-------------

Packaging
---------

Smart Rollup node
-----------------

Smart Rollup WASM Debugger
--------------------------

Data Availability Layer (DAL)
-----------------------------

DAL node
~~~~~~~~

- The DAL node now commits the skip-list cells for each finalized level in
  one SQLite transaction. This reduces disk synchronization overhead that
  could cause attesters to fall behind L1 and miss DAL slots. During pruning,
  the node also deletes cells and their slot mappings in one transaction so
  an interrupted deletion cannot leave mappings pointing to missing cells.

- The RPC server now rejects with HTTP 413 requests whose body exceeds the cap
  set by the new ``--rpc-max-request-body`` option (in bytes, 16 MiB by
  default).

- ``--publish-slots-regularly`` takes the publishing account as an optional
  fourth field (``FREQ-SLOT-SECRETKEY-ADDRESS``, also in the configuration
  file), for a stateful account whose ``default`` key, the given secret key,
  is not the key of its address. The DAL node signs the operations of a
  stateful account with the ``default`` key of its keyring.

Miscellaneous
-------------
