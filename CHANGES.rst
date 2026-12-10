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

- RPC servers now enable TCP keepalive on accepted connections, so that
  connections whose peer has disappeared without closing (e.g. behind a
  NAT or load balancer that drops idle flows) are eventually closed and
  their resources released, instead of being retained until restart.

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

- **Breaking change** The node ``/metrics`` endpoint is no longer served
  on the ``--rpc-addr`` (or ``--external-rpc-addr``) listener; querying
  ``/metrics`` on the RPC port now returns ``404``. Metrics are served
  only by the dedicated metrics server enabled with ``--metrics-addr``.
  This aligns the node with the smart rollup and
  DAL nodes. Setups scraping ``/metrics`` on the RPC port must now run the
  node with ``--metrics-addr``.

Client
------

- Added the BLS48-581 signature scheme (``tz7`` addresses, ``B8pk`` public
  keys, ``B8sk`` secret keys, ``B8esk`` encrypted secret keys, ``B8sig``
  signatures): ``octez-client gen keys <alias> -s bls48``. Protocol Alpha
  does not accept these keys yet: they are behind feature flags
  (``tz7_account_enable``, ``tz7_consensus_key_enable``) which are unset.

Signer
------

- Added the ``bls48_prove_possession`` request (HTTP service
  ``/bls48_prove_possession/<pkh>``, socket request tag 9): the proof of
  possession of a BLS48-581 (``tz7``) key, over its public key. It is
  answered by a signer started with ``--allow-to-prove-possession``, and
  authenticated as the other requests by a signer started with
  ``--require-authentication``. A signer of an earlier version answers it
  with a missing service (HTTP) or a closed connection (socket).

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

- The RPC server now rejects with HTTP 413 requests whose body exceeds the cap
  set by the new ``--rpc-max-request-body`` option (in bytes, 16 MiB by
  default).

- Added a ``--ignore-l1-history-check`` flag to the ``run`` command, which
  downgrades the startup check that the L1 node retains enough block history
  from an error to a warning. This is intended for test networks where the
  operator does not control the L1 node and cannot recompile the DAL node. The
  flag is not honored on mainnet, where the check is always enforced. (MR
  :gl:`!21934`)

- Fixed the ``/monitor/synchronized`` RPC, which previously emitted no output
  on a steady-state node already synchronized with L1 (the underlying watcher
  only fires on status transitions). The current L1 crawler status is now
  pushed as the first stream element on subscription. (MR :gl:`!21864`)

- The DAL node now stops if it detects that a registered attester attested a slot
  containing traps, preventing further reward loss. (MR :gl:`!21544`)

Miscellaneous
-------------
