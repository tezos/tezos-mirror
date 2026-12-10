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

- The Tallinn protocol (024) has been frozen. The ``octez-baker-PtTALLiN`` and
  ``octez-accuser-PtTALLiN`` executables have been removed.

- The Ushuaia protocol (025) has been frozen. The ``octez-baker-PsUshuai`` and
  ``octez-accuser-PsUshuai`` executables have been removed.

- RPC servers now enable TCP keepalive on accepted connections, so that
  connections whose peer has disappeared without closing (e.g. behind a
  NAT or load balancer that drops idle flows) are eventually closed and
  their resources released, instead of being retained until restart.

- RPC servers now normalize absolute-form request targets
  (``http://host/path``) to their origin-form equivalent (``/path``)
  before handling them.

- BLS12-381: the blst binding stubs now reject point encodings whose length is
  not the expected size, returning ``BLST_BAD_ENCODING``. Previously
  ``blst_p{1,2}_uncompress``/``deserialize`` read a fixed number of bytes
  regardless of the OCaml buffer's length, so a shorter input read past the end
  of the value and a longer one had its trailing bytes silently ignored. As a
  consequence ``G1``/``G2.check_bytes`` no longer accepts a compressed encoding,
  in line with its documentation.

- Building the smart rollup node from source now requires ``libclang`` and
  clang's builtin headers, used by RocksDB's ``bindgen``. Install them from
  your system package manager: ``libclang-dev`` on Debian and Ubuntu.
  (MR :gl:`!22818`, MR :gl:`!22827`)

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

- Fixed handling of the source optional argument of the ``POST
  chains/<chain>/blocks/<block>/helpers/scripts/run_script_view`` RPC
  for Ushuaia and Alpha protocols. The argument had no effect until
  now, it now controls the value returned by the ``SENDER``
  instruction in the called view. (MR :gl:`!22791`)

- Fixed a node crash on a VDF revelation whose result or proof has a zero
  ``a`` coefficient. The VDF library divided by zero while decoding such a
  form, which killed the node process. The protocol environment now rejects
  these forms before decoding them, as it does for any form it cannot
  decode, for all protocols. Valid VDF revelations are not affected.

- **Breaking change** The ``POST
  chains/<chain>/blocks/<block>/helpers/scripts/run_script_view`` and ``POST
  chains/<chain>/blocks/<block>/helpers/scripts/run_view`` RPCs of protocol
  U026 now cap the gas of a view simulation at the per-operation hard gas
  limit. The ``unlimited_gas`` flag and an explicit ``gas`` value can no longer
  raise the gas above that limit. This bounds the resources that a single
  simulation can use. A view that needs more gas than one operation can use
  now fails with a gas-exhaustion error, also with ``--unlimited-gas`` or a
  large ``--gas``.

- Fixed a crash when parsing malformed ``zk_rollup_origination`` and
  ``zk_rollup_update`` operations: an oversized length prefix in their Plonk
  proofs or public parameters could raise ``Out_of_memory`` while the operation
  was decoded. Such operations are now rejected as unparsable.

Client
------

- Added an ``--unlimited-gas`` switch to the ``typecheck script`` and
  ``typecheck data`` commands of ``octez-client``. Typechecking is then
  performed with unaccounted gas, which produces more detailed error messages.

- Added the BLS48-581 signature scheme (``tz7`` addresses, ``B8pk`` public
  keys, ``B8sk`` secret keys, ``B8esk`` encrypted secret keys, ``B8sig``
  signatures): ``octez-client gen keys <alias> -s bls48``. Protocol Alpha
  does not accept these keys yet: they are behind feature flags
  (``tz7_account_enable``, ``tz7_consensus_key_enable``) which are unset.

Signer
------

- Fixed remote signing with tz5 (ML-DSA-44) keys over the TCP and Unix
  socket signers: the client failed to encode the request with
  ``Data_encoding.Write_error(No case matched)``. (MR :gl:`!22917`)

- Fixed a signer started with ``--require-authentication`` answering
  ``bls_prove_possession`` requests to anyone able to reach it:
  authorization was checked on signing requests only, so an
  unauthenticated caller could obtain a proof of possession over a
  public key of its choosing (via ``--override-public-key``). These
  requests now carry an authentication signature, bound to the request
  kind and the overridden public key. (MR :gl:`!22920`)

- Added the ``bls48_prove_possession`` request (HTTP service
  ``/bls48_prove_possession/<pkh>``, socket request tag 9): the proof of
  possession of a BLS48-581 (``tz7``) key, over its public key. It is
  answered by a signer started with ``--allow-to-prove-possession``, and
  authenticated as the other requests by a signer started with
  ``--require-authentication``. A signer of an earlier version answers it
  with a missing service (HTTP) or a closed connection (socket).

Baker
-----

- Made the baker stricter about late attestations for reproposals: an
  attestation for a reproposed payload whose signature completes after its
  round ended is now injected only if the baker is locked on that payload at
  that round.

- The baker now injects a preattestation only if it matches its latest
  proposal, as it already did for attestations.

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

- Octez release Docker images now carry a SLSA provenance attestation
  (``--provenance=mode=max``) and a CycloneDX/SPDX SBOM
  (``--sbom=true``) emitted by BuildKit. The provenance records the
  build inputs (source revision, build args, layer digests, builder
  version); the SBOM enumerates the packages installed in the image.
  Both are attached as OCI referrers preserved across multi-arch
  merges and release promotions. See
  ``docs/introduction/cosign-verify.rst`` for how to inspect them.
  (MR :gl:`!22018`)

Packaging
---------

Smart Rollup node
-----------------

- The Octez suite no longer ships ``octez-smart-rollup-node``. The node is now
  released on its own, from a dated tag ``octez-smart-rollup-node-vYYYYMMDD``,
  and listed at https://octez.tezos.com/releases/octez-smart-rollup-node/. Its
  changes are listed in :doc:`/releases/smart_rollup_node_changelog`. Install
  it with octez-manager, the standalone static binaries, or the
  ``tezos/tezos-bare:octez-smart-rollup-node-latest`` Docker image. A
  docker-compose file that runs it next to an Octez node is available at
  :src:`scripts/docker/smart-rollup-node.yml`.

Smart Rollup WASM Debugger
--------------------------

Data Availability Layer (DAL)
-----------------------------

DAL node
~~~~~~~~

- The RPC server now rejects with HTTP 413 requests whose body exceeds the cap
  set by the new ``--rpc-max-request-body`` option (in bytes, 16 MiB by
  default).

- Decoupled the storage lifetimes of slot payloads and shards. Shards are now
  always retained for a single, profile-independent period (about 150 levels);
  slot payloads of slot indices in the node's operator profile are retained
  according to ``--history-mode``, which defaults to the new ``archive`` mode
  (keep slot payloads indefinitely). The previous ``--history-mode full`` value
  remains accepted as a synonym for ``archive``, and the configuration file is
  migrated to version 3. (MR :gl:`!21939`)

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

- Fixed two leaks in the atomic file writer shared by the node, the client and
  the DAL node: when the write it wraps failed or was cancelled, the temporary
  ``.tmp`` file was left behind in the destination directory and the file
  descriptor it had opened was never closed.

- The recommended Rust version was bumped from 1.88.0 to 1.94.0.

- Teztale archiver: ``--backup-dir`` now backs up **every** failed POST,
  including ``/rights`` and ``/dal_shards`` which were previously dropped
  silently. Each failed POST is stored verbatim (path + body) as one record, so
  no data is lost when the server is unreachable.

- Teztale archiver: added a ``--send-timeout`` option (default 30s) bounding
  each POST to the teztale-server, and capped the number of concurrent
  in-flight POSTs. A stalled server now makes individual POSTs time out and be
  reported as failures (the usual failure path) instead of leaving the archiver
  hung indefinitely with leaked connections.

- Teztale archiver: added ``--replay-backups`` (requires ``--backup-dir``). When
  set, the archiver periodically re-sends the backed-up POSTs and deletes each
  one once the server accepts it, so the local backup is drained instead of
  growing without bound after an outage.
