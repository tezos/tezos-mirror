Version 26.0
============

Changes
-------

Octez v26.0 comes configured with a user-activated upgrade (UAU)
to switch to new protocol Ushuaia2 (``PtUSHuai``),
which contains a number of security fixes.

Octez v26.0 also:

- no longer ships Octez binary packages (see :ref:`the section below <octez_packages_v26>`);
- no longer ships the smart rollup node, now released on its own;
- serves node metrics only on the dedicated metrics server
  (``--metrics-addr``), no longer on the RPC listener;
- freezes the Tallinn protocol, removing its baker and accuser;
- hardens the RPC servers, the signer, the baker and the DAL node.

An overview of breaking changes introduced in Octez v26 can be found
:ref:`here <v26_breaking_changes>`. See the changelog below for the full
list of changes.

Minimal hardware specifications
--------------------------------

Our benchmarks suggest the following *minimal* specs for Octez node and baker operators:

- 3 CPU cores: 2 needed by the node and 1 needed by the baker (arm64 or amd64/x86-64)
- 8GB of RAM + 8GB of swap (or 16GB of RAM)
- 100GB SSD storage (or similar I/O performance)
- A low-latency reliable internet connection

This configuration has been tested for running an Octez node in :doc:`rolling history mode <../user/history_modes>`.
Other more specific uses may need adequate configurations.
For instance:

- running a node in full or archive mode requires extra storage space;
- bakers participating to the DAL should consult :ref:`The DAL node requirements <dal_node_specs>`.

Update Instructions
-------------------

This section contains update instructions specialized for the current release, handling only a few installation types that are most common or that require special handling for this version.
For full instructions on updating your Octez suite for any types of installation, refer to :doc:`../introduction/howtoget`.

.. _octez_packages_v26:

Ubuntu, Debian and Homebrew packages
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Octez v26 no longer ships with Ubuntu, Debian and Homebrew packages.
Consult the following pages for alternatives packages on these platforms:

- :doc:`../introduction/tzinit-packages`
- :doc:`../introduction/tzinit-homebrew`

From sources
~~~~~~~~~~~~

.. code-block:: shell

  git fetch
  git checkout octez-v26.0
  make clean
  opam switch remove . # To be used if the next step fails
  make build-deps
  eval $(opam env)
  make

If you are using Docker instead, use the ``octez-v26.0`` Docker images of Octez.

Changelog
---------

- `Version 26.0 <../CHANGES.html#version-26-0>`_
