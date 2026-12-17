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

This page lists the changes brought by protocol Alpha with respect
to V027 (see :ref:`naming_convention`).
For the list of changes brought by V027 with respect to Ushuaia2, see :doc:`./027_v027`.

.. Once the announcement blog post is published, add:
   For a higher-level overview of the most salient new features see the
   `announcement blog <URL of the post>`__.

An overview of breaking changes and deprecations introduced in
protocol Alpha can be found :ref:`here <alpha_breaking_changes>`. These
changes are also listed below in their respective topical section,
tagged with **Breaking change** or **Deprecation**.

The code can be found in directory :src:`src/proto_alpha` of the ``master``
branch of Octez.

Environment Version
-------------------

Smart Rollups
-------------

Data Availability Layer
-----------------------

Adaptive Issuance
-----------------

Michelson
---------

Gas changes
-----------

RPC Changes
-----------

Operations
----------

Operation receipts
------------------

Errors
------

Protocol parameters
-------------------

Feature flags
^^^^^^^^^^^^^

Bug Fixes
---------

Minor Changes
-------------

Internal
--------
