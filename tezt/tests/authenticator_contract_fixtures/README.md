# Stateful accounts — regression fixtures

Each fixture is diffed against live state by a Tezt scenario in
`tezt/tests/authenticator_contract.ml`; updating a fixture requires
the same MR to update the test source it pins.

| File | Pins | Test |
|---|---|---|
| `reg_protocol_error_ids.json` | The sorted set of source-level error ids of stateful accounts (the `authenticator.*` and `authenticator_contract.*` namespaces, and a few cross-cutting ids). Catches accidental adds/removes/renames. | `test_protocol_error_ids_pin` |

The keyring of stateful accounts is a native contract
(`Script_native.Keyring_contract` in `src/proto_027_PsVienna/lib_protocol`).
