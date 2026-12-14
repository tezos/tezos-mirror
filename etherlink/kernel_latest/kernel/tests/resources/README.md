# Kernel test ressources

## debug_kernel.wasm

The kernel `debug_kernel.wasm` contains the code to a simple debug kernel that says hello. It's a useful ressource that can be used to test a kernel upgrade with the `wasm-debugger` for instance.

To generate it you will need to look at the code of the test `should_run_debug_kernel` that can be found at `src/lib_scoru_wasm/test/test_wasm_pvm.ml`.

It contains a small kernel in WAT:

```
(module
 (import "smart_rollup_core" "write_debug"
         (func $write_debug (param i32 i32)))
 ;; Durable keys
 (data (i32.const 100) "hello")
 (memory 1)
 (export "mem" (memory 0))
 (func (export "kernel_run")
       (local $hello_address i32)
       (local $hello_length i32)

       (local.set $hello_address (i32.const 100))
       (local.set $hello_length (i32.const 5))

       (call $write_debug (local.get $hello_address) (local.get $hello_length))
       (nop)
       )
 )
```

To convert it to a WASM file, use `wat2wasm`:

```
> wat2wasm debug_kernel.wat -o debug_kernel.wasm
```

To generate the associated preimages hashes:

```
> smart-rollup-installer get-reveal-installer --output debug_kernel_installer.wasm --upgrade-to debug_kernel.wasm --preimages-dir preimages
```

## failed_migration.wasm

The kernel `failed_migration.wasm` contains the code of a kernel that:
1. Bumps the storage version to trigger a migration.
2. Fails during the migration step
This triggers a fallback mechanism to the kernel before the upgrade.

Because the `STORAGE_VERSION` is hardcoded in `failed_migration.wasm`, this blob
needs to be updated everytime we bump the `STORAGE_VERSION` to trigger the migration.

Example:
- Bump the storage version:
```
diff --git a/etherlink/kernel_latest/kernel/src/storage.rs b/etherlink/kernel_latest/kernel/src/storage.rs
index 81eb488168..f8c555abbd 100644
--- a/etherlink/kernel_latest/kernel/src/storage.rs
+++ b/etherlink/kernel_latest/kernel/src/storage.rs
@@ -47,6 +47,7 @@ pub enum StorageVersion {
     V14,
     V15,
     V16,
+    V17,
 }

 impl From<StorageVersion> for u64 {
@@ -61,7 +62,7 @@ impl StorageVersion {
     }
 }

-pub const STORAGE_VERSION: StorageVersion = StorageVersion::V16;
+pub const STORAGE_VERSION: StorageVersion = StorageVersion::V17;

 pub const PRIVATE_FLAG_PATH: RefPath = RefPath::assert_from(b"/evm/remove_whitelist");
```
- Fail during the migration:
```
diff --git a/etherlink/kernel_latest/kernel/src/migration.rs b/etherlink/kernel_latest/kernel/src/migration.rs
index 2359d71249..b6829cc2dc 100644
--- a/etherlink/kernel_latest/kernel/src/migration.rs
+++ b/etherlink/kernel_latest/kernel/src/migration.rs
@@ -82,6 +82,9 @@ fn migrate_to<Host: Runtime>(
             // for tracing.
             Ok(MigrationStatus::Done)
         }
+        StorageVersion::V17 => {
+            anyhow::bail!("FAILED_MIGRATION")
+        }
     }
 }
```
- Compile the kernel and moves it to `failed_migration.wasm`:
```
$ make -f etherlink.mk evm_kernel.wasm
$ cp evm_kernel.wasm etherlink/kernel_latest/kernel/tests/resources/failed_migration.wasm
```
- Commit the modified `failed_migration.wasm` and restore other changes:
```
$ git add etherlink/kernel_latest/kernel/tests/resources/failed_migration.wasm
$ git commit -m "Bump failed_migration"
$ git restore etherlink
```

## `sink_kernel.wasm`

This kernel is used to demonstrate what would happen if the node is not able to
read blocks produced by the kernel. We instrument the latest kernel to drop the
next blueprint before it starts processing it. The resulting block is not
produced, which is indistinguishable from not being able to read the result
(e.g., because the kernel writes it somewhere else).

The patch to apply is quite simple.

```patch
diff --git a/etherlink/kernel_latest/kernel/src/block.rs b/etherlink/kernel_latest/kernel/src/block.rs
index fe802ad6f3..63a88dabb2 100644
--- a/etherlink/kernel_latest/kernel/src/block.rs
+++ b/etherlink/kernel_latest/kernel/src/block.rs
@@ -534,6 +534,7 @@ where
     let coinbase = sequencer_pool_address.unwrap_or_default();

     let next = read_next_blueprint_info_or_genesis(bk.common_world_state())?;
+    delete_blueprint(bk.base_mut(), next.number)?;

     let registry = chain_config.init_registry();

```

Then, similarly to `failed_migration.wasm`

```bash
make -f etherlink.mk evm_kernel.wasm
cp evm_kernel.wasm etherlink/kernel_latest/kernel/tests/resources/sink_kernel.wasm
```

## `diverging_kernel.wasm`

This kernel produces valid blocks that differ from those of the latest
kernel: it is the latest kernel with an extra data field in each EVM block,
and a state root with its bits flipped, so every block hash differs. The
shadow kernel tests use it to check that an observer reports the blocks on
which its shadow kernel diverges, and that the state roots are compared only
on demand.

A kernel fails on a storage version newer than its own. So, like
`failed_migration.wasm`, this kernel must be built again each time the
storage version is bumped.

The patch to apply is the following.

```patch
diff --git a/etherlink/kernel_latest/ethereum/src/block.rs b/etherlink/kernel_latest/ethereum/src/block.rs
@@ impl EthBlock {
         base_fee_per_gas: U256,
     ) -> Self {
+        let state_root: OwnedHash = state_root.iter().map(|b| !b).collect();
         let hash = Self::hash(
             parent_hash,
@@ impl EthBlock {
             gas_used,
             timestamp,
-            &None,
+            &Some(b"diverging".to_vec()),
         );
         EthBlock {
@@ impl EthBlock {
             gas_limit: block_constants.gas_limit,
-            extra_data: None,
+            extra_data: Some(b"diverging".to_vec()),
             miner: Some(block_constants.coinbase),
```

Then, similarly to `failed_migration.wasm`

```bash
make -f etherlink.mk evm_kernel.wasm
cp evm_kernel.wasm etherlink/kernel_latest/kernel/tests/resources/diverging_kernel.wasm
```

## ghostnet_evm_kernel.wasm

The kernel `ghostnet_evm_kernel.wasm` is a compiled version of the latest
released kernel described in [CHANGES_KERNEL.md](../../../../CHANGES_KERNEL.md).
It is used for migration tests with the current kernel.

It can be reproduced easily with (from the root of the repository):
```
make -f kernels.ml evm_kernel.wasm
cp evm_kernel.wasm etherlink/kernel_latest/kernel/tests/resources/ghostnet_evm_kernel.wasm
```
