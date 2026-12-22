# SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
# SPDX-FileCopyrightText: 2023 TriliTech <contact@trili.tech>
# SPDX-FileCopyrightText: 2023-2025 Functori <contact@functori.com>
#
# SPDX-License-Identifier: MIT

.PHONY: all
all: build test check

# Members that target wasm32: all of them but evm-evaluation and
# revm-evaluation, isolated components of the EVM workspace, and mir, a
# host-only crate (native binaries and BLS). Shared by 'build' and 'check'.
WASM_MEMBERS := --workspace --exclude evm-evaluation --exclude revm-evaluation --exclude mir

.PHONY: build
build:
ifdef EVM_KERNEL_FEATURES
	$(eval FEATURES := --features ${EVM_KERNEL_FEATURES})
endif
ifdef EXCLUDE_MEMBER
	$(eval EXCLUDE := --workspace --exclude ${EXCLUDE_MEMBER})
else
	$(eval EXCLUDE := ${WASM_MEMBERS})
endif
ifndef EVM_KERNEL_SKIP_BYTECODE
	@make -C revm/contracts/predeployed bytecode
endif
	@cargo build --target wasm32-unknown-unknown --release ${EXCLUDE} ${FEATURES}

.PHONY: build-debug
build-debug:
ifdef EVM_KERNEL_FEATURES
	$(eval FEATURES := --features ${EVM_KERNEL_FEATURES})
endif
ifdef EXCLUDE_MEMBER
	$(eval EXCLUDE := --workspace --exclude ${EXCLUDE_MEMBER})
else
# By default evm-evaluation is excluded as it's an isolated component
# of the EVM workspace, and mir as it is a host-only crate (native
# binaries and BLS) that does not target wasm32.
	$(eval EXCLUDE := --workspace --exclude evm-evaluation --exclude mir)
endif
	@cargo build --profile release-with-debug --target wasm32-unknown-unknown ${EXCLUDE} ${FEATURES}

.PHONY: build-evm-evaluation
build-evm-evaluation:
ifdef EVM_EVALUATION_FEATURES
	@cargo build --features ${EVM_EVALUATION_FEATURES} --release --package evm-evaluation
else
	@cargo build --release --package evm-evaluation
endif

.PHONY: build-revm-evaluation
build-revm-evaluation:
ifdef EVM_EVALUATION_FEATURES
	@cargo build --features ${EVM_EVALUATION_FEATURES} --release --package revm-evaluation
else
	@cargo build --release --package revm-evaluation
endif

.PHONY: build-revm
build-revm:
	@cargo build --target wasm32-unknown-unknown --package revm-etherlink

.PHONY: build-deps
build-deps:
	# 'rustup show' will install the toolchain in addition to showing
	# toolchain information.
	@rustup show active-toolchain 2> /dev/null
	@rustup target add wasm32-unknown-unknown

.PHONY: build-dev-deps
build-dev-deps: build-deps
	@rustup component add rustfmt clippy

.PHONY: test
test:
# Setting RUST_MIN_STACK is needed otherwise some tests will panic by reaching
# Rust's max stack size.
# mir runs alone: its default features enable BLS in the SDK, which the other
# members must get only from their own 'bls' feature. For the same reason, a
# plain 'cargo check' of the workspace, as rust-analyzer runs it, fails without
# '--features tezos-execution-latest/bls'.
	@RUST_MIN_STACK=104857600 RUST_TEST_THREADS=1 cargo test --workspace --exclude mir --features testing ${TESTNAME}
	@RUST_MIN_STACK=104857600 RUST_TEST_THREADS=1 cargo test -p mir ${TESTNAME}
	@cargo test -p tezos-evm-runtime-latest --no-default-features --lib ${TESTNAME}
# No crate of the workspace enables the 'bls' feature of this one: the first
# run above skips its BLS tests.
	@RUST_MIN_STACK=104857600 cargo test -p tezos-execution-latest --features bls --lib ${TESTNAME}

.PHONY: check
check:
	@cargo update --workspace --locked
	@cargo clippy --workspace --exclude mir --all-targets --features testing -- --deny warnings
	@cargo clippy -p mir --all-targets -- --deny warnings
# Clippy sees one target at a time, so the wasm32-only entry points are cfg'd
# out of the host run above. Lint them too.
#
# This cannot be folded into the run above by passing it a second --target:
# cargo applies the other flags to every target at once, and 'testing' pulls
# proptest, whose own dependencies (getrandom, wait-timeout) have no wasm32
# implementation. Hence one clippy per set of flags.
	@cargo clippy --target wasm32-unknown-unknown ${WASM_MEMBERS} -- --deny warnings
# The runs above enable the default 'irmin-compat' feature of the runtime,
# which cfg's out its code for NDS. Lint that code too.
	@cargo clippy -p tezos-evm-runtime-latest --no-default-features --all-targets -- --deny warnings

.PHONY: check-all
check-all: check
	@cargo fmt --check

.PHONY: clean
clean:
	@cargo clean
