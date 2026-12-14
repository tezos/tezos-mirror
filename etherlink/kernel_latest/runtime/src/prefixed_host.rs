// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! [`PrefixedHost`]: a host whose keyspace loads are put under a prefix.
//!
//! A [`RuntimeKeyspaces`](crate::runtime_keyspaces::RuntimeKeyspaces) holds
//! one with its own prefix. Without a prefix, it loads the keyspaces
//! unchanged. It forwards no access to the durable storage.

use std::fmt::Display;

use tezos_smart_rollup_core::PREIMAGE_HASH_SIZE;
use tezos_smart_rollup_host::{
    dal_parameters::RollupDalParameters, input::Message, metadata::RollupMetadata,
    path::OwnedPath, reveal::HostReveal, runtime::RuntimeError, wasm::WasmHost,
};
use tezos_smart_rollup_keyspace::{KeySpaceLoader, KeySpaceLoaderError, Name};

use crate::extensions::WithGas;

/// A host whose keyspace loads are under `prefix`, or unchanged if it is
/// `None`.
pub struct PrefixedHost<H> {
    pub(crate) host: H,
    pub(crate) prefix: Option<OwnedPath>,
}

impl<Host> PrefixedHost<&mut Host> {
    /// The wrapped host, if the prefix is `None`: accesses through it are
    /// then the same as through `self`.
    pub fn unprefixed_mut(&mut self) -> Option<&mut Host> {
        match self.prefix {
            None => Some(&mut *self.host),
            Some(_) => None,
        }
    }
}

/// The keyspace name `name` under `prefix`.
///
/// Errors with [`KeySpaceLoaderError::InvalidName`] if it exceeds the name
/// size limit.
pub(crate) fn prefixed_name(
    prefix: &impl Display,
    name: &Name,
) -> Result<Name, KeySpaceLoaderError> {
    Ok(Name::try_from(format!("{prefix}{name}"))?)
}

/// Loads the keyspace `name` under the prefix, if any.
impl<Host: KeySpaceLoader> KeySpaceLoader for PrefixedHost<&mut Host> {
    type KeySpace = Host::KeySpace;

    fn load_or_create(
        &mut self,
        name: Name,
    ) -> Result<Self::KeySpace, KeySpaceLoaderError> {
        match &self.prefix {
            None => self.host.load_or_create(name),
            Some(prefix) => self.host.load_or_create(prefixed_name(prefix, &name)?),
        }
    }
}

impl<Host: WithGas> WithGas for PrefixedHost<&mut Host> {
    fn add_execution_gas(&mut self, gas: u64) {
        self.host.add_execution_gas(gas)
    }

    fn executed_gas(&self) -> u64 {
        self.host.executed_gas()
    }
}

/// Forwards to the wrapped host: none of these accesses durable storage.
///
/// Needed by the simulation, which reads its inbox through
/// [`RuntimeKeyspaces::host_mut`](crate::runtime_keyspaces::RuntimeKeyspaces::host_mut).
impl<Host: WasmHost> WasmHost for PrefixedHost<&mut Host> {
    fn write_output(&mut self, from: &[u8]) -> Result<(), RuntimeError> {
        self.host.write_output(from)
    }

    fn read_input(&mut self) -> Result<Option<Message>, RuntimeError> {
        self.host.read_input()
    }

    fn mark_for_reboot(&mut self) -> Result<(), RuntimeError> {
        self.host.mark_for_reboot()
    }

    fn clear_reboot_mark(&mut self) -> Result<(), RuntimeError> {
        self.host.clear_reboot_mark()
    }

    fn last_run_aborted(&self) -> Result<bool, RuntimeError> {
        self.host.last_run_aborted()
    }

    fn upgrade_failed(&self) -> Result<bool, RuntimeError> {
        self.host.upgrade_failed()
    }

    fn restart_forced(&self) -> Result<bool, RuntimeError> {
        self.host.restart_forced()
    }

    fn reboot_left(&self) -> Result<u32, RuntimeError> {
        self.host.reboot_left()
    }

    fn runtime_version(&self) -> Result<String, RuntimeError> {
        self.host.runtime_version()
    }
}

/// Forwards to the wrapped host: a reveal does not access durable storage.
///
/// Needed by the kernel upgrade, which reveals the new kernel through the
/// live [`RuntimeKeyspaces::host_mut`](crate::runtime_keyspaces::RuntimeKeyspaces::host_mut).
impl<Host: HostReveal> HostReveal for PrefixedHost<&mut Host> {
    fn reveal_metadata(&self) -> RollupMetadata {
        self.host.reveal_metadata()
    }

    fn reveal_preimage(
        &self,
        hash: &[u8; PREIMAGE_HASH_SIZE],
        destination: &mut [u8],
    ) -> Result<usize, RuntimeError> {
        self.host.reveal_preimage(hash, destination)
    }

    fn reveal_dal_parameters(&self) -> RollupDalParameters {
        self.host.reveal_dal_parameters()
    }

    fn reveal_dal_page(
        &self,
        published_level: i32,
        slot_index: u8,
        page_index: i16,
        destination: &mut [u8],
    ) -> Result<usize, RuntimeError> {
        self.host
            .reveal_dal_page(published_level, slot_index, page_index, destination)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::MockKernelHost;
    use crate::runtime_keyspaces::TMP_PATH;
    use tezos_smart_rollup_keyspace::{KeySpace, NameError, MAX_KEYSPACE_NAME_SIZE};

    #[test]
    fn load_or_create_rejects_a_name_the_prefix_overflows() {
        let mut host = MockKernelHost::default();
        // The longest name the loader takes on its own.
        let name = Name::try_from(format!("/{}", "a".repeat(MAX_KEYSPACE_NAME_SIZE - 1)))
            .unwrap();
        let mut prefixed = PrefixedHost {
            host: &mut host,
            prefix: Some(OwnedPath::from(TMP_PATH)),
        };
        assert!(matches!(
            prefixed.load_or_create(name.clone()),
            Err(KeySpaceLoaderError::InvalidName(NameError::NameTooLong))
        ));
        prefixed.prefix = None;
        assert_eq!(prefixed.load_or_create(name.clone()).unwrap().name(), &name);
    }
}
