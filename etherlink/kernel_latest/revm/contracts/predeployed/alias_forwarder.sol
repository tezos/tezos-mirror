// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

pragma solidity ^0.8.24;

/// @title AliasForwarder
/// @notice Contract deployed at alias addresses to forward tez to native Tezos addresses
/// @dev This contract is deployed as a precompile and alias addresses use EIP-7702
///      delegation to point to it. Each alias stores its native address in storage.
///      It is only ever entered through that delegation, so `address(this)` and
///      storage slots resolve to the alias account. It must not be reached via
///      DELEGATECALL from an arbitrary contract: receive() and fallback() read
///      `address(this).balance` and slot 0, which under a foreign delegatecall
///      would resolve to the caller's balance and storage instead of the
///      alias's.
contract AliasForwarder {
    /// @notice The RuntimeGateway precompile address for cross-runtime transfers
    address constant RUNTIME_GATEWAY = 0xfF00000000000000000000000000000000000007;

    /// @notice The TezosX internal caller address (only this address can call init)
    address constant TEZOSX_CALLER = 0x7e20580000000000000000000000000000000001;

    /// @notice Precompile address for Tezos signature verification
    address constant VERIFY_TEZOS_SIG = 0xfF0000000000000000000000000000000000000a;

    /// @notice One mutez expressed in wei (10^12), the smallest amount the
    ///         Tezos runtime can represent.
    uint256 constant ONE_MUTEZ_IN_WEI = 10 ** 12;

    /// @notice The native Tezos address this alias forwards to (stored at slot 0)
    string public nativeAddress;

    /// @notice Whether the alias has been initialized
    bool public initialized;

    /// @notice The native public key of the Tezos account (raw bytes from storage)
    bytes public nativePublicKey;

    /// @notice Emitted when funds are forwarded to the native address
    event Forwarded(string indexed nativeAddress, uint256 amount);

    /// @notice Emitted when the alias is initialized
    event Initialized(string nativeAddress, bytes nativePublicKey, uint256 residentBalance);

    error AlreadyInitialized();
    error NotAuthorized();
    error TransferFailed();

    /// @dev HTTP header shape of the RuntimeGateway's generic `call`
    ///      entrypoint; encodes as `(string,string)`.
    struct Header {
        string name;
        string value;
    }

    /// @notice Initialize the alias with its native address and public key
    /// @dev Can only be called once by the TezosX internal address
    /// @param _nativeAddress The Tezos address (e.g., "tz1...") to forward funds to
    /// @param _nativePublicKey Binary-encoded public key of the Tezos source account
    function init_tezosx_alias(string calldata _nativeAddress, bytes calldata _nativePublicKey) external payable {
        if (initialized) {
            revert AlreadyInitialized();
        }
        if (msg.sender != TEZOSX_CALLER) {
            revert NotAuthorized();
        }

        nativeAddress = _nativeAddress;
        nativePublicKey = _nativePublicKey;
        initialized = true;

        // Materialization only writes system state: no value moves and no
        // gateway call happens here, regardless of any balance sent to this
        // address before the alias existed. That balance stays resident on
        // the alias and is swept on the next incoming interaction.
        uint256 balance = address(this).balance;

        emit Initialized(_nativeAddress, _nativePublicKey, balance);
    }

    /// @notice EIP-1271 signature validation
    /// @dev Once the native tz account has a keyring, its view
    ///      `authenticate_manager` decides alone: `nativePublicKey` may be a
    ///      key that the account removed. It is only used when the account
    ///      answers that it has no keyring.
    ///
    ///      Per Tezos signing conventions, both checks internally
    ///      Blake2b-hash the supplied input before running the curve
    ///      verification. Signers must therefore produce the signature
    ///      over `blake2b(hash)`, not over `hash` directly. This differs
    ///      from standard EIP-1271 callers that assume the caller-supplied
    ///      hash is signed as-is.
    ///
    ///      With a keyring, a signature has several valid forms: a contract
    ///      must not identify a use by the bytes of the signature.
    /// @param hash The hash that was signed. Note this value is
    ///             Blake2b-hashed again by the check, so the
    ///             signature must cover `blake2b(hash)`.
    /// @param signature The Tezos signature bytes, in the envelope of
    ///                  `authenticate_manager` once the account has a keyring
    /// @return magicValue 0x1626ba7e if valid, 0xffffffff otherwise
    function isValidSignature(bytes32 hash, bytes calldata signature) external view returns (bytes4) {
        // TODO: https://linear.app/tezos/issue/ENG-1849
        // Accept a single form of each signature with a keyring.
        bool valid;
        bool hasKeyring;
        // Only a tz account has a keyring. A KT1 could define any view of
        // this name.
        if (_isImplicit(nativeAddress)) {
            (valid, hasKeyring) = _authenticateManager(hash, signature);
        }
        if (!hasKeyring) {
            valid = _verifyWithNativePublicKey(hash, signature);
        }
        return valid ? bytes4(0x1626ba7e) : bytes4(0xffffffff);
    }

    /// @notice Whether `account` is a tz address, rather than a KT1
    function _isImplicit(string memory account) internal pure returns (bool) {
        return bytes(account).length > 0 && bytes(account)[0] == "t";
    }

    /// @notice Check `signature` with the keyring of the native account
    /// @dev `hasKeyring` is false only on the exact answer of an account
    ///      without keyring. Any other failure, such as a lack of gas, counts
    ///      as a refusal by the keyring: falling back to `nativePublicKey`
    ///      would give back its authority to a removed key.
    function _authenticateManager(bytes32 hash, bytes calldata signature)
        internal
        view
        returns (bool valid, bool hasKeyring)
    {
        // The Micheline of `Pair hash signature`.
        bytes memory input = abi.encodePacked(
            hex"07070a00000020",
            hash,
            hex"0a",
            uint32(signature.length),
            signature
        );
        bytes memory answer;
        (valid, answer) = RUNTIME_GATEWAY.staticcall(
            abi.encodeWithSignature(
                "callMichelsonView(string,string,bytes)",
                nativeAddress,
                "authenticate_manager",
                input
            )
        );
        hasKeyring = valid || keccak256(answer) != keccak256(
            abi.encodePacked(
                "Cross-runtime call failed with status 404 Not Found: ",
                "view \"authenticate_manager\" not found on account ",
                nativeAddress
            )
        );
    }

    /// @notice Check `signature` with the public key recorded at the
    ///         materialization of the alias
    function _verifyWithNativePublicKey(bytes32 hash, bytes calldata signature)
        internal
        view
        returns (bool)
    {
        (bool ok, bytes memory result) = VERIFY_TEZOS_SIG.staticcall(
            abi.encodeWithSignature(
                "verifyTezosSignature(bytes,bytes32,bytes)",
                nativePublicKey,
                hash,
                signature
            )
        );
        return ok && result.length >= 32 && abi.decode(result, (bool));
    }

    /// @notice Receive function to accept plain tez transfers
    /// @dev Sweeps the alias's full balance (not just msg.value), so a
    ///      zero-value call is a free, permissionless sweep trigger for any
    ///      residue left resident from before materialization or from a
    ///      prior sub-mutez transfer.
    receive() external payable {
        _forwardBalance();
    }

    /// @notice Fallback function to accept any calls with tez
    /// @dev Same full-balance sweep as receive(), see above.
    fallback() external payable {
        _forwardBalance();
    }

    /// @notice Internal function to forward the alias's full balance
    ///         (read directly, `msg.value` included) to the native address
    /// @dev Amounts below one mutez are left resident instead of being
    ///      forwarded: they would truncate to 0 mutez at the gateway, and a
    ///      0-mutez transfer is not harmless there. The Michelson runtime
    ///      rejects a 0-mutez transfer to an implicit account, and for an
    ///      originated account it would still run `%default` with
    ///      AMOUNT = 0.
    ///      Above the gate, the full amount is forwarded as-is, including
    ///      any sub-mutez remainder: the gateway floors the wei value to
    ///      mutez on conversion, and the truncated remainder is burned
    ///      there rather than kept resident, so the alias ends at exactly
    ///      zero after a successful forward. This is asymmetric with the
    ///      below-gate case, where the whole amount stays resident instead:
    ///      forwarding only the whole-mutez part and leaving the sub-mutez
    ///      remainder resident was considered and rejected, in favor of the
    ///      simpler all-or-nothing rule that matches the gateway's existing
    ///      conversion semantics elsewhere.
    function _forwardBalance() internal {
        uint256 amount = address(this).balance;
        if (amount < ONE_MUTEZ_IN_WEI) {
            return;
        }

        // Call the RuntimeGateway to transfer to the native Tezos address:
        // a POST to the bare address with an empty body through the
        // generic `call` entrypoint.
        (bool success, ) = RUNTIME_GATEWAY.call{value: amount}(
            abi.encodeWithSignature(
                "call(string,(string,string)[],bytes,uint8)",
                string.concat("http://tezos/", nativeAddress),
                new Header[](0),
                bytes(""),
                uint8(1)
            )
        );

        if (!success) {
            revert TransferFailed();
        }

        emit Forwarded(nativeAddress, amount);
    }
}
