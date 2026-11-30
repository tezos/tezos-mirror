// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

pragma solidity ^0.8.20;

/// @notice Created funded, it selfdestructs to itself within its own
/// creation transaction.
contract SelfdestructingChild {
    constructor() payable {
        selfdestruct(payable(address(this)));
    }
}

/// @notice Creates a `SelfdestructingChild` carrying the call value and
/// records its address.
contract SelfdestructToSelfInCreation {
    address public child;

    function run() external payable {
        child = address(new SelfdestructingChild{value: msg.value}());
    }

    /// @notice Creates a `SelfdestructingChild` carrying the call value,
    /// then reverts.
    function runAndRevert() external payable {
        new SelfdestructingChild{value: msg.value}();
        revert("reverted");
    }

    /// @notice Address of the first contract this contract creates.
    function firstChild() external view returns (address) {
        return address(uint160(uint256(keccak256(
            abi.encodePacked(bytes1(0xd6), bytes1(0x94), address(this), bytes1(0x01))
        ))));
    }
}
