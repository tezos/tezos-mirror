// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

pragma solidity ^0.8.20;

/// @notice Burns gas on storage writes that it then clears, so that the
/// transaction earns the largest refund the protocol allows.
contract StorageRefunder {
    function burn(uint256 slots) external {
        for (uint256 i = 0; i < slots; ) {
            assembly {
                sstore(i, 1)
                // The call keeps the compiler from dropping the first write.
                pop(staticcall(0, 0, 0, 0, 0, 0))
                sstore(i, 0)
            }
            unchecked {
                ++i;
            }
        }
    }
}
