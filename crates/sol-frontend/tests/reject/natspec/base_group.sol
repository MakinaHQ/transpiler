// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

interface IV {
    function deposit(uint256 amount) external;
}

/// @custom:group 1
/// @custom:protocol p
abstract contract Base {
    IV internal constant V = IV(address(0x1234));

    /// @custom:management
    /// @custom:affected none
    function deposit(uint256 amount) external {
        V.deposit(amount);
    }
}

/// @custom:id 7
/// @custom:label A
contract P is Base {}
