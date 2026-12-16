// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

interface IV {
    function deposit(uint256 amount) external;
}

/// @custom:id 7
/// @custom:group 1
/// @custom:label A
/// @custom:protocol p
contract P {
    IV internal constant V = IV(address(0x1234));

    /// @custom:management
    /// @custom:affected none
    /// @custom:slot amount amount(V)
    /// @custom:slot amount relative
    function deposit(uint256 amount) external {
        V.deposit(amount);
    }
}
