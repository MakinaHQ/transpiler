// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

interface IV {
    function pair() external view returns (uint256, uint256);
}

/// @custom:id 7
/// @custom:group 1
/// @custom:label A
/// @custom:protocol p
contract P {
    IV internal constant V = IV(address(0x1234));

    /// @custom:accounting
    /// @custom:affected none
    function account() external view returns (uint256, uint256) {
        return V.pair();
    }
}
