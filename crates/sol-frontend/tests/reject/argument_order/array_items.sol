// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

struct S {
    uint256 a;
    uint256 b;
}

interface IV {
    function one() external view returns (uint256);
    function two() external view returns (uint256);
    function takeS(S calldata s) external;
    function takePair(uint256[2] calldata pair) external;
}

/// @custom:id 7
/// @custom:group 1
/// @custom:label A
/// @custom:protocol p
contract P {
    IV internal constant V = IV(address(0x1234));

    /// @custom:management
    /// @custom:affected none
    function run() external {
        V.takePair([V.one(), V.two()]);
    }
}
