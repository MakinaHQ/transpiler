// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";

struct State {
    uint256[2] amounts;
    uint256 total;
}

interface IPool {
    function state() external view returns (State memory);
    function take(uint256[2] calldata amounts, uint256 total) external;
}

IPool constant POOL = IPool(0x7e6ecf5D4bB7e7fb59155c8ddA9531bf8fADA77f);

abstract contract Machine is
    MakinaPosition(
        0x0000000000000000000000000000000000000002,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @custom:id 1
/// @custom:group 0
/// @custom:label Fixed array field
/// @custom:protocol test
contract FixedArrayField is Machine {
    /// @custom:management
    /// @custom:affected none
    function take() external {
        State memory s = POOL.state();
        POOL.take(s.amounts, s.total);
    }
}
