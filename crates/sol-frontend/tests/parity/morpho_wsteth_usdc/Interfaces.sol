// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

interface IERC20 {
    function approve(address spender, uint256 amount) external returns (bool);
}

interface IUnsignedMath {
    function mulDiv(uint256 x, uint256 y, uint256 denominator) external pure returns (uint256);
}

interface ICaliberHelper {
    /// Returns word `index` of an ABI-encoded static tuple.
    function extractElementFromStaticTuple(bytes calldata data, uint256 index) external pure returns (uint256);
}
