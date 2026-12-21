// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

interface IERC20 {
    function approve(address spender, uint256 amount) external returns (bool);
    function balanceOf(address account) external view returns (uint256);
    function transfer(address to, uint256 amount) external returns (bool);
}

interface IUnsignedMath {
    function mulDiv(uint256 x, uint256 y, uint256 denominator) external pure returns (uint256);
    function add(uint256 x, uint256 y) external pure returns (uint256);
    function min(uint256 x, uint256 y) external pure returns (uint256);
    function max(uint256 x, uint256 y) external pure returns (uint256);
    function sub(uint256 x, uint256 y) external pure returns (uint256);
}

interface ICaliberHelper {
    /// Returns word `index` of an ABI-encoded static tuple.
    function extractElementFromStaticTuple(bytes calldata data, uint256 index) external pure returns (uint256);
    function addressEq(address a, address b) external pure returns (bool);
    /// The same word, read as `bytes32`.
    /// @custom:selector extractElementFromStaticTuple(bytes,uint256)
    function extractWord(bytes calldata data, uint256 index) external pure returns (bytes32);
    function eq(uint256 a, uint256 b) external pure returns (bool);
    function gt(uint256 a, uint256 b) external pure returns (bool);
}

interface IBooleanHelper {
    function revertIfFalse(bool value) external pure;
    function revertIfTrue(bool value) external pure;
}

interface IKeyValueStore {
    function get(bytes32 key) external view returns (uint256);
    /// The same word, read as an address.
    /// @custom:selector get(bytes32)
    function getAddress(bytes32 key) external view returns (address);
    function set(bytes32 key, bytes32 value) external;
    function reset(bytes32 key) external;
}

interface IERC4626 {
    function balanceOf(address account) external view returns (uint256);
    function deposit(uint256 assets, address receiver) external returns (uint256);
    function previewRedeem(uint256 shares) external view returns (uint256);
    function redeem(uint256 shares, address receiver, address owner) external returns (uint256);
    function withdraw(uint256 assets, address receiver, address owner) external returns (uint256);
}

/// Morpho's VaultV2LiquidityLib lens.
interface IVaultV2LiquidityLens {
    function maxRedeem(address vault, address owner) external view returns (uint256);
}

/// The MathHelper at 0x3D62...e3c0, with `sub(a, b) = a - b`.
interface IMathHelper {
    function add(uint256 a, uint256 b) external pure returns (uint256);
    function sub(uint256 a, uint256 b) external pure returns (uint256);
    function min(uint256 a, uint256 b) external pure returns (uint256);
    function lte(uint256 a, uint256 b) external pure returns (bool);
    function eq(uint256 a, uint256 b) external pure returns (bool);
    function ternary(bool c, uint256 a, uint256 b) external pure returns (uint256);
    function mulDiv(uint256 x, uint256 y, uint256 denominator) external pure returns (uint256);
}

interface IContextHelper {
    function msgSender() external view returns (address);
    function blockTimestamp() external view returns (uint256);
}
