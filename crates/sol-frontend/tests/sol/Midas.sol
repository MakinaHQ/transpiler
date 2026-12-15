// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IKeyValueStore} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

interface IRedemptionVault {
    struct Request {
        address sender;
        address tokenOut;
        uint8 status;
        uint256 amountMToken;
        uint256 mTokenRate;
        uint256 tokenOutRate;
    }

    function redeemRequests(uint256 requestId) external view returns (Request memory);
    function redeemRequest(address tokenOut, uint256 amountMTokenIn, address recipient) external returns (uint256);
}

interface IDepositVault {
    function depositInstant(address tokenIn, uint256 amountToken, uint256 minReceiveAmount, bytes32 referrerId)
        external;
}

interface IDecimals {
    function decimals() external view returns (uint8);
}

interface IMidasMath {
    function eq(uint256 a, uint256 b) external pure returns (bool);
    function mul(uint256 a, uint256 b) external pure returns (uint256);
    function mulDiv(uint256 x, uint256 y, uint256 denominator) external pure returns (uint256);
    function ternary(bool c, uint256 a, uint256 b) external pure returns (uint256);
    function scaleAmount(uint256 amount, uint8 fromDecimals, uint8 toDecimals) external pure returns (uint256);
}

interface IContext {
    function msgSender() external view returns (address);
    /// The same address, as a word to compare with others.
    /// @custom:selector msgSender()
    function msgSenderWord() external view returns (bytes32);
}

interface IBytes32Eq {
    function eq(bytes32 a, bytes32 b) external pure returns (bool);
}

interface IBooleans {
    function and(bool a, bool b) external pure returns (bool);
    function revertIfTrue(bool value) external pure;
}

// The blueprints' own constants.
IContext constant CONTEXT = IContext(0x0f431322E1fF2500D4C5a4E090A7Da7344F953BE);
IMidasMath constant MIDAS_MATH = IMidasMath(0x3D623B199E290358416415eA7e05B635E442e3c0);
IBytes32Eq constant BYTES32_HELPER = IBytes32Eq(0x74DC739B8F98ad0F76Cd8900695DD8D5083E45D3);

/// An asynchronous mToken redemption; the in-flight request id lives in the key-value store.
/// @custom:protocol midas
abstract contract MidasRedemption is MakinaPosition {
    IBooleans internal immutable BOOLEANS;
    IRedemptionVault internal immutable REDEEMER;
    IERC20 internal immutable MTOKEN;
    address internal immutable TOKEN_OUT;
    IKeyValueStore internal immutable KV;
    bytes32 internal immutable KEY;

    constructor(
        IBooleans booleans,
        IRedemptionVault redeemer,
        IERC20 mtoken,
        address tokenOut,
        IKeyValueStore kv,
        bytes32 key
    ) {
        BOOLEANS = booleans;
        REDEEMER = redeemer;
        MTOKEN = mtoken;
        TOKEN_OUT = tokenOut;
        KV = kv;
        KEY = key;
    }

    /// @custom:management
    /// @custom:affected MTOKEN
    /// @param amount_mtoken_in Exact mToken amount (18 dec) to redeem; must satisfy both 1-mToken minimums (see header)
    function requestRedemption(uint256 amount_mtoken_in) external {
        uint256 trackedId = KV.get(KEY);
        IRedemptionVault.Request memory r = REDEEMER.redeemRequests(trackedId);
        bytes32 sender = CALIBER_HELPER.extractWord(abi.encode(r), 0);
        uint256 status = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(r), 2);
        bool pending = MIDAS_MATH.eq(status, 0);
        bytes32 caliber = CONTEXT.msgSenderWord();
        bool ours = BYTES32_HELPER.eq(sender, caliber);
        bool inFlight = BOOLEANS.and(pending, ours);
        BOOLEANS.revertIfTrue(inFlight);
        address recipient = CONTEXT.msgSender();
        MTOKEN.approve(address(REDEEMER), amount_mtoken_in);
        uint256 requestId = REDEEMER.redeemRequest(TOKEN_OUT, amount_mtoken_in, recipient);
        KV.set(KEY, bytes32(requestId));
    }

    /// @custom:management
    /// @custom:affected MTOKEN
    /// @param bps_to_redeem Basis points of caliber's mToken balance to redeem (10000 = 100%); must leave 0 or >= 1 mToken
    function requestRedemptionRelative(uint256 bps_to_redeem) external {
        uint256 trackedId = KV.get(KEY);
        IRedemptionVault.Request memory r = REDEEMER.redeemRequests(trackedId);
        bytes32 sender = CALIBER_HELPER.extractWord(abi.encode(r), 0);
        uint256 status = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(r), 2);
        bool pending = MIDAS_MATH.eq(status, 0);
        bytes32 caliber = CONTEXT.msgSenderWord();
        bool ours = BYTES32_HELPER.eq(sender, caliber);
        bool inFlight = BOOLEANS.and(pending, ours);
        BOOLEANS.revertIfTrue(inFlight);
        address recipient = CONTEXT.msgSender();
        uint256 balance = MTOKEN.balanceOf(recipient);
        uint256 amount = MIDAS_MATH.mulDiv(balance, bps_to_redeem, 10000);
        MTOKEN.approve(address(REDEEMER), amount);
        uint256 requestId = REDEEMER.redeemRequest(TOKEN_OUT, amount, recipient);
        KV.set(KEY, bytes32(requestId));
    }

    // Values the caliber's pending request and forgets one that is no longer pending.
    /// @custom:accounting
    /// @custom:affected MTOKEN
    function account() external returns (uint256, uint256) {
        uint256 trackedId = KV.get(KEY);
        IRedemptionVault.Request memory r = REDEEMER.redeemRequests(trackedId);
        bytes32 sender = CALIBER_HELPER.extractWord(abi.encode(r), 0);
        uint256 status = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(r), 2);
        uint256 amount = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(r), 3);
        bool pending = MIDAS_MATH.eq(status, 0);
        bytes32 caliber = CONTEXT.msgSenderWord();
        bool ours = BYTES32_HELPER.eq(sender, caliber);
        bool isPending = BOOLEANS.and(pending, ours);
        uint256 mask = MIDAS_MATH.ternary(isPending, 1, 0);
        uint256 escrowed = MIDAS_MATH.mul(amount, mask);
        uint256 kept = MIDAS_MATH.mul(trackedId, mask);
        KV.set(KEY, bytes32(kept));
        return (escrowed, type(uint256).max);
    }
}

/// An instant asset-to-mToken swap through a deposit vault.
/// @custom:protocol midas
abstract contract MidasSwapIn is MakinaPosition {
    IERC20 internal immutable ASSET;
    IERC20 internal immutable MTOKEN;
    IDepositVault internal immutable DEPOSITOR;

    constructor(IERC20 asset, IERC20 mtoken, IDepositVault depositor) {
        ASSET = asset;
        MTOKEN = mtoken;
        DEPOSITOR = depositor;
    }

    /// @custom:management
    /// @custom:affected none
    /// @param asset_amount Amount of asset to deposit (in asset decimals)
    /// @param min_mtoken_amount Minimum amount of mtoken to receive (slippage protection, in correct decimals)
    function swapAssetForMtoken(uint256 asset_amount, uint256 min_mtoken_amount) external {
        ASSET.approve(address(DEPOSITOR), asset_amount);
        uint8 decimals = IDecimals(address(ASSET)).decimals();
        uint256 amount = MIDAS_MATH.scaleAmount(asset_amount, decimals, uint8(18));
        DEPOSITOR.depositInstant(address(ASSET), amount, min_mtoken_amount, bytes32(0));
    }

    // Deposits become mTokens the caliber already values, so this position holds nothing.
    /// @custom:accounting
    /// @custom:affected MTOKEN
    function account_0() external pure returns (uint256, uint256) {
        return (0, type(uint256).max);
    }
}
