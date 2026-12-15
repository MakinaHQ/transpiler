// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IBooleanHelper, IKeyValueStore} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

interface IDepositor {
    function deposit(uint256 assets, address receiver, uint256 minShares, bytes32 referralKey) external;
}

interface IRedeemer {
    function requestRedeem(uint256 shares, address receiver, uint256 minAssets) external returns (uint256);
    function claimAssets(uint256 requestId) external returns (uint256);
}

interface IMachine {
    function convertToAssets(uint256 shares) external view returns (uint256);
}

/// A position in another Makina machine: instructions/makina.yaml. The pending redemption
/// lives in the key-value store, so a second request reverts until it is claimed.
/// @custom:protocol makina
/// @custom:position-tokens SHARES
abstract contract MakinaMachine is MakinaPosition {
    IERC20 internal immutable SHARES;
    IMachine internal immutable MACHINE;
    IDepositor internal immutable DEPOSITOR;
    IRedeemer internal immutable REDEEMER;
    IERC20 internal immutable ACCOUNTING_TOKEN;
    IKeyValueStore internal immutable KV;
    IBooleanHelper internal immutable BOOLEAN_HELPER;
    bytes32 internal immutable REQUEST_ID_KEY;
    bytes32 internal immutable PENDING_SHARES_KEY;

    constructor(
        IERC20 shares,
        IMachine machine,
        IDepositor depositor,
        IRedeemer redeemer,
        IERC20 accountingToken,
        IKeyValueStore kv,
        IBooleanHelper booleanHelper,
        bytes32 requestIdKey,
        bytes32 pendingSharesKey
    ) {
        SHARES = shares;
        MACHINE = machine;
        DEPOSITOR = depositor;
        REDEEMER = redeemer;
        ACCOUNTING_TOKEN = accountingToken;
        KV = kv;
        BOOLEAN_HELPER = booleanHelper;
        REQUEST_ID_KEY = requestIdKey;
        PENDING_SHARES_KEY = pendingSharesKey;
    }

    /// @custom:management
    /// @custom:affected ACCOUNTING_TOKEN
    /// @param amount_to_deposit Amount of AT to deposit (in AT decimals)
    /// @param min_shares Minimum MT shares to receive (slippage protection, 18 decimals)
    function deposit(uint256 amount_to_deposit, uint256 min_shares) external {
        ACCOUNTING_TOKEN.approve(address(DEPOSITOR), amount_to_deposit);
        DEPOSITOR.deposit(amount_to_deposit, CALIBER, min_shares, bytes32(0));
    }

    /// @custom:accounting
    /// @custom:affected ACCOUNTING_TOKEN
    function account() external view returns (uint256, uint256) {
        uint256 held = SHARES.balanceOf(CALIBER);
        uint256 pending = KV.get(PENDING_SHARES_KEY);
        uint256 total = MATH.add(held, pending);
        return (MACHINE.convertToAssets(total), type(uint256).max);
    }

    /// @custom:management
    /// @custom:affected none
    /// @param shares_to_redeem Amount of MT shares to redeem (18 decimals)
    /// @param min_assets Minimum AT to receive at request time (slippage protection, in AT decimals)
    function requestRedeem(uint256 shares_to_redeem, uint256 min_assets) external {
        BOOLEAN_HELPER.revertIfFalse(CALIBER_HELPER.eq(KV.get(REQUEST_ID_KEY), 0));
        SHARES.approve(address(REDEEMER), shares_to_redeem);
        uint256 requestId = REDEEMER.requestRedeem(shares_to_redeem, CALIBER, min_assets);
        KV.set(REQUEST_ID_KEY, bytes32(requestId));
        KV.set(PENDING_SHARES_KEY, bytes32(shares_to_redeem));
    }

    /// @custom:management
    /// @custom:affected none
    /// @param bps_to_redeem Percentage of MT shares to redeem, in basis points (bps), 10000 bps = 100%
    /// @param min_assets Minimum AT to receive at request time (slippage protection, in AT decimals)
    function requestRedeemRelative(uint256 bps_to_redeem, uint256 min_assets) external {
        uint256 shares = MATH.mulDiv(SHARES.balanceOf(CALIBER), bps_to_redeem, 10000);
        BOOLEAN_HELPER.revertIfFalse(CALIBER_HELPER.eq(KV.get(REQUEST_ID_KEY), 0));
        SHARES.approve(address(REDEEMER), shares);
        uint256 requestId = REDEEMER.requestRedeem(shares, CALIBER, min_assets);
        KV.set(REQUEST_ID_KEY, bytes32(requestId));
        KV.set(PENDING_SHARES_KEY, bytes32(shares));
    }

    /// @custom:management
    /// @custom:affected ACCOUNTING_TOKEN
    function claimAssets() external {
        uint256 requestId = KV.get(REQUEST_ID_KEY);
        uint256 assetsReceived = REDEEMER.claimAssets(requestId);
        KV.reset(REQUEST_ID_KEY);
        KV.reset(PENDING_SHARES_KEY);
    }
}

/// Deposits to an off-chain custodian, capped, with the outstanding claim in the key-value
/// store: instructions/makina-custodian-deposit.yaml.
/// @custom:protocol makina
abstract contract MakinaCustodianDeposit is MakinaPosition {
    IKeyValueStore internal immutable KV;
    bytes32 internal immutable KEY;
    IERC20 internal immutable TOKEN;
    address internal immutable RECIPIENT;
    uint256 internal immutable MAX_DEPOSIT;
    uint256 internal immutable RESIDUAL_CLAIM;
    IBooleanHelper internal immutable BOOLEAN_HELPER;

    constructor(
        IKeyValueStore kv,
        bytes32 key,
        IERC20 token,
        address recipient,
        uint256 maxDeposit,
        uint256 residualClaim,
        IBooleanHelper booleanHelper
    ) {
        KV = kv;
        KEY = key;
        TOKEN = token;
        RECIPIENT = recipient;
        MAX_DEPOSIT = maxDeposit;
        RESIDUAL_CLAIM = residualClaim;
        BOOLEAN_HELPER = booleanHelper;
    }

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param deposit_amount Amount to send, in the token's own decimals. Reverts unless outstanding + this <= max_deposit_amount.
    function depositCapped(uint256 deposit_amount) external {
        uint256 outstanding = KV.get(KEY);
        uint256 newTotal = MATH.add(outstanding, deposit_amount);
        BOOLEAN_HELPER.revertIfTrue(CALIBER_HELPER.gt(newTotal, MAX_DEPOSIT));
        TOKEN.transfer(RECIPIENT, deposit_amount);
        KV.set(KEY, bytes32(newTotal));
    }

    /// @custom:harvest
    /// @custom:affected none
    function settleFull() external {
        KV.set(KEY, bytes32(uint256(0)));
    }

    /// @custom:harvest
    /// @custom:affected none
    function settleResidual() external {
        uint256 outstanding = KV.get(KEY);
        uint256 clamped = MATH.min(RESIDUAL_CLAIM, outstanding);
        KV.set(KEY, bytes32(clamped));
    }

    /// @custom:accounting
    /// @custom:affected TOKEN
    function accountClaim() external view returns (uint256, uint256) {
        return (KV.get(KEY), type(uint256).max);
    }
}
