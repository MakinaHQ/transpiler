// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IMorpho, Id, MarketParams, Market} from "./IMorpho.sol";
import {IERC20} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

/// @custom:protocol morpho
abstract contract MorphoMarket is MakinaPosition {
    IMorpho internal immutable MORPHO;
    Id internal immutable MARKET;
    IERC20 internal immutable TOKEN;

    constructor(IMorpho morpho, Id market, IERC20 token) {
        MORPHO = morpho;
        MARKET = market;
        TOKEN = token;
    }
}

abstract contract MorphoCollateral is MorphoMarket {
    constructor(IMorpho morpho, Id market, IERC20 collateral) MorphoMarket(morpho, market, collateral) {}

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param amount_to_deposit Amount of collateral to deposit
    /// @custom:slot amount_to_deposit amount(TOKEN)
    function addCollateral(uint256 amount_to_deposit) external {
        TOKEN.approve(address(MORPHO), amount_to_deposit);
        MORPHO.supplyCollateral(MORPHO.idToMarketParams(MARKET), amount_to_deposit, CALIBER, "");
    }

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param amount_to_withdraw The amount of collateral to withdraw
    function withdrawCollateral(uint256 amount_to_withdraw) external {
        MORPHO.withdrawCollateral(MORPHO.idToMarketParams(MARKET), amount_to_withdraw, CALIBER, CALIBER);
    }

    /// @custom:accounting
    /// @custom:affected TOKEN
    function accountCollateral() external view returns (uint256, uint256) {
        return (MORPHO.position(MARKET, CALIBER).collateral, type(uint256).max);
    }
}

/// @custom:debt
abstract contract MorphoDebt is MorphoMarket {
    constructor(IMorpho morpho, Id market, IERC20 loan) MorphoMarket(morpho, market, loan) {}

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param amount_to_borrow The amount to borrow from the market
    function borrow(uint256 amount_to_borrow) external {
        MORPHO.borrow(MORPHO.idToMarketParams(MARKET), amount_to_borrow, 0, CALIBER, CALIBER);
    }

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param amount_to_repay The amount of loan token to repay
    /// @custom:slot amount_to_repay amount(TOKEN)
    function repayAsset(uint256 amount_to_repay) external {
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        TOKEN.approve(address(MORPHO), amount_to_repay);
        MORPHO.repay(params, amount_to_repay, 0, CALIBER, "");
    }

    /// @custom:accounting
    /// @custom:affected TOKEN
    function accountDebt() external view returns (uint256, uint256) {
        uint256 shares = MORPHO.position(MARKET, CALIBER).borrowShares;
        Market memory m = MORPHO.market(MARKET);
        // Explicit extraction keeps the blueprint's order: total borrow shares (field 3) before
        // total borrow assets (field 2). Reading `m.totalBorrowAssets` would extract in field order.
        uint256 totalShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 3);
        uint256 totalAssets = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 2);
        return (MATH.mulDiv(shares, totalAssets, totalShares), type(uint256).max);
    }
}
