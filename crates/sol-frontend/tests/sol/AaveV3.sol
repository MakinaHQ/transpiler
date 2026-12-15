// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

interface IPool {
    function supply(address asset, uint256 amount, address onBehalfOf, uint16 referralCode) external;
    function withdraw(address asset, uint256 amount, address to) external returns (uint256);
    /// Blueprints pass the referral code as a `uint256` word.
    /// @custom:selector borrow(address,uint256,uint256,uint16,address)
    function borrow(address asset, uint256 amount, uint256 interestRateMode, uint256 referralCode, address onBehalfOf)
        external;
    function repay(address asset, uint256 amount, uint256 interestRateMode, address onBehalfOf)
        external
        returns (uint256);
}

/// @custom:protocol aavev3
abstract contract AaveV3Market is MakinaPosition {
    IPool internal immutable POOL;
    IERC20 internal immutable ASSET;
    /// The aToken (supply) or variable debt token (borrow) the caliber holds.
    IERC20 internal immutable RECEIPT;

    constructor(IPool pool, IERC20 asset, IERC20 receipt) {
        POOL = pool;
        ASSET = asset;
        RECEIPT = receipt;
    }
}

/// instructions/aavev3-supply.yaml
abstract contract AaveV3Supply is AaveV3Market {
    constructor(IPool pool, IERC20 asset, IERC20 aToken) AaveV3Market(pool, asset, aToken) {}

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_deposit The amount of tokens to add as collateral
    /// @custom:slot amount_to_deposit amount(ASSET)
    function addCollateral(uint256 amount_to_deposit) external {
        ASSET.approve(address(POOL), amount_to_deposit);
        POOL.supply(address(ASSET), amount_to_deposit, CALIBER, 0);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_collateral_to_withdraw The amount of collateral to withdraw
    /// @custom:slot amount_collateral_to_withdraw amount(ASSET)
    function withdrawCollateral(uint256 amount_collateral_to_withdraw) external {
        POOL.withdraw(address(ASSET), amount_collateral_to_withdraw, CALIBER);
    }

    /// @custom:accounting
    /// @custom:affected ASSET
    function account() external view returns (uint256, uint256) {
        return (RECEIPT.balanceOf(CALIBER), type(uint256).max);
    }
}

/// instructions/aavev3-borrow.yaml. The YAML passes the rate mode and referral code of
/// `borrow` as instruction inputs, so they are immutables here.
/// @custom:debt
abstract contract AaveV3Borrow is AaveV3Market {
    uint256 internal immutable RATE_MODE;
    /// The YAML declares the referral code `uint256` although `borrow` takes a `uint16`.
    uint256 internal immutable REFERRAL;

    constructor(IPool pool, IERC20 asset, IERC20 debtToken) AaveV3Market(pool, asset, debtToken) {
        RATE_MODE = 2;
        REFERRAL = 0;
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_borrow The amount of tokens to borrow
    /// @custom:slot amount_to_borrow amount(ASSET)
    function borrowAsset(uint256 amount_to_borrow) external {
        POOL.borrow(address(ASSET), amount_to_borrow, RATE_MODE, REFERRAL, CALIBER);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_repay The amount to repay to the pool
    /// @custom:slot amount_to_repay amount(ASSET)
    function repayAsset(uint256 amount_to_repay) external {
        ASSET.approve(address(POOL), amount_to_repay);
        POOL.repay(address(ASSET), amount_to_repay, 2, CALIBER);
    }

    /// @custom:accounting
    /// @custom:affected ASSET
    function account() external view returns (uint256, uint256) {
        return (RECEIPT.balanceOf(CALIBER), type(uint256).max);
    }
}
