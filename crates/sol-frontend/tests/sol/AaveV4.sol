// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

interface ISpoke {
    function supply(uint256 reserveId, uint256 amount, address onBehalfOf) external;
    function setUsingAsCollateral(uint256 reserveId, bool usingAsCollateral, address onBehalfOf) external;
    function withdraw(uint256 reserveId, uint256 amount, address onBehalfOf) external;
    function borrow(uint256 reserveId, uint256 amount, address onBehalfOf) external;
    function repay(uint256 reserveId, uint256 amount, address onBehalfOf) external;
    function getUserSuppliedAssets(uint256 reserveId, address user) external view returns (uint256);
    function getUserTotalDebt(uint256 reserveId, address user) external view returns (uint256);
}

/// @custom:protocol aave-v4
abstract contract AaveV4Reserve is MakinaPosition {
    ISpoke internal immutable SPOKE;
    uint256 internal immutable RESERVE_ID;
    IERC20 internal immutable ASSET;

    constructor(ISpoke spoke, uint256 reserveId, IERC20 asset) {
        SPOKE = spoke;
        RESERVE_ID = reserveId;
        ASSET = asset;
    }
}

/// instructions/aavev4-supply.yaml
abstract contract AaveV4Supply is AaveV4Reserve {
    constructor(ISpoke spoke, uint256 reserveId, IERC20 asset) AaveV4Reserve(spoke, reserveId, asset) {}

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_deposit The amount of the underlying asset to supply
    function supply(uint256 amount_to_deposit) external {
        ASSET.approve(address(SPOKE), amount_to_deposit);
        SPOKE.supply(RESERVE_ID, amount_to_deposit, CALIBER);
    }

    /// @custom:management
    /// @custom:affected none
    function setUsingAsCollateral() external {
        SPOKE.setUsingAsCollateral(RESERVE_ID, true, CALIBER);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_withdraw The amount of the underlying asset to withdraw
    function withdraw(uint256 amount_to_withdraw) external {
        SPOKE.withdraw(RESERVE_ID, amount_to_withdraw, CALIBER);
    }

    /// @custom:accounting
    /// @custom:affected ASSET
    function account() external view returns (uint256, uint256) {
        return (SPOKE.getUserSuppliedAssets(RESERVE_ID, CALIBER), type(uint256).max);
    }
}

/// instructions/aavev4-borrow.yaml
/// @custom:debt
abstract contract AaveV4Borrow is AaveV4Reserve {
    constructor(ISpoke spoke, uint256 reserveId, IERC20 asset) AaveV4Reserve(spoke, reserveId, asset) {}

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_borrow The amount of the underlying asset to borrow
    function borrow(uint256 amount_to_borrow) external {
        SPOKE.borrow(RESERVE_ID, amount_to_borrow, CALIBER);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_repay The amount of the underlying asset to repay (uint256.max repays in full)
    function repay(uint256 amount_to_repay) external {
        ASSET.approve(address(SPOKE), amount_to_repay);
        SPOKE.repay(RESERVE_ID, amount_to_repay, CALIBER);
        ASSET.approve(address(SPOKE), 0);
    }

    /// @custom:accounting
    /// @custom:affected ASSET
    function accountDebt() external view returns (uint256, uint256) {
        return (SPOKE.getUserTotalDebt(RESERVE_ID, CALIBER), type(uint256).max);
    }
}
