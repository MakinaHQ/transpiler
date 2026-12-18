// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IERC4626, IVaultV2LiquidityLens} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

/// A Morpho vault position: instructions/morpho-vault-v1-legacy.yaml.
/// @custom:protocol morpho
abstract contract MorphoVault is MakinaPosition {
    IERC20 internal immutable ASSET;
    IERC4626 internal immutable VAULT;

    constructor(IERC20 asset, IERC4626 vault) {
        ASSET = asset;
        VAULT = vault;
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_deposit Amount of asset to deposit into the vault
    /// @custom:slot amount_to_deposit amount(ASSET)
    function depositVault(uint256 amount_to_deposit) external {
        ASSET.approve(address(VAULT), amount_to_deposit);
        VAULT.deposit(amount_to_deposit, CALIBER);
    }

    /// @custom:accounting
    /// @custom:affected ASSET
    function accountVault() external view returns (uint256, uint256) {
        return (VAULT.previewRedeem(VAULT.balanceOf(CALIBER)), type(uint256).max);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param shares_to_redeem The number of shares to redeem from the vault
    /// @custom:slot shares_to_redeem amount(VAULT)
    function redeemVault(uint256 shares_to_redeem) external {
        VAULT.redeem(shares_to_redeem, CALIBER, CALIBER);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param bps_to_redeem The percentage of shares to redeem, in basis points (bps), 10000 bps = 100%
    function redeemVaultRelative(uint256 bps_to_redeem) external {
        uint256 shares = MATH.mulDiv(VAULT.balanceOf(CALIBER), bps_to_redeem, 10000);
        VAULT.redeem(shares, CALIBER, CALIBER);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param assets_to_withdraw The number of assets to withdraw from the vault
    function withdrawVault(uint256 assets_to_withdraw) external {
        VAULT.withdraw(assets_to_withdraw, CALIBER, CALIBER);
    }
}

/// instructions/morpho-vault-v1.yaml: redeems the whole share balance in an emergency.
abstract contract MorphoVaultV1 is MorphoVault {
    /// @custom:management
    /// @custom:affected ASSET
    function emergencyRedeemVault() external {
        VAULT.redeem(VAULT.balanceOf(CALIBER), CALIBER, CALIBER);
    }
}

/// instructions/morpho-vault-v2.yaml: V2 vaults report `maxRedeem` through a liquidity lens.
abstract contract MorphoVaultV2 is MorphoVault {
    IVaultV2LiquidityLens internal immutable LENS;

    constructor(IVaultV2LiquidityLens lens) {
        LENS = lens;
    }

    /// @custom:management
    /// @custom:affected ASSET
    function emergencyRedeemVaultV2() external {
        VAULT.redeem(LENS.maxRedeem(address(VAULT), CALIBER), CALIBER, CALIBER);
    }
}

/// makina-test-integrations' morpho-vault.yaml: no withdraw, and its blueprint marks the
/// redeemed share of the balance as a relative input.
/// @custom:protocol morpho
abstract contract MorphoVaultRelative is MakinaPosition {
    IERC20 internal immutable ASSET;
    IERC4626 internal immutable VAULT;

    constructor(IERC20 asset, IERC4626 vault) {
        ASSET = asset;
        VAULT = vault;
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_deposit Amount of asset to deposit into the vault
    /// @custom:slot amount_to_deposit amount(ASSET)
    function depositVault(uint256 amount_to_deposit) external {
        ASSET.approve(address(VAULT), amount_to_deposit);
        VAULT.deposit(amount_to_deposit, CALIBER);
    }

    /// @custom:accounting
    /// @custom:affected ASSET
    function accountVault() external view returns (uint256, uint256) {
        return (VAULT.previewRedeem(VAULT.balanceOf(CALIBER)), type(uint256).max);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param shares_to_redeem The number of shares to redeem from the vault
    /// @custom:slot shares_to_redeem amount(VAULT)
    function redeemVault(uint256 shares_to_redeem) external {
        VAULT.redeem(shares_to_redeem, CALIBER, CALIBER);
    }

    /// @custom:management
    /// @custom:affected ASSET
    /// @param bps_to_redeem The percentage of shares to redeem, in basis points (bps), 10000 bps = 100%
    /// @custom:slot bps_to_redeem relative
    function redeemVaultRelative(uint256 bps_to_redeem) external {
        uint256 shares = MATH.mulDiv(VAULT.balanceOf(CALIBER), bps_to_redeem, 10000);
        VAULT.redeem(shares, CALIBER, CALIBER);
    }
}
