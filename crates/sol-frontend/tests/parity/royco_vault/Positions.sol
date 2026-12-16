// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IContextHelper, IERC20, IKeyValueStore, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";

interface IRoycoVault {
    function deposit(uint256 assets, address receiver) external returns (uint256);
    function balanceOf(address account) external view returns (uint256);
    function convertToAssets(uint256 shares) external view returns (uint256);
    function getUserEpochRequestInAssets(address user, uint256 epochId) external view returns (uint256);
    function getEpochState(uint256 epochId) external view returns (uint256);
    function isQueueActive() external view returns (bool);
    function latestEpochID() external view returns (uint256);
    function redeem(uint256 shares, address receiver, address owner) external;
    function claimWithdrawal(uint256[] calldata epochIds) external;
}

interface IRoycoMath {
    function eq(uint256 a, uint256 b) external pure returns (bool);
    function ternary(bool c, uint256 a, uint256 b) external pure returns (uint256);
}

interface IRoycoBooleans {
    function not(bool value) external pure returns (bool);
    function and(bool a, bool b) external pure returns (bool);
    function or(bool a, bool b) external pure returns (bool);
    function revertIfFalse(bool value) external pure;
    function revertIfTrue(bool value) external pure;
}

/// @custom:array
function oneUint(uint256 a) pure returns (uint256[] memory list) {
    list = new uint256[](1);
    list[0] = a;
}

// The blueprints' own constants.
IContextHelper constant CONTEXT = IContextHelper(0x0f431322E1fF2500D4C5a4E090A7Da7344F953BE);
IRoycoMath constant ROYCO_MATH = IRoycoMath(0x3D623B199E290358416415eA7e05B635E442e3c0);
IRoycoBooleans constant BOOLEANS = IRoycoBooleans(0x00c93e3b09Ca2f544487d4298339765EadCD8353);

/// intMkroywstETH mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0x3d8E2497497a3e29Ad5391c08dB2a1b3C32598c0,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

/// @notice Royco Senior Royco USDC (srRoyUSDC)
/// @custom:id 280338549168961874788548616634684503310
/// @custom:group 0
/// @custom:label srRoyUSDC
/// @custom:protocol royco-vault
/// @custom:position-tokens VAULT
contract SrRoyUsdc is Machine {
    IERC20 internal constant ASSET = IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48);
    IRoycoVault internal constant VAULT = IRoycoVault(0xcD9f5907F92818bC06c9Ad70217f089E190d2a32);
    IKeyValueStore internal constant KV = IKeyValueStore(0xe5A198558D132e7479900069647c7Dc62939B5da);
    bytes32 internal constant EPOCH_KEY = keccak256("makina.mainnet.royco.srRoyUSDC");
    bytes32 internal constant PENDING_KEY = keccak256("makina.mainnet.royco.srRoyUSDC.pending_shares");

    /// @custom:management
    /// @custom:affected ASSET
    /// @param amount_to_deposit Amount of USDC to deposit into the Royco vault (6 decimals)
    function deposit(uint256 amount_to_deposit) external {
        address caliber = CONTEXT.msgSender();
        ASSET.approve(address(VAULT), amount_to_deposit);
        VAULT.deposit(amount_to_deposit, caliber);
    }

    /// Prices pending shares at the settled epoch rate once the epoch is processed.
    /// @custom:accounting
    /// @custom:affected ASSET
    function account() external view returns (uint256, uint256) {
        address caliber = CONTEXT.msgSender();
        uint256 activeShares = VAULT.balanceOf(caliber);
        uint256 pendingShares = KV.get(PENDING_KEY);
        uint256 epochId = KV.get(EPOCH_KEY);
        uint256 totalShares = MATH.add(activeShares, pendingShares);
        uint256 valueUnprocessed = VAULT.convertToAssets(totalShares);
        uint256 activeValue = VAULT.convertToAssets(activeShares);
        uint256 settledPendingValue = VAULT.getUserEpochRequestInAssets(caliber, epochId);
        uint256 valueProcessed = MATH.add(activeValue, settledPendingValue);
        bool hasPending = BOOLEANS.not(ROYCO_MATH.eq(epochId, 0));
        bool processed = ROYCO_MATH.eq(VAULT.getEpochState(epochId), 3);
        bool useSettled = BOOLEANS.and(hasPending, processed);
        return (ROYCO_MATH.ternary(useSettled, valueProcessed, valueUnprocessed), type(uint256).max);
    }

    /// Queues shares for redemption; requests from one epoch accumulate.
    /// @custom:management
    /// @custom:affected ASSET
    /// @param bps_to_redeem Basis points of share balance to redeem (10000 = 100%)
    function startRedeemRelative(uint256 bps_to_redeem) external {
        BOOLEANS.revertIfFalse(VAULT.isQueueActive());
        address caliber = CONTEXT.msgSender();
        uint256 shares = MATH.mulDiv(VAULT.balanceOf(caliber), bps_to_redeem, 10000);
        uint256 currentEpoch = VAULT.latestEpochID();
        uint256 existingEpoch = KV.get(EPOCH_KEY);
        bool isFresh = ROYCO_MATH.eq(existingEpoch, 0);
        bool isSameEpoch = ROYCO_MATH.eq(existingEpoch, currentEpoch);
        BOOLEANS.revertIfFalse(BOOLEANS.or(isFresh, isSameEpoch));
        VAULT.redeem(shares, caliber, caliber);
        KV.set(EPOCH_KEY, bytes32(currentEpoch));
        KV.set(PENDING_KEY, bytes32(MATH.add(KV.get(PENDING_KEY), shares)));
    }

    /// @custom:management
    /// @custom:affected ASSET
    function completeWithdraw() external {
        uint256 epochId = KV.get(EPOCH_KEY);
        BOOLEANS.revertIfTrue(ROYCO_MATH.eq(epochId, 0));
        VAULT.claimWithdrawal(oneUint(epochId));
        KV.set(EPOCH_KEY, bytes32(uint256(0)));
        KV.set(PENDING_KEY, bytes32(uint256(0)));
    }
}
