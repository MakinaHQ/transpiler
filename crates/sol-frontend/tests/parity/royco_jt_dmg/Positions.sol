// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {
    IBooleanHelper,
    ICaliberHelper,
    IContextHelper,
    IERC20,
    IKeyValueStore,
    IUnsignedMath
} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {ITupleWords} from "../../sol/Safe.sol";

interface IDirectDepositor {
    function deposit(uint256 assets, address receiver, uint256 minShares, bytes32 referral)
        external
        returns (uint256);
}

interface IJuniorTranche {
    function balanceOf(address account) external view returns (uint256);
    function deposit(uint256 assets, address receiver) external;
    function redeem(uint256 shares, address receiver, address owner) external;
}

interface IRoycoKernel {
    struct TrancheState {
        uint8 kind;
        uint256 w1;
        uint256 w2;
        uint256 w3;
        uint256 w4;
        uint256 w5;
        uint256 w6;
        uint256 w7;
        uint256 w8;
        uint256 w9;
        uint32 w10;
        uint256 stAssets;
        uint256 jtAssets;
        uint256 w13;
    }

    struct Fees {
        uint256 a;
        uint256 b;
        uint256 c;
    }

    struct Preview {
        TrancheState state;
        Fees fees;
        uint256 totalShares;
    }

    function syncTrancheAccounting() external;
    function previewSyncTrancheAccounting(uint8 tranche) external view returns (Preview memory);
}

interface IMachineAsyncRedeemer {
    function requestRedeem(uint256 shares, address receiver, uint256 minAssets) external returns (uint256);
    function claimAssets(uint256 requestId) external returns (uint256);
}

interface IMachineShares {
    function convertToAssets(uint256 shares) external view returns (uint256);
}

// The blueprints' own constants.
IContextHelper constant CONTEXT = IContextHelper(0x0f431322E1fF2500D4C5a4E090A7Da7344F953BE);
IUnsignedMath constant JT_MATH = IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0);
IBooleanHelper constant BOOLEANS = IBooleanHelper(0x00c93e3b09Ca2f544487d4298339765EadCD8353);
ITupleWords constant TUPLE_WORDS = ITupleWords(0x74DC739B8F98ad0F76Cd8900695DD8D5083E45D3);
IERC20 constant USDC = IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48);
IDirectDepositor constant DIRECT_DEPOSITOR = IDirectDepositor(0xc07b6B56561Ef8E842f36f74a04842284E94BF92);
IERC20 constant DMG_MT = IERC20(0x761C3B16a5Afdd7A1869C4B979cFF3383d5Fe98B);
IJuniorTranche constant JUNIOR_TRANCHE = IJuniorTranche(0xC0378C1eB87421FF42539Ea98Be2700fc8d44B23);
IMachineAsyncRedeemer constant ASYNC_REDEEMER = IMachineAsyncRedeemer(0xc4ecAf359a6174f9651C5Fcd7b6Fe9ae6b682Ca5);
IRoycoKernel constant KERNEL = IRoycoKernel(0x753fB559B67DcED89020ef222bF87099776d1676);
IMachineShares constant DMG_MACHINE = IMachineShares(0xC4fFab8540AC27E40D4e2930517aA711e9C00c5b);

/// dusd mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A1C248B253f1fc60eACd90777B9A63F8c8c1BC,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Royco Junior Tranche DMG (Makina DMG machine)
/// @custom:id 335772134702432832947493967330354731301
/// @custom:group 0
/// @custom:label ROY-JT-DMG
/// @custom:protocol royco-jt-dmg
/// @custom:position-tokens DMG_MT JUNIOR_TRANCHE
contract RoycoJtDmg is Machine {
    IKeyValueStore internal constant KV = IKeyValueStore(0xa81fC382489F9560211AB15aD87f001b98C92E91);
    bytes32 internal constant REQUEST_ID_KEY = keccak256("royco.mainnet.jt-dmg.redemption-request-id");
    bytes32 internal constant PENDING_MT_KEY = keccak256("royco.mainnet.jt-dmg.pending-redemption-mt");

    /// USDC -> DMG MT through the direct depositor -> junior tranche shares.
    /// @custom:management
    /// @custom:affected USDC
    /// @param usdc_amount_to_deposit Amount of USDC to deposit (6 decimals)
    /// @param min_shares Minimum DMG MT to receive from the DirectDepositor (slippage protection, 18 decimals)
    function deposit(uint256 usdc_amount_to_deposit, uint256 min_shares) external {
        address caliber = CONTEXT.msgSender();
        USDC.approve(address(DIRECT_DEPOSITOR), usdc_amount_to_deposit);
        uint256 mtShares = DIRECT_DEPOSITOR.deposit(usdc_amount_to_deposit, caliber, min_shares, bytes32(0));
        DMG_MT.approve(address(JUNIOR_TRANCHE), mtShares);
        JUNIOR_TRANCHE.deposit(mtShares, caliber);
    }

    /// The caliber's pro-rata claim on the junior tranche plus pending MT, valued in USDC.
    /// @custom:accounting
    /// @custom:affected USDC
    function account() external returns (uint256, uint256) {
        address caliber = CONTEXT.msgSender();
        KERNEL.syncTrancheAccounting();
        uint256 jtShares = JUNIOR_TRANCHE.balanceOf(caliber);
        IRoycoKernel.Preview memory preview = KERNEL.previewSyncTrancheAccounting(uint8(1));
        uint256 stAssets = TUPLE_WORDS.getTupleWord(abi.encode(preview), 14);
        uint256 jtAssets = TUPLE_WORDS.getTupleWord(abi.encode(preview), 15);
        uint256 totalShares = TUPLE_WORDS.getTupleWord(abi.encode(preview), 17);
        uint256 trancheMt = JT_MATH.add(stAssets, jtAssets);
        uint256 activeMt = JT_MATH.mulDiv(trancheMt, jtShares, JT_MATH.max(totalShares, 1));
        uint256 totalMt = JT_MATH.add(activeMt, KV.get(PENDING_MT_KEY));
        return (DMG_MACHINE.convertToAssets(totalMt), type(uint256).max);
    }

    /// Redeems tranche shares into DMG MT and queues the MT for redemption.
    /// @custom:management
    /// @custom:affected USDC
    /// @param bps_to_redeem Basis points of JT shares to redeem (10000 = 100%)
    /// @param min_assets Minimum USDC to receive at finalization (slippage protection, 6 decimals)
    function requestRedeem(uint256 bps_to_redeem, uint256 min_assets) external {
        address caliber = CONTEXT.msgSender();
        BOOLEANS.revertIfFalse(CALIBER_HELPER.eq(KV.get(REQUEST_ID_KEY), 0));
        uint256 shares = JT_MATH.mulDiv(JUNIOR_TRANCHE.balanceOf(caliber), bps_to_redeem, 10000);
        uint256 mtBefore = DMG_MT.balanceOf(caliber);
        JUNIOR_TRANCHE.redeem(shares, caliber, caliber);
        uint256 mtReceived = JT_MATH.sub(DMG_MT.balanceOf(caliber), mtBefore);
        DMG_MT.approve(address(ASYNC_REDEEMER), mtReceived);
        uint256 requestId = ASYNC_REDEEMER.requestRedeem(mtReceived, caliber, min_assets);
        KV.set(REQUEST_ID_KEY, bytes32(requestId));
        KV.set(PENDING_MT_KEY, bytes32(mtReceived));
    }

    /// @custom:management
    /// @custom:affected USDC
    function claimAssets() external {
        uint256 assetsReceived = ASYNC_REDEEMER.claimAssets(KV.get(REQUEST_ID_KEY));
        KV.reset(REQUEST_ID_KEY);
        KV.reset(PENDING_MT_KEY);
    }
}
