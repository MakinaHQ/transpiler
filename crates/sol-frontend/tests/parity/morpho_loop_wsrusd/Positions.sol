// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IMorpho, Id, MarketParams, Market, Position} from "../../sol/IMorpho.sol";
import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {SwapData} from "../../sol/MetaTypes.sol";
import {IOracle, ISwapModule} from "../../sol/MorphoLoop.sol";

interface ICreditEnforcer {
    function mintStablecoin(uint256 amount) external;
}

interface IWsrusd {
    function approve(address spender, uint256 amount) external returns (bool);
    function deposit(uint256 assets, address receiver) external returns (uint256);
}

// The withdraw blueprint's own USDC constant.
IERC20 constant BLUEPRINT_USDC = IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48);

/// dusd mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A1C248B253f1fc60eACd90777B9A63F8c8c1BC,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice wsrUSD/USDC Morpho Loop
/// @custom:id 417385760312948576721304958672130495867
/// @custom:group 0
/// @custom:label wsrUSD/USDC Morpho Loop
/// @custom:protocol morpho
contract WsrusdUsdcLoop is Machine {
    IMorpho internal constant MORPHO = IMorpho(0xBBBBBbbBBb9cC5e90e3b3Af64bdAF62C37EEFFCb);
    Id internal constant MARKET = Id.wrap(0x1590cb22d797e226df92ebc6e0153427e207299916e7e4e53461389ad68272fb);
    IERC20 internal constant USDC = IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48);
    address internal constant PSM = 0x4809010926aec940b550D34a46A52739f996D75D;
    ICreditEnforcer internal constant CREDIT_ENFORCER = ICreditEnforcer(0x04716DB62C085D9e08050fcF6F7D775A03d07720);
    IERC20 internal constant RUSD = IERC20(0x09D4214C03D01F49544C0448DBE3A27f768F2b34);
    IWsrusd internal constant WSRUSD = IWsrusd(0xd3fD63209FA2D55B07A0f6db36C2f43900be3094);
    ISwapModule internal constant SWAP_MODULE = ISwapModule(0x923c98b22F9c367A109E93f7dfBaCa28b20C17C3);
    IOracle internal constant ORACLE = IOracle(0x938D2eDb20425cF80F008E7ec314Eb456940Da15);

    /// @custom:management
    /// @custom:affected USDC
    /// @custom:label wsrUSD/USDC Morpho Loop - Add Collateral
    /// @param deposit_amount The USDC amount to convert to wsrUSD and deposit as collateral.
    function addCollateral(uint256 deposit_amount) external {
        BLUEPRINT_USDC.approve(PSM, deposit_amount);
        uint256 before = RUSD.balanceOf(CALIBER);
        CREDIT_ENFORCER.mintStablecoin(deposit_amount);
        uint256 afterMint = RUSD.balanceOf(CALIBER);
        uint256 minted = MATH.sub(before, afterMint);
        RUSD.approve(address(WSRUSD), minted);
        uint256 shares = WSRUSD.deposit(minted, CALIBER);
        WSRUSD.approve(address(MORPHO), shares);
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        MORPHO.supplyCollateral(params, shares, CALIBER, "");
    }

    /// @custom:management
    /// @custom:affected USDC
    /// @custom:label wsrUSD/USDC Morpho Loop - Borrow
    /// @param amount_to_borrow The amount to borrow from the market
    function borrow(uint256 amount_to_borrow) external {
        MORPHO.borrow(MORPHO.idToMarketParams(MARKET), amount_to_borrow, 0, CALIBER, CALIBER);
    }

    /// @custom:management
    /// @custom:affected USDC
    /// @custom:label wsrUSD/USDC Morpho Loop - Repay
    /// @param amount_to_repay The amount of loan token to repay
    /// @custom:slot amount_to_repay amount(USDC)
    function repayAsset(uint256 amount_to_repay) external {
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        USDC.approve(address(MORPHO), amount_to_repay);
        MORPHO.repay(params, amount_to_repay, 0, CALIBER, "");
    }

    /// @custom:management
    /// @custom:affected USDC
    /// @custom:label wsrUSD/USDC Morpho Loop - Withdraw Collateral
    /// @param collateral_amount The amount of wsrUSD collateral to withdraw from Morpho.
    /// @param swap_data Swap data for wsrUSD -> USDC conversion.
    function withdrawCollateral(uint256 collateral_amount, SwapData calldata swap_data) external {
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        MORPHO.withdrawCollateral(params, collateral_amount, CALIBER, CALIBER);
        WSRUSD.approve(address(SWAP_MODULE), swap_data.inputAmount);
        SWAP_MODULE.swap(
            ISwapModule.SwapOrder(
                swap_data.swapperId,
                swap_data.data,
                address(WSRUSD),
                address(BLUEPRINT_USDC),
                swap_data.inputAmount,
                swap_data.minOutputAmount
            )
        );
    }

    /// @custom:accounting
    /// @custom:affected USDC
    function accountEquity() external view returns (uint256, uint256) {
        Position memory p = MORPHO.position(MARKET, CALIBER);
        uint256 collateral = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(p), 2);
        uint256 shares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(p), 1);
        Market memory m = MORPHO.market(MARKET);
        uint256 rawShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 3);
        uint256 totalShares = MATH.max(rawShares, 1);
        uint256 totalAssets = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 2);
        uint256 debt = MATH.mulDiv(shares, totalAssets, totalShares);
        uint256 price = ORACLE.price();
        uint256 value = MATH.mulDiv(collateral, price, 1000000000000000000000000000000000000);
        uint256 cappedDebt = MATH.min(debt, value);
        return (MATH.sub(cappedDebt, value), type(uint256).max);
    }
}
