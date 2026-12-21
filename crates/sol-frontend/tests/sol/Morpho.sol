// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IMorpho, Id, MarketParams, Market, Position} from "./IMorpho.sol";
import {IERC20, IMathHelper} from "./Interfaces.sol";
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
        // The blueprint reads the `uint128` field as a `uint256` word.
        Position memory p = MORPHO.position(MARKET, CALIBER);
        return (CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(p), 2), type(uint256).max);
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
        Position memory p = MORPHO.position(MARKET, CALIBER);
        uint256 shares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(p), 1);
        Market memory m = MORPHO.market(MARKET);
        // Explicit extraction keeps the blueprint's order: total borrow shares (field 3) before
        // total borrow assets (field 2). Reading `m.totalBorrowAssets` would extract in field order.
        uint256 totalShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 3);
        uint256 totalAssets = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 2);
        return (MATH.mulDiv(shares, totalAssets, totalShares), type(uint256).max);
    }
}

struct Withdrawal {
    MarketParams marketParams;
    uint128 amount;
}

interface IPublicAllocator {
    function reallocateTo(address vault, Withdrawal[] calldata withdrawals, MarketParams calldata supplyMarketParams)
        external
        payable;
}

/// A one-element `Withdrawal[]`: Solidity has no dynamic array literals.
/// @custom:array
function withdrawals(Withdrawal memory w) pure returns (Withdrawal[] memory list) {
    list = new Withdrawal[](1);
    list[0] = w;
}

/// A supplied (lent) Morpho market position: instructions/morpho-lend.yaml.
abstract contract MorphoLend is MorphoMarket {
    /// The MathHelper pinned for the emergency actions (blueprint constant in lend.yaml).
    IMathHelper internal constant MATH_HELPER = IMathHelper(0x3D623B199E290358416415eA7e05B635E442e3c0);
    IPublicAllocator internal immutable PUBLIC_ALLOCATOR;

    constructor(IMorpho morpho, Id market, IERC20 loan) MorphoMarket(morpho, market, loan) {
        PUBLIC_ALLOCATOR = IPublicAllocator(0xfd32fA2ca22c76dD6E550706Ad913FC6CE91c75D);
    }

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param amount_to_lend Amount of loan token to lend
    /// @custom:slot amount_to_lend amount(TOKEN)
    function lendToMarket(uint256 amount_to_lend) external {
        TOKEN.approve(address(MORPHO), amount_to_lend);
        MORPHO.supply(MORPHO.idToMarketParams(MARKET), amount_to_lend, 0, CALIBER, "");
    }

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param amount_to_withdraw Amount of loan token to withdraw
    /// @custom:slot amount_to_withdraw amount(TOKEN)
    function withdrawFromMarket(uint256 amount_to_withdraw) external {
        MORPHO.withdraw(MORPHO.idToMarketParams(MARKET), amount_to_withdraw, 0, CALIBER, CALIBER);
    }

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param bps_to_redeem Basis points of the lent amount to withdraw (10000 = 100%)
    function redeemFromMarketRelative(uint256 bps_to_redeem) external {
        uint256 shares = MATH.mulDiv(MORPHO.position(MARKET, CALIBER).supplyShares, bps_to_redeem, 10000);
        MORPHO.withdraw(MORPHO.idToMarketParams(MARKET), 0, shares, CALIBER, CALIBER);
    }

    /// @custom:accounting
    /// @custom:affected TOKEN
    function accountLoan() external view returns (uint256, uint256) {
        uint256 shares = MORPHO.position(MARKET, CALIBER).supplyShares;
        Market memory m = MORPHO.market(MARKET);
        // The blueprint's order: total supply shares (field 1) before total supply assets (field 0).
        uint256 totalShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 1);
        uint256 totalAssets = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 0);
        return (MATH.mulDiv(shares, totalAssets, totalShares), type(uint256).max);
    }

    /// @custom:management
    /// @custom:affected TOKEN
    function emergencyWithdrawFromMarket() external {
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        MORPHO.accrueInterest(params);
        Position memory p = MORPHO.position(MARKET, CALIBER);
        Market memory m = MORPHO.market(MARKET);
        // Interleaved: both reads happen before any of their fields are extracted.
        uint256 supplyShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(p), 0);
        uint256 totalSupplyAssets = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 0);
        uint256 totalSupplyShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 1);
        uint256 totalBorrowAssets = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 2);
        uint256 virtualAssets = MATH_HELPER.add(totalSupplyAssets, 1);
        uint256 virtualShares = MATH_HELPER.add(totalSupplyShares, 1000000);
        uint256 owned = MATH_HELPER.mulDiv(supplyShares, virtualAssets, virtualShares);
        uint256 available = MATH_HELPER.sub(totalSupplyAssets, totalBorrowAssets);
        uint256 assets = MATH_HELPER.min(owned, available);
        bool fullExit = MATH_HELPER.lte(owned, available);
        uint256 withdrawShares = MATH_HELPER.ternary(fullExit, supplyShares, 0);
        uint256 withdrawAssets = MATH_HELPER.ternary(fullExit, 0, assets);
        MORPHO.withdraw(params, withdrawAssets, withdrawShares, CALIBER, CALIBER);
    }

    /// @custom:management
    /// @custom:affected TOKEN
    /// @param vault MetaMorpho V1 vault that has the Public Allocator as allocator and this market enabled
    /// @param source_market_id Market the vault withdraws from; must be enabled in the vault and differ from this market
    /// @param amount Loan-token amount to move; non-zero and within the source maxOut, the vault's source supply and liquidity, and this market's maxIn and cap headroom
    function emergencyReallocateAndWithdrawFromMarket(address vault, Id source_market_id, uint128 amount) external {
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        MarketParams memory source = MORPHO.idToMarketParams(source_market_id);
        PUBLIC_ALLOCATOR.reallocateTo(vault, withdrawals(Withdrawal(source, amount)), params);
        MORPHO.accrueInterest(params);
        Position memory p = MORPHO.position(MARKET, CALIBER);
        Market memory m = MORPHO.market(MARKET);
        uint256 supplyShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(p), 0);
        uint256 totalSupplyAssets = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 0);
        uint256 totalSupplyShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 1);
        uint256 totalBorrowAssets = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(m), 2);
        uint256 virtualAssets = MATH_HELPER.add(totalSupplyAssets, 1);
        uint256 virtualShares = MATH_HELPER.add(totalSupplyShares, 1000000);
        uint256 owned = MATH_HELPER.mulDiv(supplyShares, virtualAssets, virtualShares);
        uint256 available = MATH_HELPER.sub(totalSupplyAssets, totalBorrowAssets);
        uint256 assets = MATH_HELPER.min(owned, available);
        bool fullExit = MATH_HELPER.lte(owned, available);
        uint256 withdrawShares = MATH_HELPER.ternary(fullExit, supplyShares, 0);
        uint256 withdrawAssets = MATH_HELPER.ternary(fullExit, 0, assets);
        MORPHO.withdraw(params, withdrawAssets, withdrawShares, CALIBER, CALIBER);
    }
}
