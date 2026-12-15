// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IMorpho, Id, MarketParams, Market, Position} from "./IMorpho.sol";
import {IERC20} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";
import {SwapData} from "./MetaTypes.sol";

interface IFlashloanAggregator {
    /// The shape the instruction passes: `data` holds the venue's encoded request.
    struct FlashloanRequest {
        uint8 venue;
        bytes data;
        address token;
        uint256 amount;
    }

    /// The deployed function takes a typed request, so the call is planned with its selector.
    /// @custom:selector requestFlashloan((uint8,(uint256,bool,uint256,uint8,address[],address[],bytes32[],bytes[],uint128,bytes32[]),address,uint256))
    function requestFlashloan(FlashloanRequest calldata request) external;
}

interface ISwapModule {
    struct SwapOrder {
        uint16 swapperId;
        bytes data;
        address inputToken;
        address outputToken;
        uint256 inputAmount;
        uint256 minOutputAmount;
    }

    function swap(SwapOrder calldata order) external returns (uint256);
}

interface IOracle {
    function price() external view returns (uint256);
}

/// A swap-based Morpho loop. The flash loan callbacks are FLASHLOAN_MANAGEMENT instructions.
/// @custom:protocol morpho
abstract contract MorphoLoopSwap is MakinaPosition {
    IMorpho internal immutable MORPHO;
    Id internal immutable MARKET;
    IERC20 internal immutable COLLATERAL;
    IERC20 internal immutable LOAN;
    IOracle internal immutable ORACLE;
    ISwapModule internal immutable SWAP_MODULE;
    IFlashloanAggregator internal immutable FLASH_LOAN_AGGREGATOR;

    constructor(
        IMorpho morpho,
        Id market,
        IERC20 collateral,
        IERC20 loan,
        IOracle oracle,
        ISwapModule swapModule,
        IFlashloanAggregator flashLoanAggregator
    ) {
        MORPHO = morpho;
        MARKET = market;
        COLLATERAL = collateral;
        LOAN = loan;
        ORACLE = oracle;
        SWAP_MODULE = swapModule;
        FLASH_LOAN_AGGREGATOR = flashLoanAggregator;
    }

    /// @custom:management
    /// @custom:protocol makina-flashloan
    /// @custom:affected LOAN
    /// @param flash_loan_token The token to flash loan.
    /// @param flash_loan_amount The amount of tokens to flash loan.
    /// @param flash_loan_data Additional data for the flash loan request.
    /// @param flash_loan_venue Where to take the FL from. It is a makina-core enum. Morpho is 3.
    function flashloanRequest(
        address flash_loan_token,
        uint256 flash_loan_amount,
        bytes calldata flash_loan_data,
        uint8 flash_loan_venue
    ) external {
        FLASH_LOAN_AGGREGATOR.requestFlashloan(
            IFlashloanAggregator.FlashloanRequest(flash_loan_venue, flash_loan_data, flash_loan_token, flash_loan_amount)
        );
    }

    /// @custom:flashloan
    /// @custom:affected LOAN
    /// @param swap_data Swap data for loan token -> collateral token conversion.
    /// @param flash_loan_amount The amount of the flash loan to borrow from Morpho to repay.
    function loopIn(SwapData calldata swap_data, uint256 flash_loan_amount) external {
        LOAN.approve(address(SWAP_MODULE), swap_data.inputAmount);
        uint256 collateralAmount = SWAP_MODULE.swap(
            ISwapModule.SwapOrder(
                swap_data.swapperId,
                swap_data.data,
                address(LOAN),
                address(COLLATERAL),
                swap_data.inputAmount,
                swap_data.minOutputAmount
            )
        );
        COLLATERAL.approve(address(MORPHO), collateralAmount);
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        MORPHO.supplyCollateral(params, collateralAmount, CALIBER, "");
        MORPHO.borrow(params, flash_loan_amount, 0, CALIBER, CALIBER);
    }

    /// @custom:flashloan
    /// @custom:affected LOAN
    /// @param repay_amount The amount of loan token to repay to Morpho.
    /// @param withdraw_amount The amount of collateral token to withdraw from Morpho.
    /// @param swap_data Swap data for collateral token -> loan token conversion.
    function loopOut(uint256 repay_amount, uint256 withdraw_amount, SwapData calldata swap_data) external {
        LOAN.approve(address(MORPHO), repay_amount);
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        MORPHO.repay(params, repay_amount, 0, CALIBER, "");
        MORPHO.withdrawCollateral(params, withdraw_amount, CALIBER, CALIBER);
        COLLATERAL.approve(address(SWAP_MODULE), swap_data.inputAmount);
        SWAP_MODULE.swap(
            ISwapModule.SwapOrder(
                swap_data.swapperId,
                swap_data.data,
                address(COLLATERAL),
                address(LOAN),
                swap_data.inputAmount,
                swap_data.minOutputAmount
            )
        );
    }

    /// @custom:flashloan
    /// @custom:affected LOAN
    /// @param swap_data Swap data for collateral token -> loan token conversion. inputAmount should match the full collateral.
    function closeLoop(SwapData calldata swap_data) external {
        Position memory p = MORPHO.position(MARKET, CALIBER);
        uint256 borrowShares = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(p), 1);
        uint256 collateral = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(p), 2);
        LOAN.approve(address(MORPHO), type(uint256).max);
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        MORPHO.repay(params, 0, borrowShares, CALIBER, "");
        LOAN.approve(address(MORPHO), 0);
        MORPHO.withdrawCollateral(params, collateral, CALIBER, CALIBER);
        COLLATERAL.approve(address(SWAP_MODULE), swap_data.inputAmount);
        SWAP_MODULE.swap(
            ISwapModule.SwapOrder(
                swap_data.swapperId,
                swap_data.data,
                address(COLLATERAL),
                address(LOAN),
                swap_data.inputAmount,
                swap_data.minOutputAmount
            )
        );
    }

    /// @custom:management
    /// @custom:affected LOAN
    /// @param swap_data Swap data for loan token -> collateral token conversion.
    function addCollateral(SwapData calldata swap_data) external {
        LOAN.approve(address(SWAP_MODULE), swap_data.inputAmount);
        uint256 collateralAmount = SWAP_MODULE.swap(
            ISwapModule.SwapOrder(
                swap_data.swapperId,
                swap_data.data,
                address(LOAN),
                address(COLLATERAL),
                swap_data.inputAmount,
                swap_data.minOutputAmount
            )
        );
        COLLATERAL.approve(address(MORPHO), collateralAmount);
        MORPHO.supplyCollateral(MORPHO.idToMarketParams(MARKET), collateralAmount, CALIBER, "");
    }

    /// @custom:management
    /// @custom:affected LOAN
    /// @param amount_to_borrow The amount to borrow from the market
    function borrow(uint256 amount_to_borrow) external {
        MORPHO.borrow(MORPHO.idToMarketParams(MARKET), amount_to_borrow, 0, CALIBER, CALIBER);
    }

    /// @custom:management
    /// @custom:affected LOAN
    /// @param amount_to_repay The amount of loan token to repay
    /// @custom:slot amount_to_repay amount(LOAN)
    function repayAsset(uint256 amount_to_repay) external {
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        LOAN.approve(address(MORPHO), amount_to_repay);
        MORPHO.repay(params, amount_to_repay, 0, CALIBER, "");
    }

    /// @custom:management
    /// @custom:affected LOAN
    /// @param withdraw_amount The amount of collateral token to withdraw from Morpho.
    /// @param swap_data Swap data for collateral token -> loan token conversion.
    function withdrawCollateral(uint256 withdraw_amount, SwapData calldata swap_data) external {
        MarketParams memory params = MORPHO.idToMarketParams(MARKET);
        MORPHO.withdrawCollateral(params, withdraw_amount, CALIBER, CALIBER);
        COLLATERAL.approve(address(SWAP_MODULE), swap_data.inputAmount);
        SWAP_MODULE.swap(
            ISwapModule.SwapOrder(
                swap_data.swapperId,
                swap_data.data,
                address(COLLATERAL),
                params.loanToken,
                swap_data.inputAmount,
                swap_data.minOutputAmount
            )
        );
    }

    /// @custom:accounting
    /// @custom:affected LOAN
    function accountEquity() external view returns (uint256, uint256) {
        Position memory p = MORPHO.position(MARKET, CALIBER);
        // Explicit extraction keeps the blueprint's order: collateral (field 2) before borrow
        // shares (field 1), and total borrow shares (field 3) before total borrow assets (field 2).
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
