// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IKeyValueStore} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

/// The caliber helper variant that reverts on demand and selects between two words.
interface IRevertableHelper {
    function eq(uint256 a, uint256 b) external pure returns (bool);
    function gt(uint256 a, uint256 b) external pure returns (bool);
    function revertIfFalse(bool value) external pure;
    function revertIfTrue(bool value) external pure;
    function blockTimestamp() external view returns (uint256);
    /// Selects between two words; this position only selects addresses.
    /// @custom:selector ifElse(bool,bytes32,bytes32)
    function ifElse(bool condition, address a, address b) external pure returns (address);
}

interface IClPool {
    function token0() external view returns (address);
    function token1() external view returns (address);
    function tickSpacing() external view returns (int24);
}

interface ISwapRouter {
    struct ExactInputSingleParams {
        address tokenIn;
        address tokenOut;
        int24 tickSpacing;
        address recipient;
        uint256 deadline;
        uint256 amountIn;
        uint256 amountOutMinimum;
        uint160 sqrtPriceLimitX96;
    }

    function exactInputSingle(ExactInputSingleParams calldata params) external;
}

interface INftManager {
    struct MintParams {
        address token0;
        address token1;
        int24 tickSpacing;
        int24 tickLower;
        int24 tickUpper;
        uint256 amount0Desired;
        uint256 amount1Desired;
        uint256 amount0Min;
        uint256 amount1Min;
        address recipient;
        uint256 deadline;
        uint160 sqrtPriceX96;
    }

    struct MintReceipt {
        uint256 tokenId;
        uint128 liquidity;
        uint256 amount0;
        uint256 amount1;
    }

    struct DecreaseLiquidityParams {
        uint256 tokenId;
        uint128 liquidity;
        uint256 amount0Min;
        uint256 amount1Min;
        uint256 deadline;
    }

    struct CollectParams {
        uint256 tokenId;
        address recipient;
        uint128 amount0Max;
        uint128 amount1Max;
    }

    function mint(MintParams calldata params) external returns (MintReceipt memory);
    function approve(address to, uint256 tokenId) external;
    function decreaseLiquidity(DecreaseLiquidityParams calldata params) external;
    function collect(CollectParams calldata params) external;
}

interface IClGauge {
    function deposit(uint256 tokenId) external;
    function withdraw(uint256 tokenId) external;
    function getReward(uint256 tokenId) external;
}

interface IAerodromeClHelper {
    struct PositionState {
        uint128 liquidity;
        uint160 currentPrice;
        uint160 lowerTickPrice;
        uint160 upperTickPrice;
    }

    struct Amounts {
        uint256 amountA;
        uint256 amountB;
    }

    function getPositionStateForTokenId(uint256 tokenId, address gauge) external view returns (PositionState memory);
    function getAmountsForLiquidity(uint160 current, uint160 lower, uint160 upper, uint128 liquidity)
        external
        view
        returns (Amounts memory);
}

/// A staked Aerodrome concentrated liquidity position. Its NFT id lives in the key-value store.
/// `CALIBER_HELPER` must be the revertable helper: struct field reads go through it.
/// @custom:protocol aerodrome
abstract contract AerodromeClStaked is MakinaPosition {
    IKeyValueStore internal immutable KV;
    bytes32 internal immutable NFT_ID_KEY;
    IRevertableHelper internal immutable HELPER;
    IERC20 internal immutable TOKEN_A;
    IERC20 internal immutable TOKEN_B;
    INftManager internal immutable NFT_MANAGER;
    IClPool internal immutable POOL;
    IClGauge internal immutable GAUGE;
    ISwapRouter internal immutable SWAP_ROUTER;
    IAerodromeClHelper internal immutable CL_HELPER;

    constructor(
        IKeyValueStore kv,
        bytes32 nftIdKey,
        IRevertableHelper helper,
        IERC20 tokenA,
        IERC20 tokenB,
        INftManager nftManager,
        IClPool pool,
        IClGauge gauge,
        ISwapRouter swapRouter,
        IAerodromeClHelper clHelper
    ) {
        KV = kv;
        NFT_ID_KEY = nftIdKey;
        HELPER = helper;
        TOKEN_A = tokenA;
        TOKEN_B = tokenB;
        NFT_MANAGER = nftManager;
        POOL = pool;
        GAUGE = gauge;
        SWAP_ROUTER = swapRouter;
        CL_HELPER = clHelper;
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param token_to_swap_0_or_1 Which token to swap (0 or 1)
    /// @param amount_to_swap Amount of token to swap
    /// @param min_amount_out_from_swap Minimum amount of token to receive from the swap
    /// @param desired_amount_token_a Amount of token A to deposit
    /// @param min_amount_token_a Minimum amount of token A to deposit
    /// @param desired_amount_token_b Amount of token B to deposit
    /// @param min_amount_token_b Minimum amount of token B to deposit
    /// @param tick_lower Lower tick for the position
    /// @param tick_upper Upper tick for the position
    function swapAndDepositClAndStake(
        uint256 token_to_swap_0_or_1,
        uint256 amount_to_swap,
        uint256 min_amount_out_from_swap,
        uint256 desired_amount_token_a,
        uint256 min_amount_token_a,
        uint256 desired_amount_token_b,
        uint256 min_amount_token_b,
        int24 tick_lower,
        int24 tick_upper
    ) external {
        uint256 existing = KV.get(NFT_ID_KEY);
        bool noPosition = HELPER.eq(existing, 0);
        HELPER.revertIfFalse(noPosition);
        uint256 timestamp = HELPER.blockTimestamp();
        address token0 = POOL.token0();
        address token1 = POOL.token1();
        bool invalid = HELPER.gt(token_to_swap_0_or_1, 1);
        HELPER.revertIfTrue(invalid);
        bool swapToken0 = HELPER.eq(token_to_swap_0_or_1, 0);
        address tokenIn = HELPER.ifElse(swapToken0, token0, token1);
        address tokenOut = HELPER.ifElse(swapToken0, token1, token0);
        int24 tickSpacing = POOL.tickSpacing();
        TOKEN_A.approve(address(SWAP_ROUTER), amount_to_swap);
        TOKEN_B.approve(address(SWAP_ROUTER), amount_to_swap);
        SWAP_ROUTER.exactInputSingle(
            ISwapRouter.ExactInputSingleParams(
                tokenIn, tokenOut, tickSpacing, CALIBER, timestamp, amount_to_swap, min_amount_out_from_swap, uint160(0)
            )
        );
        TOKEN_A.approve(address(SWAP_ROUTER), 0);
        TOKEN_B.approve(address(SWAP_ROUTER), 0);
        TOKEN_A.approve(address(NFT_MANAGER), desired_amount_token_a);
        TOKEN_B.approve(address(NFT_MANAGER), desired_amount_token_b);
        INftManager.MintReceipt memory receipt = NFT_MANAGER.mint(
            INftManager.MintParams(
                address(TOKEN_A),
                address(TOKEN_B),
                tickSpacing,
                tick_lower,
                tick_upper,
                desired_amount_token_a,
                desired_amount_token_b,
                min_amount_token_a,
                min_amount_token_b,
                CALIBER,
                timestamp,
                uint160(0)
            )
        );
        uint256 tokenId = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(receipt), 0);
        NFT_MANAGER.approve(address(GAUGE), tokenId);
        GAUGE.deposit(tokenId);
        KV.set(NFT_ID_KEY, bytes32(tokenId));
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param desired_amount_token_a Amount of token A to deposit
    /// @param min_amount_token_a Minimum amount of token A to deposit
    /// @param desired_amount_token_b Amount of token B to deposit
    /// @param min_amount_token_b Minimum amount of token B to deposit
    /// @param tick_lower Lower tick for the position
    /// @param tick_upper Upper tick for the position
    function depositClAndStake(
        uint256 desired_amount_token_a,
        uint256 min_amount_token_a,
        uint256 desired_amount_token_b,
        uint256 min_amount_token_b,
        int24 tick_lower,
        int24 tick_upper
    ) external {
        uint256 existing = KV.get(NFT_ID_KEY);
        bool noPosition = HELPER.eq(existing, 0);
        HELPER.revertIfFalse(noPosition);
        TOKEN_A.approve(address(NFT_MANAGER), desired_amount_token_a);
        TOKEN_B.approve(address(NFT_MANAGER), desired_amount_token_b);
        int24 tickSpacing = POOL.tickSpacing();
        uint256 timestamp = HELPER.blockTimestamp();
        INftManager.MintReceipt memory receipt = NFT_MANAGER.mint(
            INftManager.MintParams(
                address(TOKEN_A),
                address(TOKEN_B),
                tickSpacing,
                tick_lower,
                tick_upper,
                desired_amount_token_a,
                desired_amount_token_b,
                min_amount_token_a,
                min_amount_token_b,
                CALIBER,
                timestamp,
                uint160(0)
            )
        );
        uint256 tokenId = CALIBER_HELPER.extractElementFromStaticTuple(abi.encode(receipt), 0);
        NFT_MANAGER.approve(address(GAUGE), tokenId);
        GAUGE.deposit(tokenId);
        KV.set(NFT_ID_KEY, bytes32(tokenId));
    }

    /// @custom:accounting
    /// @custom:affected TOKEN_A, TOKEN_B
    function accountCl() external view returns (uint256, uint256, uint256) {
        uint256 tokenId = KV.get(NFT_ID_KEY);
        IAerodromeClHelper.PositionState memory s = CL_HELPER.getPositionStateForTokenId(tokenId, address(GAUGE));
        IAerodromeClHelper.Amounts memory amounts =
            CL_HELPER.getAmountsForLiquidity(s.currentPrice, s.lowerTickPrice, s.upperTickPrice, s.liquidity);
        return (amounts.amountA, amounts.amountB, type(uint256).max);
    }

    /// @custom:harvest
    /// @custom:affected none
    function harvest() external {
        uint256 tokenId = KV.get(NFT_ID_KEY);
        GAUGE.getReward(tokenId);
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    function unstakeAndWithdrawCl() external {
        uint256 tokenId = KV.get(NFT_ID_KEY);
        bool noPosition = HELPER.eq(tokenId, 0);
        HELPER.revertIfTrue(noPosition);
        GAUGE.withdraw(tokenId);
        IAerodromeClHelper.PositionState memory s = CL_HELPER.getPositionStateForTokenId(tokenId, address(GAUGE));
        IAerodromeClHelper.Amounts memory amounts =
            CL_HELPER.getAmountsForLiquidity(s.currentPrice, s.lowerTickPrice, s.upperTickPrice, s.liquidity);
        uint256 timestamp = HELPER.blockTimestamp();
        NFT_MANAGER.decreaseLiquidity(
            INftManager.DecreaseLiquidityParams(tokenId, s.liquidity, amounts.amountA, amounts.amountB, timestamp)
        );
        NFT_MANAGER.collect(INftManager.CollectParams(tokenId, CALIBER, type(uint128).max, type(uint128).max));
        KV.set(NFT_ID_KEY, bytes32(uint256(0)));
    }
}
