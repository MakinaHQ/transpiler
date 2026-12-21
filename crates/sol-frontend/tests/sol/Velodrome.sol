// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";
import {IClGauge, INftManager, ISwapRouter} from "./Aerodrome.sol";

interface IVelodromePool {
    struct Slot0 {
        uint160 sqrtPriceX96;
        int24 tick;
        uint16 observationIndex;
        uint16 observationCardinality;
        uint16 observationCardinalityNext;
        bool unlocked;
    }

    function token0() external view returns (address);
    function token1() external view returns (address);
    function tickSpacing() external view returns (int24);
    function slot0() external view returns (Slot0 memory);
    function observe(uint32[] calldata secondsAgos)
        external
        view
        returns (int56[] memory tickCumulatives, uint160[] memory secondsPerLiquidityCumulativeX128s);
}

/// Returns word `index` of ABI-encoded data.
interface IBytes32Helper {
    function getTupleWord(bytes calldata data, uint256 index) external pure returns (uint256);
    /// @custom:selector getTupleWord(bytes,uint256)
    function getTupleWordSigned(bytes calldata data, uint256 index) external pure returns (int256);
}

interface ISignedMath {
    function sub(int256 a, int256 b) external pure returns (int256);
    function div(int256 a, int256 b) external pure returns (int256);
    function abs(int256 a) external pure returns (uint256);
}

interface IComparisons {
    function gt(uint256 a, uint256 b) external pure returns (bool);
}

interface IRevertIf {
    function revertIfTrue(bool value) external pure;
}

/// @custom:array
function secondsAgos(uint32 a, uint32 b) pure returns (uint32[] memory list) {
    list = new uint32[](2);
    list[0] = a;
    list[1] = b;
}

/// Velodrome Slipstream concentrated liquidity held by a Safe (`CALIBER`), one NFT per
/// `token_id` slot. Swaps revert when the post-swap tick strays from the TWAP tick.
/// @custom:protocol velodrome
abstract contract VelodromeCl is MakinaPosition {
    IVelodromePool internal immutable POOL;
    IClGauge internal immutable GAUGE;
    ISwapRouter internal immutable SWAP_ROUTER;
    INftManager internal immutable NFT_MANAGER;
    IERC20 internal immutable TOKEN_A;
    IERC20 internal immutable TOKEN_B;
    uint32 internal immutable TWAP_WINDOW;
    int256 internal immutable TWAP_WINDOW_SIGNED;
    uint256 internal immutable MAX_TWAP_DEVIATION_TICKS;
    IBytes32Helper internal immutable BYTES32_HELPER;
    ISignedMath internal immutable SIGNED_MATH;
    IComparisons internal immutable UNSIGNED_MATH;
    IRevertIf internal immutable BOOLEAN_HELPER;

    constructor(
        IVelodromePool pool,
        IClGauge gauge,
        ISwapRouter swapRouter,
        INftManager nftManager,
        IERC20 tokenA,
        IERC20 tokenB,
        uint32 twapWindow,
        int256 twapWindowSigned,
        uint256 maxTwapDeviationTicks,
        IBytes32Helper bytes32Helper,
        ISignedMath signedMath,
        IComparisons unsignedMath,
        IRevertIf booleanHelper
    ) {
        POOL = pool;
        GAUGE = gauge;
        SWAP_ROUTER = swapRouter;
        NFT_MANAGER = nftManager;
        TOKEN_A = tokenA;
        TOKEN_B = tokenB;
        TWAP_WINDOW = twapWindow;
        TWAP_WINDOW_SIGNED = twapWindowSigned;
        MAX_TWAP_DEVIATION_TICKS = maxTwapDeviationTicks;
        BYTES32_HELPER = bytes32Helper;
        SIGNED_MATH = signedMath;
        UNSIGNED_MATH = unsignedMath;
        BOOLEAN_HELPER = booleanHelper;
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param desired_amount_token_a Amount of token A (= pool token0) to deposit
    /// @param min_amount_token_a Minimum amount of token A to deposit (slippage bound)
    /// @param desired_amount_token_b Amount of token B (= pool token1) to deposit
    /// @param min_amount_token_b Minimum amount of token B to deposit (slippage bound)
    /// @param tick_lower Lower tick of the range (must be a multiple of the pool's tickSpacing)
    /// @param tick_upper Upper tick of the range (must be a multiple of the pool's tickSpacing)
    function mintClAndStake(
        uint256 desired_amount_token_a,
        uint256 min_amount_token_a,
        uint256 desired_amount_token_b,
        uint256 min_amount_token_b,
        int24 tick_lower,
        int24 tick_upper
    ) external {
        TOKEN_A.approve(address(NFT_MANAGER), desired_amount_token_a);
        TOKEN_B.approve(address(NFT_MANAGER), desired_amount_token_b);
        address token0 = POOL.token0();
        address token1 = POOL.token1();
        int24 tickSpacing = POOL.tickSpacing();
        INftManager.MintReceipt memory receipt = NFT_MANAGER.mint(
            INftManager.MintParams(
                token0,
                token1,
                tickSpacing,
                tick_lower,
                tick_upper,
                desired_amount_token_a,
                desired_amount_token_b,
                min_amount_token_a,
                min_amount_token_b,
                CALIBER,
                type(uint256).max,
                uint160(0)
            )
        );
        uint256 tokenId = BYTES32_HELPER.getTupleWord(abi.encode(receipt), 0);
        NFT_MANAGER.approve(address(GAUGE), tokenId);
        GAUGE.deposit(tokenId);
    }

    /// @custom:harvest
    /// @custom:affected none
    /// @param token_id The staked position NFT id
    function harvest(uint256 token_id) external {
        GAUGE.getReward(token_id);
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param token_id The position NFT id
    /// @param liquidity Liquidity to burn — positions(token_id) word 7 for a full exit
    /// @param min_amount_token_a Minimum amount of token A (= pool token0) to receive (slippage bound)
    /// @param min_amount_token_b Minimum amount of token B (= pool token1) to receive (slippage bound)
    function unstakeAndWithdrawCl(
        uint256 token_id,
        uint128 liquidity,
        uint256 min_amount_token_a,
        uint256 min_amount_token_b
    ) external {
        GAUGE.withdraw(token_id);
        NFT_MANAGER.decreaseLiquidity(
            INftManager.DecreaseLiquidityParams(
                token_id, liquidity, min_amount_token_a, min_amount_token_b, type(uint256).max
            )
        );
        NFT_MANAGER.collect(INftManager.CollectParams(token_id, CALIBER, type(uint128).max, type(uint128).max));
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param desired_amount_token_a Amount of token A (= pool token0) to deposit
    /// @param min_amount_token_a Minimum amount of token A to deposit (slippage bound)
    /// @param desired_amount_token_b Amount of token B (= pool token1) to deposit
    /// @param min_amount_token_b Minimum amount of token B to deposit (slippage bound)
    /// @param tick_lower Lower tick of the range (must be a multiple of the pool's tickSpacing)
    /// @param tick_upper Upper tick of the range (must be a multiple of the pool's tickSpacing)
    function mintCl(
        uint256 desired_amount_token_a,
        uint256 min_amount_token_a,
        uint256 desired_amount_token_b,
        uint256 min_amount_token_b,
        int24 tick_lower,
        int24 tick_upper
    ) external {
        TOKEN_A.approve(address(NFT_MANAGER), desired_amount_token_a);
        TOKEN_B.approve(address(NFT_MANAGER), desired_amount_token_b);
        address token0 = POOL.token0();
        address token1 = POOL.token1();
        int24 tickSpacing = POOL.tickSpacing();
        NFT_MANAGER.mint(
            INftManager.MintParams(
                token0,
                token1,
                tickSpacing,
                tick_lower,
                tick_upper,
                desired_amount_token_a,
                desired_amount_token_b,
                min_amount_token_a,
                min_amount_token_b,
                CALIBER,
                type(uint256).max,
                uint160(0)
            )
        );
    }

    /// @custom:harvest
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param token_id The position NFT id
    function collectFees(uint256 token_id) external {
        NFT_MANAGER.collect(INftManager.CollectParams(token_id, CALIBER, type(uint128).max, type(uint128).max));
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param token_id The position NFT id
    /// @param liquidity Liquidity to burn — positions(token_id) word 7 for a full exit
    /// @param min_amount_token_a Minimum amount of token A (= pool token0) to receive (slippage bound)
    /// @param min_amount_token_b Minimum amount of token B (= pool token1) to receive (slippage bound)
    function withdrawCl(uint256 token_id, uint128 liquidity, uint256 min_amount_token_a, uint256 min_amount_token_b)
        external
    {
        NFT_MANAGER.decreaseLiquidity(
            INftManager.DecreaseLiquidityParams(
                token_id, liquidity, min_amount_token_a, min_amount_token_b, type(uint256).max
            )
        );
        NFT_MANAGER.collect(INftManager.CollectParams(token_id, CALIBER, type(uint128).max, type(uint128).max));
    }

    /// @custom:management
    /// @custom:affected none
    /// @param token_id The position NFT id, currently held unstaked by the Safe
    function stake(uint256 token_id) external {
        NFT_MANAGER.approve(address(GAUGE), token_id);
        GAUGE.deposit(token_id);
    }

    /// @custom:management
    /// @custom:affected none
    /// @param token_id The position NFT id, currently staked in the gauge
    function unstake(uint256 token_id) external {
        GAUGE.withdraw(token_id);
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param amount_in Maximum amount of pool token0 to spend, in its smallest units
    /// @param min_amount_out Minimum pool token1 to receive; derive a nonzero floor from a current quote
    function swapAToB(uint256 amount_in, uint256 min_amount_out) external {
        address token0 = POOL.token0();
        address token1 = POOL.token1();
        int24 tickSpacing = POOL.tickSpacing();
        TOKEN_A.approve(address(SWAP_ROUTER), amount_in);
        SWAP_ROUTER.exactInputSingle(
            ISwapRouter.ExactInputSingleParams(
                token0, token1, tickSpacing, CALIBER, type(uint256).max, amount_in, min_amount_out, uint160(0)
            )
        );
        // Revert unless |post-swap tick - TWAP tick| <= MAX_TWAP_DEVIATION_TICKS.
        IVelodromePool.Slot0 memory s = POOL.slot0();
        int256 tickAfter = BYTES32_HELPER.getTupleWordSigned(abi.encode(s), 1);
        (int56[] memory ticks, uint160[] memory perLiquidity) = POOL.observe(secondsAgos(TWAP_WINDOW, uint32(0)));
        int256 then = BYTES32_HELPER.getTupleWordSigned(abi.encode(ticks, perLiquidity), 3);
        int256 now_ = BYTES32_HELPER.getTupleWordSigned(abi.encode(ticks, perLiquidity), 4);
        int256 delta = SIGNED_MATH.sub(now_, then);
        int256 twapTick = SIGNED_MATH.div(delta, TWAP_WINDOW_SIGNED);
        int256 deviation = SIGNED_MATH.sub(tickAfter, twapTick);
        uint256 deviationAbs = SIGNED_MATH.abs(deviation);
        bool beyond = UNSIGNED_MATH.gt(deviationAbs, MAX_TWAP_DEVIATION_TICKS);
        BOOLEAN_HELPER.revertIfTrue(beyond);
        TOKEN_A.approve(address(SWAP_ROUTER), 0);
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param amount_in Maximum amount of pool token1 to spend, in its smallest units
    /// @param min_amount_out Minimum pool token0 to receive; derive a nonzero floor from a current quote
    function swapBToA(uint256 amount_in, uint256 min_amount_out) external {
        address token0 = POOL.token0();
        address token1 = POOL.token1();
        int24 tickSpacing = POOL.tickSpacing();
        TOKEN_B.approve(address(SWAP_ROUTER), amount_in);
        SWAP_ROUTER.exactInputSingle(
            ISwapRouter.ExactInputSingleParams(
                token1, token0, tickSpacing, CALIBER, type(uint256).max, amount_in, min_amount_out, uint160(0)
            )
        );
        // Revert unless |post-swap tick - TWAP tick| <= MAX_TWAP_DEVIATION_TICKS.
        IVelodromePool.Slot0 memory s = POOL.slot0();
        int256 tickAfter = BYTES32_HELPER.getTupleWordSigned(abi.encode(s), 1);
        (int56[] memory ticks, uint160[] memory perLiquidity) = POOL.observe(secondsAgos(TWAP_WINDOW, uint32(0)));
        int256 then = BYTES32_HELPER.getTupleWordSigned(abi.encode(ticks, perLiquidity), 3);
        int256 now_ = BYTES32_HELPER.getTupleWordSigned(abi.encode(ticks, perLiquidity), 4);
        int256 delta = SIGNED_MATH.sub(now_, then);
        int256 twapTick = SIGNED_MATH.div(delta, TWAP_WINDOW_SIGNED);
        int256 deviation = SIGNED_MATH.sub(tickAfter, twapTick);
        uint256 deviationAbs = SIGNED_MATH.abs(deviation);
        bool beyond = UNSIGNED_MATH.gt(deviationAbs, MAX_TWAP_DEVIATION_TICKS);
        BOOLEAN_HELPER.revertIfTrue(beyond);
        TOKEN_B.approve(address(SWAP_ROUTER), 0);
    }
}
