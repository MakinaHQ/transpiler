// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

interface ICurveTwoCryptoPool {
    function add_liquidity(uint256[2] calldata amounts, uint256 minMintAmount) external returns (uint256);
    function remove_liquidity(uint256 amount, uint256[2] calldata minAmounts) external returns (uint256[2] memory);
    function price_oracle() external view returns (uint256);
    function get_virtual_price() external view returns (uint256);
}

interface IConvexBooster {
    function deposit(uint256 pid, uint256 amount, bool stake) external returns (bool);
}

interface IConvexRewards {
    function balanceOf(address account) external view returns (uint256);
    function withdrawAndUnwrap(uint256 amount, bool claim) external returns (bool);
    function getReward(address account, bool claimExtras) external returns (bool);
}

/// A two-coin Curve pool staked in Convex: instructions/convex-curve-v6.yaml.
/// @custom:protocol convex-curve
/// @custom:position-tokens POOL
abstract contract ConvexCurveV6 is MakinaPosition {
    uint256 internal constant WAD = 1000000000000000000;

    IERC20 internal immutable TOKEN_A;
    IERC20 internal immutable TOKEN_B;
    ICurveTwoCryptoPool internal immutable POOL;
    IConvexBooster internal immutable BOOSTER;
    uint256 internal immutable POOL_ID;
    IConvexRewards internal immutable REWARDS;
    uint256 internal immutable COIN0_SCALE;

    constructor(
        IERC20 tokenA,
        IERC20 tokenB,
        ICurveTwoCryptoPool pool,
        IConvexBooster booster,
        uint256 poolId,
        IConvexRewards rewards,
        uint256 coin0Scale
    ) {
        TOKEN_A = tokenA;
        TOKEN_B = tokenB;
        POOL = pool;
        BOOSTER = booster;
        POOL_ID = poolId;
        REWARDS = rewards;
        COIN0_SCALE = coin0Scale;
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param amount_tokena The amount of asset A to deposit in the Curve pool
    /// @param amount_tokenb The amount of asset B to deposit in the Curve pool
    /// @param min_mint_amount The minimum amount of LP tokens to receive from Curve
    /// @custom:slot amount_tokena amount(TOKEN_A)
    /// @custom:slot amount_tokenb amount(TOKEN_B)
    /// @custom:slot min_mint_amount amount(POOL)
    function deposit(uint256 amount_tokena, uint256 amount_tokenb, uint256 min_mint_amount) external {
        TOKEN_A.approve(address(POOL), amount_tokena);
        TOKEN_B.approve(address(POOL), amount_tokenb);
        uint256 lp = POOL.add_liquidity([amount_tokena, amount_tokenb], min_mint_amount);
        IERC20(address(POOL)).approve(address(BOOSTER), lp);
        BOOSTER.deposit(POOL_ID, lp, true);
    }

    /// @custom:accounting
    /// @custom:affected TOKEN_A
    function accountInCoin0() external view returns (uint256, uint256) {
        uint256 staked = REWARDS.balanceOf(CALIBER);
        uint256 minPrice = MATH.min(POOL.price_oracle(), WAD);
        uint256 lpPrice = MATH.mulDiv(minPrice, POOL.get_virtual_price(), WAD);
        uint256 lpValue = MATH.mulDiv(staked, lpPrice, WAD);
        return (MATH.mulDiv(lpValue, COIN0_SCALE, WAD), type(uint256).max);
    }

    /// @custom:harvest
    /// @custom:affected none
    function harvest() external {
        REWARDS.getReward(CALIBER, true);
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param amount_to_withdraw The amount of LP tokens to withdraw from Convex
    /// @param min_token_a Minimum amount of token A to receive
    /// @param min_token_b Minimum amount of token B to receive
    /// @custom:slot amount_to_withdraw amount(POOL)
    function withdrawBalanced(uint256 amount_to_withdraw, uint256 min_token_a, uint256 min_token_b) external {
        REWARDS.withdrawAndUnwrap(amount_to_withdraw, false);
        POOL.remove_liquidity(amount_to_withdraw, [min_token_a, min_token_b]);
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param bps_to_withdraw The percentage of LP tokens to withdraw from Convex, in basis points (bps), 10000 bps = 100%
    /// @param min_token_a Minimum amount of token A to receive (slippage protection)
    /// @param min_token_b Minimum amount of token B to receive (slippage protection)
    function withdrawBalancedRelative(uint256 bps_to_withdraw, uint256 min_token_a, uint256 min_token_b) external {
        uint256 amount = MATH.mulDiv(REWARDS.balanceOf(CALIBER), bps_to_withdraw, 10000);
        REWARDS.withdrawAndUnwrap(amount, false);
        POOL.remove_liquidity(amount, [min_token_a, min_token_b]);
    }
}
