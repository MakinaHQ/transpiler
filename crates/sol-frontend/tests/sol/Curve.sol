// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

interface ICurveStableSwapNG {
    function add_liquidity(uint256[] calldata amounts, uint256 minMintAmount) external returns (uint256);
    function remove_liquidity(uint256 amount, uint256[] calldata minAmounts, address receiver)
        external
        returns (uint256[] memory);
    function price_oracle(uint256 i) external view returns (uint256);
    function get_virtual_price() external view returns (uint256);
}

interface ICurveGauge {
    function deposit(uint256 amount) external;
    function withdraw(uint256 amount, bool claimRewards) external;
    function balanceOf(address account) external view returns (uint256);
    function claim_rewards() external;
}

interface ICurveMinter {
    function mint(address gauge) external;
}

/// A two-element `uint256[]`: Solidity has no dynamic array literals.
/// @custom:array
function pair(uint256 a, uint256 b) pure returns (uint256[] memory list) {
    list = new uint256[](2);
    list[0] = a;
    list[1] = b;
}

/// A two-coin Curve stable-ng pool staked in its gauge: instructions/curve-v7.yaml.
/// @custom:protocol curve
/// @custom:position-tokens POOL
abstract contract CurveV7 is MakinaPosition {
    uint256 internal constant WAD = 1000000000000000000;

    IERC20 internal immutable TOKEN_A;
    IERC20 internal immutable TOKEN_B;
    ICurveStableSwapNG internal immutable POOL;
    ICurveGauge internal immutable GAUGE;
    uint256 internal immutable COIN0_SCALE;
    ICurveMinter internal immutable MINTER;

    constructor(
        IERC20 tokenA,
        IERC20 tokenB,
        ICurveStableSwapNG pool,
        ICurveGauge gauge,
        uint256 coin0Scale,
        ICurveMinter minter
    ) {
        TOKEN_A = tokenA;
        TOKEN_B = tokenB;
        POOL = pool;
        GAUGE = gauge;
        COIN0_SCALE = coin0Scale;
        MINTER = minter;
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param amount_tokena The amount of token A to deposit
    /// @param amount_tokenb The amount of token B to deposit
    /// @param min_mint_amount The minimum amount of LP tokens to receive
    /// @custom:slot amount_tokena amount(TOKEN_A)
    /// @custom:slot amount_tokenb amount(TOKEN_B)
    /// @custom:slot min_mint_amount amount(POOL)
    function deposit(uint256 amount_tokena, uint256 amount_tokenb, uint256 min_mint_amount) external {
        TOKEN_A.approve(address(POOL), amount_tokena);
        TOKEN_B.approve(address(POOL), amount_tokenb);
        uint256 lp = POOL.add_liquidity(pair(amount_tokena, amount_tokenb), min_mint_amount);
        IERC20(address(POOL)).approve(address(GAUGE), lp);
        GAUGE.deposit(lp);
    }

    /// @custom:accounting
    /// @custom:affected TOKEN_A
    function accountInCoin0() external view returns (uint256, uint256) {
        uint256 gaugeBalance = GAUGE.balanceOf(CALIBER);
        uint256 minPrice = MATH.min(POOL.price_oracle(0), WAD);
        uint256 lpPrice = MATH.mulDiv(minPrice, POOL.get_virtual_price(), WAD);
        uint256 lpValue = MATH.mulDiv(gaugeBalance, lpPrice, WAD);
        return (MATH.mulDiv(lpValue, COIN0_SCALE, WAD), type(uint256).max);
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param amount_to_withdraw The amount of LP tokens to withdraw from the gauge
    /// @param min_token_a Minimum amount of token A to receive
    /// @param min_token_b Minimum amount of token B to receive
    /// @custom:slot amount_to_withdraw amount(POOL)
    function withdrawBalanced(uint256 amount_to_withdraw, uint256 min_token_a, uint256 min_token_b) external {
        GAUGE.withdraw(amount_to_withdraw, true);
        POOL.remove_liquidity(amount_to_withdraw, pair(min_token_a, min_token_b), CALIBER);
    }

    /// @custom:management
    /// @custom:affected TOKEN_A, TOKEN_B
    /// @param bps_to_withdraw The percentage of gauge position to withdraw, in basis points (10000 bps = 100%)
    /// @param min_token_a Minimum amount of token A to receive
    /// @param min_token_b Minimum amount of token B to receive
    function withdrawBalancedRelative(uint256 bps_to_withdraw, uint256 min_token_a, uint256 min_token_b) external {
        uint256 amount = MATH.mulDiv(GAUGE.balanceOf(CALIBER), bps_to_withdraw, 10000);
        GAUGE.withdraw(amount, true);
        POOL.remove_liquidity(amount, pair(min_token_a, min_token_b), CALIBER);
    }

    /// @custom:harvest
    /// @custom:affected none
    function harvest() external {
        GAUGE.claim_rewards();
    }

    /// @custom:harvest
    /// @custom:affected none
    function harvestFromMinter() external {
        MINTER.mint(address(GAUGE));
    }
}
