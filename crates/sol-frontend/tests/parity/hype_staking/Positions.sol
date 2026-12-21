// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IERC20, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {CORE_WRITER, USDC_SYSTEM_ADDRESS, ICalldataEncoder, ICoreDepositWallet} from "../../sol/Hyperliquid.sol";

/// meccanico-prop hyperevm config. The Safe holds the positions; no caliber helper is used.
abstract contract Machine is
    MakinaPosition(
        0x7e6ecf5D4bB7e7fb59155c8ddA9531bf8fADA77f, ICaliberHelper(address(0)), IUnsignedMath(address(0))
    )
{}

ICalldataEncoder constant ENCODER = ICalldataEncoder(0x6843d773eE6D6F173428EEa127b5a16E09cB041b);

/// @notice Hyperliquid HyperCore staking - HYPE
/// @custom:id 19851144824312370607092498205907629695224274673218718687635366005313099626978
/// @custom:group 0
/// @custom:label HYPE staking
/// @custom:protocol hyperliquid
contract HypeStaking is Machine {
    /// @custom:management
    /// @custom:affected none
    /// @custom:label HYPE - stake from HyperCore spot
    /// @param amount HYPE wei on HyperCore, 8 decimals (1 HYPE = 100000000, not 18 decimals). From spot HYPE to the staking balance
    function stakeHype(uint256 amount) external {
        bytes memory action = ENCODER.stakingDeposit(amount);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:label HYPE - delegate to a validator
    /// @param validator The `validator` address from the info API's validatorSummaries (not its signer). Pick an active, unjailed one
    /// @param amount HYPE wei on HyperCore, 8 decimals (1 HYPE = 100000000, not 18 decimals). From the undelegated staking balance (stake first). Locked 1 day
    function delegateHype(address validator, uint256 amount) external {
        bytes memory action = ENCODER.tokenDelegate(validator, amount, false);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:label HYPE - undelegate from a validator
    /// @param validator The `validator` address from the info API's validatorSummaries (not its signer). Pick an active, unjailed one
    /// @param amount HYPE wei on HyperCore, 8 decimals (1 HYPE = 100000000, not 18 decimals). Back to the staking balance, at least 1 day after delegating; rewards included
    function undelegateHype(address validator, uint256 amount) external {
        bytes memory action = ENCODER.tokenDelegate(validator, amount, true);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:label HYPE - unstake to HyperCore spot (7 days)
    /// @param amount HYPE wei on HyperCore, 8 decimals (1 HYPE = 100000000, not 18 decimals). Undelegated balance only. Reaches spot after 7 days; at most 5 pending
    function unstakeHype(uint256 amount) external {
        bytes memory action = ENCODER.stakingWithdraw(amount);
        CORE_WRITER.sendRawAction(action);
    }
}
