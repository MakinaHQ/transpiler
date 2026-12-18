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

/// @notice Hyperliquid HyperCore sub-account - hype-pm-trade
/// @custom:id 106608243906614315608925496614346629649703471297508499298987770276327656402278
/// @custom:group 0
/// @custom:label hype-pm-trade
/// @custom:protocol hyperliquid
contract HypePmTrade is Machine {
    address internal constant SAFE = 0x7e6ecf5D4bB7e7fb59155c8ddA9531bf8fADA77f;
    address internal constant SUB_ACCOUNT = 0x97e48FF12Ceafd5Ac038A5ae2b924c983B5123D6;
    uint8 internal constant STANDARD = 1;
    uint8 internal constant UNIFIED = 2;
    uint8 internal constant PORTFOLIO_MARGIN = 3;

    /// @custom:management
    /// @custom:affected none
    /// @param amount USDC in HyperCore spot wei, 8 decimals (1 USDC = 100000000), not 6. From the Safe's spot balance; under portfolio margin USDC reads 0 in spot until withdrawn from supply (borrowLend)
    function sendUsdcToSubaccount(uint256 amount) external {
        bytes memory action =
            ENCODER.sendAsset(SUB_ACCOUNT, address(0), type(uint32).max, type(uint32).max, uint64(0), amount);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @param amount USDC in HyperCore spot wei, 8 decimals (1 USDC = 100000000), not 6. From the sub-account's spot balance; under portfolio margin USDC reads 0 in spot until withdrawn from supply (borrowLend)
    function sendUsdcFromSubaccount(uint256 amount) external {
        bytes memory action =
            ENCODER.sendAsset(SAFE, SUB_ACCOUNT, type(uint32).max, type(uint32).max, uint64(0), amount);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @param amount HYPE in HyperCore wei, 8 decimals (1 HYPE = 100000000), not 18. From the Safe's spot balance
    function sendHypeToSubaccount(uint256 amount) external {
        bytes memory action =
            ENCODER.sendAsset(SUB_ACCOUNT, address(0), type(uint32).max, type(uint32).max, uint64(150), amount);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @param amount HYPE in HyperCore wei, 8 decimals (1 HYPE = 100000000), not 18. From the sub-account's spot balance
    function sendHypeFromSubaccount(uint256 amount) external {
        bytes memory action =
            ENCODER.sendAsset(SAFE, SUB_ACCOUNT, type(uint32).max, type(uint32).max, uint64(150), amount);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:action set_abstraction
    /// @custom:label hype-pm-trade - account mode standard
    function setAbstractionStandard() external {
        bytes memory action = ENCODER.hlSetAbstraction_240425c5ca(SUB_ACCOUNT, STANDARD);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:action set_abstraction
    /// @custom:label hype-pm-trade - account mode unified
    function setAbstractionUnified() external {
        bytes memory action = ENCODER.hlSetAbstraction_240425c5ca(SUB_ACCOUNT, UNIFIED);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:action set_abstraction
    /// @custom:label hype-pm-trade - account mode portfolio margin
    function setAbstractionPortfolioMargin() external {
        bytes memory action = ENCODER.hlSetAbstraction_240425c5ca(SUB_ACCOUNT, PORTFOLIO_MARGIN);
        CORE_WRITER.sendRawAction(action);
    }
}
