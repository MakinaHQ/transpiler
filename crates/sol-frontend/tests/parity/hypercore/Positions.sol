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

IERC20 constant USDC = IERC20(0xb88339CB7199b77E23DB6E890353E22632Ba630f);
ICoreDepositWallet constant CORE_DEPOSIT_WALLET = ICoreDepositWallet(0x6B9E773128f453f5c2C60935Ee2DE2CBc5390A24);

/// @notice Hyperliquid HyperCore account - USDC
/// @custom:id 66015605233508286763273583096994837956009790970398684958299681922472331762925
/// @custom:group 0
/// @custom:label USDC
/// @custom:protocol hyperliquid
contract HypercoreUsdc is Machine {
    address internal constant SAFE = 0x7e6ecf5D4bB7e7fb59155c8ddA9531bf8fADA77f;
    address internal constant API_WALLET = 0x16a06c4B355505a4FefEA13598d2D8e50e8db1eD;
    uint8 internal constant STANDARD = 1;
    uint8 internal constant UNIFIED = 2;
    uint8 internal constant PORTFOLIO_MARGIN = 3;

    /// @custom:management
    /// @custom:affected none
    /// @custom:label USDC - deposit to the Safe's HyperCore perp
    /// @param usdc_amount USDC amount on HyperEVM, 6 decimals (1 USDC = 1000000). Credited to the recipient's HyperCore perp balance (perp USD, also 6 decimals) a few seconds after the block. A new HyperCore account pays a 1 USDC activation fee out of its first deposit and cannot send CoreWriter actions before that: deposit more than 1 USDC the first time
    function depositUsdcForPerp(uint256 usdc_amount) external {
        USDC.approve(address(CORE_DEPOSIT_WALLET), usdc_amount);
        CORE_DEPOSIT_WALLET.depositFor(SAFE, usdc_amount, 0);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:label USDC - withdraw from HyperCore spot to the Safe
    /// @param amount USDC amount in HyperCore spot wei, 8 decimals (1 USDC = 100000000), NOT the 6 decimals of HyperEVM USDC or perp USD. Use a multiple of 100: HyperEVM USDC has 2 fewer decimals, and the Safe receives amount / 100 there. Taken from the Safe's spot balance, so in standard mode move perp USDC to spot first. HyperCore also charges 200k gas at the next HyperEVM block's base fee in the Safe's spot HYPE: keep a little HYPE in spot
    function withdrawUsdcToEvm(uint256 amount) external {
        bytes memory action = ENCODER.sendAsset(
            USDC_SYSTEM_ADDRESS, address(0), type(uint32).max, type(uint32).max, uint64(0), amount
        );
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:label API wallet - register 0x16a06c4B355505a4FefEA13598d2D8e50e8db1eD
    /// @param name Typed exactly as "<name> valid_until <expiry>", e.g. "operator valid_until 1811782042445": <name> up to 16 characters, <expiry> in Unix MILLISECONDS (13 digits), at most 180 days ahead or HyperCore drops it. A name in use replaces that slot's wallet. Renewing the same wallet: wait until it has signed nothing for 2 days, or use a new key
    function setApiWallet(string calldata name) external {
        bytes memory action = ENCODER.hlAddApiWallet_6025dbe3cc(API_WALLET, name);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:label API wallet - revoke by name
    /// @param name Name of the API wallet to revoke as in extraAgents, without valid_until, e.g. "operator" ("" for the unnamed slot). Then check that its userRole is missing
    function revokeApiWallet(string calldata name) external {
        bytes memory action = ENCODER.hlAddApiWallet_6025dbe3cc(address(0), name);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:label USDC - transfer from HyperCore perp to spot
    /// @param amount USDC amount in perp USD units, 6 decimals (1 USDC = 1000000), like HyperEVM USDC but NOT the 8-decimal spot wei a withdrawal takes (1 USDC = 100000000 there). Stays in the Safe's own account. Standard account mode only: a unified or portfolio-margin account has one USDC balance and HyperCore drops the transfer
    function transferUsdcPerpToSpot(uint256 amount) external {
        bytes memory action = ENCODER.usdClassTransfer(amount, false);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:label USDC - transfer from HyperCore spot to perp
    /// @param amount USDC amount in perp USD units, 6 decimals (1 USDC = 1000000), like HyperEVM USDC but NOT the 8-decimal spot wei a withdrawal takes (1 USDC = 100000000 there). Stays in the Safe's own account. Standard account mode only: a unified or portfolio-margin account has one USDC balance and HyperCore drops the transfer
    function transferUsdcSpotToPerp(uint256 amount) external {
        bytes memory action = ENCODER.usdClassTransfer(amount, true);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:action set_abstraction
    /// @custom:label Account mode - standard (disabled)
    function setAbstractionStandard() external {
        bytes memory action = ENCODER.hlSetAbstraction_240425c5ca(SAFE, STANDARD);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:action set_abstraction
    /// @custom:label Account mode - unified account
    function setAbstractionUnified() external {
        bytes memory action = ENCODER.hlSetAbstraction_240425c5ca(SAFE, UNIFIED);
        CORE_WRITER.sendRawAction(action);
    }

    /// @custom:management
    /// @custom:affected none
    /// @custom:action set_abstraction
    /// @custom:label Account mode - portfolio margin
    function setAbstractionPortfolioMargin() external {
        bytes memory action = ENCODER.hlSetAbstraction_240425c5ca(SAFE, PORTFOLIO_MARGIN);
        CORE_WRITER.sendRawAction(action);
    }
}
