// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {ISpoke, AaveV4Reserve, AaveV4Supply} from "../../sol/AaveV4.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

ISpoke constant MAIN_CORE = ISpoke(0x94e7A5dCbE816e498b89aB752661904E2F56c485);

/// @notice AaveV4 Main Core WBTC collateral
/// @custom:id 132226786381436300829762649989626073805
/// @custom:group 8
/// @custom:label WBTC - Main Core
contract MainCoreWbtc is Machine, AaveV4Supply(MAIN_CORE, 3, IERC20(0x2260FAC5E5542a773Aa44fBCfeDf7C193bc2C599)) {}
