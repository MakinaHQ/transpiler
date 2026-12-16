// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {ISpoke, AaveV4Reserve, AaveV4Borrow} from "../../sol/AaveV4.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

ISpoke constant MAIN_CORE = ISpoke(0x94e7A5dCbE816e498b89aB752661904E2F56c485);

/// @notice AaveV4 Main Core USDC debt
/// @custom:id 230947610734786707026180067067328050829
/// @custom:group 8
/// @custom:label USDC - Main Core
contract MainCoreUsdc is Machine, AaveV4Borrow(MAIN_CORE, 7, IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48)) {}
