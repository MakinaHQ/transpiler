// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IMorpho, Id} from "../../sol/IMorpho.sol";
import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {MorphoLend} from "../../sol/Morpho.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

IMorpho constant MORPHO_BLUE = IMorpho(0xBBBBBbbBBb9cC5e90e3b3Af64bdAF62C37EEFFCb);
Id constant MARKET = Id.wrap(0xe1b65304edd8ceaea9b629df4c3c926a37d1216e27900505c04f14b2ed279f33);

/// @notice Morpho USDC loan (market: 0xe1b6...9f33)
/// @custom:id 71113914840865297411820908650005851500
/// @custom:group 0
/// @custom:label RLP/USDC (0xe1b6...9f33)
contract RlpUsdcLoan is Machine, MorphoLend(MORPHO_BLUE, MARKET, IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48)) {}
