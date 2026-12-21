// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {IPool, AaveV3Market, AaveV3Borrow} from "../../sol/AaveV3.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice AaveV3 Borrow USDC
/// @custom:id 227329230297595858214811008018294296109
/// @custom:group 2
/// @custom:label USDC - Borrow
/// @custom:position-tokens RECEIPT
contract UsdcBorrow is
    Machine,
    AaveV3Borrow(IPool(0x87870Bca3F3fD6335C3F4ce8392D69350B4fA4E2), IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48), IERC20(0x72E95b8931767C79bA4EeE721354d6E99a61D004))
{}
