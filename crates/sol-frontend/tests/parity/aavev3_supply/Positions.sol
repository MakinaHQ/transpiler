// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {IPool, AaveV3Market, AaveV3Supply} from "../../sol/AaveV3.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice AaveV3 Supply USDC
/// @custom:id 332697612920998824307877708016163852818
/// @custom:group 2
/// @custom:label USDC - Lend
/// @custom:position-tokens RECEIPT
contract UsdcLend is
    Machine,
    AaveV3Supply(IPool(0x87870Bca3F3fD6335C3F4ce8392D69350B4fA4E2), IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48), IERC20(0x98C23E9d8f34FEFb1B7BD6a91B7FF122F4e16F5c))
{}
