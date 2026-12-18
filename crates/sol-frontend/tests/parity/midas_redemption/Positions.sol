// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IKeyValueStore, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {IBooleans, IRedemptionVault, MidasRedemption} from "../../sol/Midas.sol";

/// dmg mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD36f095556d5717fd9231a2091e8e98bEb7cB621,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

/// @notice Midas mGlobal Redemption (async)
/// @custom:id 107105013984227281719889157995306791019993505899505825798563134321379102701416
/// @custom:group 0
/// @custom:label mGlobal Redemption
contract MglobalRedemption is
    Machine,
    MidasRedemption(
        IBooleans(0x00c93e3b09Ca2f544487d4298339765EadCD8353),
        IRedemptionVault(0x1e0fd66753198c7b8bA64edEe8d41D8628Bf20D7),
        IERC20(0x7433806912Eae67919e66aea853d46Fa0aef98A8),
        0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48,
        IKeyValueStore(0x22b0214F224ccc1Ae6026A034929325A560423f6),
        keccak256("makina.mainnet.midas.mglobal-redemption")
    )
{}
