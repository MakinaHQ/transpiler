// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {IDepositVault, MidasSwapIn} from "../../sol/Midas.sol";

/// dmg mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD36f095556d5717fd9231a2091e8e98bEb7cB621,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

/// @notice Midas mGlobal Swap In (synthetic)
/// @custom:id 74279913377154171133723219389628797435147974258238735195930105321760025303591
/// @custom:group 0
/// @custom:label mGlobal Swap In (synthetic)
contract MglobalSwapIn is
    Machine,
    MidasSwapIn(
        IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48),
        IERC20(0x7433806912Eae67919e66aea853d46Fa0aef98A8),
        IDepositVault(0xCe29c36c6D4556f2d01d79414C1354B968dDDEf1)
    )
{}
