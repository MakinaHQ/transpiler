// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IERC4626, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {MorphoVaultRelative} from "../../sol/MorphoVault.sol";

/// tstUSDCv13J mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0x1d7c0BeaBBAF4fD3dC7821E1160600E9BC6f7BBd,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Morpho Vault Smokehouse USDC
/// @custom:id 77590748279218246310796884579338401703
/// @custom:group 0
/// @custom:label Smokehouse USDC
contract SmokehouseUsdc is
    Machine,
    MorphoVaultRelative(
        IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48), IERC4626(0xBEeFFF209270748ddd194831b3fa287a5386f5bC)
    )
{}
