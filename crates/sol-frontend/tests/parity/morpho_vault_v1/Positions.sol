// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IERC4626, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {MorphoVault, MorphoVaultV1} from "../../sol/MorphoVault.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Morpho Vault USDC Steakhouse Reservoir
/// @custom:id 128264429154381135287798106504544985667
/// @custom:group 0
/// @custom:label Smokehouse Reservoir USDC
/// @custom:position-tokens VAULT
contract SteakhouseReservoirUsdc is
    Machine,
    MorphoVault(IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48), IERC4626(0xbeEF346d7099865208Ff331e4f648f4154DDAa05)),
    MorphoVaultV1
{}
