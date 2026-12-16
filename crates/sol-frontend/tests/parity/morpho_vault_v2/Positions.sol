// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IERC4626, ICaliberHelper, IUnsignedMath, IVaultV2LiquidityLens} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {MorphoVault, MorphoVaultV2} from "../../sol/MorphoVault.sol";

/// usdSHFmk mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xbeef123217647014429B7670329782e210884E89,
        ICaliberHelper(address(0)),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

/// @notice Morpho - 3F x Steakhouse USDC
/// @custom:id 96567129604189436456058633741832530542476557427468719528395157170345880227191
/// @custom:group 0
/// @custom:label 3F-steakUSDC
contract SteakUsdc is
    Machine,
    MorphoVault(IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48), IERC4626(0xBEEf3f3A04e28895f3D5163d910474901981183D)),
    MorphoVaultV2(IVaultV2LiquidityLens(0x5171Bc00DA5Fc7Ae1eDe189d88B980cAEfb6c690))
{}
