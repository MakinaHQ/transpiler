// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IERC4626, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {MorphoVault} from "../../sol/MorphoVault.sol";

/// usdSHFmk mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xbeef123217647014429B7670329782e210884E89,
        ICaliberHelper(address(0)),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

/// @notice Morpho - USDC High Yield Instant
/// @custom:id 113381721232607674663021988927911303225850827259126640828557600167613363278037
/// @custom:group 0
/// @custom:label USDC High Yield Instant
contract UsdcHighYieldInstant is
    Machine,
    MorphoVault(IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48), IERC4626(0xbeeff2C5bF38f90e3482a8b19F12E5a6D2FCa757))
{}
