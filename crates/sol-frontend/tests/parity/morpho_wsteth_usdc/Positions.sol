// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IMorpho, Id} from "../../sol/IMorpho.sol";
import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {MorphoCollateral, MorphoDebt} from "../../sol/Morpho.sol";

/// intMkroywstETH mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0x3d8E2497497a3e29Ad5391c08dB2a1b3C32598c0,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

IMorpho constant MORPHO_BLUE = IMorpho(0xBBBBBbbBBb9cC5e90e3b3Af64bdAF62C37EEFFCb);
IERC20 constant WSTETH = IERC20(0x7f39C581F595B53c5cb19bD0b3f8dA6c935E2Ca0);
IERC20 constant USDC = IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48);
Id constant MARKET = Id.wrap(0xb323495f7e4148be5643a4ea4a8221eef163e4bccfdedc2a6f4696baacbc86cc);

/// @notice Morpho wstETH collateral (market: 0xb323...86cc)
/// @custom:id 102085800190891488320502506258850684527
/// @custom:group 2
/// @custom:label wstETH/USDC (0xb323...86cc)
contract WstethUsdcCollateral is Machine, MorphoCollateral(MORPHO_BLUE, MARKET, WSTETH) {}

/// @notice Morpho USDC debt (market: 0xb323...86cc)
/// @custom:id 91290664943915222943338577479383966617
/// @custom:group 2
/// @custom:label wstETH/USDC (0xb323...86cc)
contract WstethUsdcDebt is Machine, MorphoDebt(MORPHO_BLUE, MARKET, USDC) {}
