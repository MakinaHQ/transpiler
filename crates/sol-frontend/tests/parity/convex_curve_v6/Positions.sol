// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {ICurveTwoCryptoPool, IConvexBooster, IConvexRewards, ConvexCurveV6} from "../../sol/Convex.sol";

/// dusd mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A1C248B253f1fc60eACd90777B9A63F8c8c1BC,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Convex USDC/crvUSD
/// @custom:id 325002806383600319439358862074549790880
/// @custom:group 0
/// @custom:label USDC/crvUSD
contract UsdcCrvusd is
    Machine,
    ConvexCurveV6(
        IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48),
        IERC20(0xf939E0A03FB07F59A73314E73794Be0E57ac1b4E),
        ICurveTwoCryptoPool(0x4DEcE678ceceb27446b35C672dC7d61F30bAD69E),
        IConvexBooster(0xF403C135812408BFbE8713b5A23a04b3D48AAE31),
        182,
        IConvexRewards(0x44D8FaB7CD8b7877D5F79974c2F501aF6E65AbBA),
        1000000
    )
{}
