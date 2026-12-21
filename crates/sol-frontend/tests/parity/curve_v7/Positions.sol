// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {ICurveStableSwapNG, ICurveGauge, ICurveMinter, CurveV7} from "../../sol/Curve.sol";

/// dusd mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A1C248B253f1fc60eACd90777B9A63F8c8c1BC,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Curve PYUSD/crvUSD
/// @custom:id 82192343698835691382596586281665913315
/// @custom:group 0
/// @custom:label PYUSD/crvUSD
contract PyusdCrvusd is
    Machine,
    CurveV7(
        IERC20(0x6c3ea9036406852006290770BEdFcAbA0e23A0e8),
        IERC20(0xf939E0A03FB07F59A73314E73794Be0E57ac1b4E),
        ICurveStableSwapNG(0x625E92624Bc2D88619ACCc1788365A69767f6200),
        ICurveGauge(0xf69Fb60B79E463384b40dbFDFB633AB5a863C9A2),
        1000000,
        ICurveMinter(0xd061D61a4d941c39E5453435B6345Dc261C2fcE0)
    )
{}
