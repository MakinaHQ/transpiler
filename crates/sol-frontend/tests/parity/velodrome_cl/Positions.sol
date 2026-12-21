// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {IClGauge, INftManager, ISwapRouter} from "../../sol/Aerodrome.sol";
import {
    IBytes32Helper, IComparisons, IRevertIf, ISignedMath, IVelodromePool, VelodromeCl
} from "../../sol/Velodrome.sol";

/// chronograph-x optimism config. This machine has no caliber: its Safe receives the
/// position's tokens, and no struct field is read through a caliber helper.
abstract contract Machine is
    MakinaPosition(
        0x9f0f855A7370cc30e24924258214681A782A34aC,
        ICaliberHelper(address(0)),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

IBytes32Helper constant BYTES32_HELPER = IBytes32Helper(0x74DC739B8F98ad0F76Cd8900695DD8D5083E45D3);
ISignedMath constant SIGNED_MATH = ISignedMath(0xe11b4879a771222CdAe84E4392B03AdAA151bC4D);
IComparisons constant UNSIGNED_MATH = IComparisons(0x3D623B199E290358416415eA7e05B635E442e3c0);
IRevertIf constant BOOLEAN_HELPER = IRevertIf(0x8dc60173F37B34998FD5B2aeF47Dd68C68CC22C4);

/// @notice Velodrome CL USD₮0/USDT
/// @custom:id 1005
/// @custom:group 0
/// @custom:label USDT0/USDT ts1 (0x4da4...e0bd)
contract Usdt0UsdtTs1 is
    Machine,
    VelodromeCl(
        IVelodromePool(0x4DA46c6AFe7322b66EFEfda1f702605Cbe08E0Bd),
        IClGauge(0xbc6043A5E50bA0C0213D2F7430a73E4590AF97Ad),
        ISwapRouter(0x0792a633F0c19c351081CF4B211F68F79bCc9676),
        INftManager(0x416b433906b1B72FA758e166e239c43d68dC6F29),
        IERC20(0x01bFF41798a0BcF287b996046Ca68b395DbC1071),
        IERC20(0x94b008aA00579c1307B0EF2c499aD98a8ce58e58),
        14400,
        14400,
        10,
        BYTES32_HELPER,
        SIGNED_MATH,
        UNSIGNED_MATH,
        BOOLEAN_HELPER
    )
{}
