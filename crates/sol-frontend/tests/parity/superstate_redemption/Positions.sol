// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IBooleanHelper, ICaliberHelper, IERC20, IKeyValueStore, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {ISafe, ISafeCalldataEncoder} from "../../sol/Safe.sol";
import {ISuperstateToken, SuperstateRedemption} from "../../sol/Superstate.sol";

/// dcm mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xdc385C31C322351DAc9Ff4D7dED24E29B5D94768,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

/// @notice USCC Redemption (USCC burned, USDC paid to the attached Safe)
/// @custom:id 110504959099929678971014067507667643402574237725558963114945016510709054718133
/// @custom:group 0
/// @custom:label USCC Redemption
contract UsccRedemption is
    Machine,
    SuperstateRedemption(
        IBooleanHelper(0x00c93e3b09Ca2f544487d4298339765EadCD8353),
        IKeyValueStore(0xDdb6683e487Eb373E9E27A2730BBeea853101762),
        keccak256("makina.attached-safe"),
        keccak256("makina.mainnet.superstate.uscc-redeem"),
        ISafe(0x4d11C8ca92Ff7800457296F98C2A042a1F9Bd1f9),
        ISuperstateToken(0x14d60E7FDC0D71d8611742720E4C50E7a974020c),
        IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48),
        ISafeCalldataEncoder(0x6843d773eE6D6F173428EEa127b5a16E09cB041b)
    )
{}
