// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath, IBooleanHelper, IKeyValueStore} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {MakinaCustodianDeposit} from "../../sol/Makina.sol";

/// dmg mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD36f095556d5717fd9231a2091e8e98bEb7cB621,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

/// @notice Midas mGlobal Full Redemption MPC Deposit (claim)
/// @custom:id 11700053247407221328952389217009027446166702428890812784458460472563724446166
/// @custom:group 0
/// @custom:label mGLOBAL MPC Deposit
contract MglobalMpcDeposit is
    Machine,
    MakinaCustodianDeposit(
        IKeyValueStore(0x22b0214F224ccc1Ae6026A034929325A560423f6),
        keccak256("makina.mainnet.midas.mglobal-custodian-deposit"),
        IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48),
        0x4861D1Dd5715F03609fB60584883A48f16120a2c,
        70000000000,
        0,
        IBooleanHelper(0x00c93e3b09Ca2f544487d4298339765EadCD8353)
    )
{}
