// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath, IBooleanHelper, IKeyValueStore} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {IMachine, IDepositor, IRedeemer, MakinaMachine} from "../../sol/Makina.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Makina DCM
/// @custom:id 278484858964719262695357945750068730966
/// @custom:group 0
/// @custom:label DCM
contract Dcm is
    Machine,
    MakinaMachine(
        IERC20(0xBEf11279fA6dB9fA284cbE7f0fA9799E06B2dcd7),
        IMachine(0xd2f644d0418126fFCc8F16840ed5D52aa62fd4EB),
        IDepositor(0x06738e4E6C948529B0dD9958475502d7814ff234),
        IRedeemer(0xCE110A8C41be513B8b2e787f3d6CF5685a863b3E),
        IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48),
        IKeyValueStore(0x7CB36b14244c7a68C4fE291C88f75Bc915aaC262),
        IBooleanHelper(0x00c93e3b09Ca2f544487d4298339765EadCD8353),
        keccak256("makina.mainnet.dcm.redemption_request_id"),
        keccak256("makina.mainnet.dcm.pending_redemption_share_amount")
    )
{}
