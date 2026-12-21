// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IUnsignedMath, IKeyValueStore} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {InfinifiLiusd} from "../../sol/Infinifi.sol";

/// dusd mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A1C248B253f1fc60eACd90777B9A63F8c8c1BC,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice InfiniFi liUSD 1-Week Lock
/// @custom:id 2013457072841808719642938411712424809
/// @custom:group 0
/// @custom:label liUSD 1-Week
contract Liusd1w is
    Machine,
    InfinifiLiusd(
        IERC20(0x12b004719fb632f1E7c010c6F5D6009Fb4258442),
        1,
        IKeyValueStore(0xa81fC382489F9560211AB15aD87f001b98C92E91),
        keccak256("makina.mainnet.infinifi.liusd-1w")
    )
{}
