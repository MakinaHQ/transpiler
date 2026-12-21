// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {IMerklDistributor, MerklHarvest} from "../../sol/Merkl.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Merkl Harvest
/// @custom:id 777
/// @custom:group 0
/// @custom:label Merkl
contract Merkl is Machine, MerklHarvest(IMerklDistributor(0x3Ef3D8bA38EBe18DB133cEc108f4D14CE00Dd9Ae)) {}
