// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {KingClaimData} from "../../sol/MetaTypes.sol";
import {IKingDistributor} from "../../sol/Claims.sol";

/// deth mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A2d9DF5db842DA2Ee81075Fa441602B2352915,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice King Harvest
/// @custom:id 778
/// @custom:group 0
/// @custom:label KING
/// @custom:protocol king
contract King is Machine {
    /// @custom:harvest
    /// @custom:affected none
    function harvest(KingClaimData calldata king_claim_data) external {
        IKingDistributor(0x6Db24Ee656843E3fE03eb8762a54D86186bA6B64).claim(
            king_claim_data.account,
            king_claim_data.cumulative_amount,
            king_claim_data.expected_merkle_root,
            king_claim_data.merkle_proof
        );
    }
}
