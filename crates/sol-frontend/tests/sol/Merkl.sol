// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {MakinaPosition} from "./MakinaPosition.sol";
import {MerklClaimData} from "./MetaTypes.sol";

interface IMerklDistributor {
    function claim(
        address[] calldata users,
        address[] calldata tokens,
        uint256[] calldata amounts,
        bytes32[][] calldata proofs
    ) external;
}

/// instructions/merkl.yaml
/// @custom:protocol merkl
abstract contract MerklHarvest is MakinaPosition {
    IMerklDistributor internal immutable DISTRIBUTOR;

    constructor(IMerklDistributor distributor) {
        DISTRIBUTOR = distributor;
    }

    /// @custom:harvest
    /// @custom:affected none
    function harvest(MerklClaimData calldata merkl_claim_data) external {
        DISTRIBUTOR.claim(
            merkl_claim_data.users, merkl_claim_data.tokens, merkl_claim_data.amounts, merkl_claim_data.proofs
        );
    }
}
