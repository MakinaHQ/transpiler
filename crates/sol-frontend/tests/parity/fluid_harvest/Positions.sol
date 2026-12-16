// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {FluidClaimData} from "../../sol/MetaTypes.sol";
import {IFluidMerkleDistributor} from "../../sol/Claims.sol";

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Fluid Rewards Harvest
/// @custom:id 782
/// @custom:group 0
/// @custom:label Fluid Rewards
/// @custom:protocol fluid
contract FluidRewards is Machine {
    /// @custom:harvest
    /// @custom:affected none
    /// @custom:action harvest
    /// @custom:label ETH/USDC-USDT Fluid Rewards
    function harvestEthUsdcUsdt(FluidClaimData calldata fluid_claim_data) external {
        IFluidMerkleDistributor(0x7060FE0Dd3E31be01EFAc6B28C8D38018fD163B0).claim(
            fluid_claim_data.recipient,
            fluid_claim_data.cumulative_amount,
            fluid_claim_data.position_type,
            fluid_claim_data.position_id,
            fluid_claim_data.cycle,
            fluid_claim_data.merkle_proof,
            fluid_claim_data.metadata
        );
    }

    /// @custom:harvest
    /// @custom:affected none
    /// @custom:action harvest
    /// @custom:label GHO Rewards
    function harvestGho(FluidClaimData calldata fluid_claim_data) external {
        IFluidMerkleDistributor(0xF398E66B1273a34558AeBbEC550DccaF4AcC7714).claim(
            fluid_claim_data.recipient,
            fluid_claim_data.cumulative_amount,
            fluid_claim_data.position_type,
            fluid_claim_data.position_id,
            fluid_claim_data.cycle,
            fluid_claim_data.merkle_proof,
            fluid_claim_data.metadata
        );
    }
}
