// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

interface IFluidMerkleDistributor {
    function claim(
        address recipient,
        uint256 cumulativeAmount,
        uint8 positionType,
        bytes32 positionId,
        uint256 cycle,
        bytes32[] calldata merkleProof,
        bytes calldata metadata
    ) external;
}

interface IKingDistributor {
    function claim(address account, uint256 cumulativeAmount, bytes32 expectedMerkleRoot, bytes32[] calldata proof)
        external;
}
