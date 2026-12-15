// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

/// Structs named after transpiler meta types. Each field a call reads is its own input slot,
/// `<parameter>.<field>`, as in the YAML frontend.
struct MerklClaimData {
    address[] users;
    address[] tokens;
    uint256[] amounts;
    bytes32[][] proofs;
}

struct SwapData {
    uint16 swapperId;
    bytes data;
    address inputToken;
    address outputToken;
    uint256 inputAmount;
    uint256 minOutputAmount;
}

struct FluidClaimData {
    address recipient;
    uint256 cumulative_amount;
    uint8 position_type;
    bytes32 position_id;
    uint256 cycle;
    bytes32[] merkle_proof;
    bytes metadata;
}

struct KingClaimData {
    address account;
    uint256 cumulative_amount;
    bytes32 expected_merkle_root;
    bytes32[] merkle_proof;
}
