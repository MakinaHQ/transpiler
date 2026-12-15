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
