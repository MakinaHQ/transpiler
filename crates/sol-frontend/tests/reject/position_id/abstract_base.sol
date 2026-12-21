// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

/// @custom:id 1000
abstract contract Base {}

/// @custom:id 1001
/// @custom:group 0
/// @custom:label Child
contract Child is Base {}
