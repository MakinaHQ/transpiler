// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IUnsignedMath} from "./Interfaces.sol";

/// Machine builtins, set by each machine from its caliber config.
abstract contract MakinaPosition {
    address internal immutable CALIBER;
    ICaliberHelper internal immutable CALIBER_HELPER;
    IUnsignedMath internal immutable MATH;

    constructor(address caliber, ICaliberHelper caliberHelper, IUnsignedMath math) {
        CALIBER = caliber;
        CALIBER_HELPER = caliberHelper;
        MATH = math;
    }
}
