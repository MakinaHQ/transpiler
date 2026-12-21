// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IBooleanHelper, IERC20, IKeyValueStore} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";
import {ISafe, ISafeCalldataEncoder} from "./Safe.sol";

interface ISuperstateToken {
    function offchainRedeem(uint256 amount) external;
}

interface IAdd {
    function add(uint256 a, uint256 b) external pure returns (uint256);
}

IAdd constant SUPERSTATE_MATH = IAdd(0x3D623B199E290358416415eA7e05B635E442e3c0);

/// An off-chain Superstate redemption: the fund pays the attached Safe, which the caliber
/// sweeps. The outstanding claim lives in the key-value store.
/// @custom:protocol superstate
abstract contract SuperstateRedemption is MakinaPosition {
    IBooleanHelper internal immutable BOOLEANS;
    IKeyValueStore internal immutable KV;
    bytes32 internal immutable SAFE_KEY;
    bytes32 internal immutable CLAIM_KEY;
    ISafe internal immutable SAFE;
    ISuperstateToken internal immutable FUND;
    IERC20 internal immutable DELIVERY;
    ISafeCalldataEncoder internal immutable ENCODER;

    constructor(
        IBooleanHelper booleans,
        IKeyValueStore kv,
        bytes32 safeKey,
        bytes32 claimKey,
        ISafe safe,
        ISuperstateToken fund,
        IERC20 delivery,
        ISafeCalldataEncoder encoder
    ) {
        BOOLEANS = booleans;
        KV = kv;
        SAFE_KEY = safeKey;
        CLAIM_KEY = claimKey;
        SAFE = safe;
        FUND = fund;
        DELIVERY = delivery;
        ENCODER = encoder;
    }

    /// @custom:management
    /// @custom:affected FUND
    /// @param amount Fund tokens to redeem, in their own decimals
    function redeem(uint256 amount) external {
        address registered = KV.getAddress(SAFE_KEY);
        bool isRegistered = CALIBER_HELPER.addressEq(registered, address(SAFE));
        BOOLEANS.revertIfFalse(isRegistered);
        uint256 outstanding = KV.get(CLAIM_KEY);
        uint256 total = SUPERSTATE_MATH.add(outstanding, amount);
        FUND.offchainRedeem(amount);
        KV.set(CLAIM_KEY, bytes32(total));
    }

    /// @custom:management
    /// @custom:affected DELIVERY
    function settle() external {
        address registered = KV.getAddress(SAFE_KEY);
        bool isRegistered = CALIBER_HELPER.addressEq(registered, address(SAFE));
        BOOLEANS.revertIfFalse(isRegistered);
        uint256 delivered = DELIVERY.balanceOf(address(SAFE));
        bytes memory transfer = ENCODER.transfer(CALIBER, delivered);
        // Operation 0 is CALL, never DELEGATECALL.
        bool swept = SAFE.execTransactionFromModule(address(DELIVERY), 0, transfer, uint8(0));
        BOOLEANS.revertIfFalse(swept);
        KV.set(CLAIM_KEY, bytes32(uint256(0)));
    }

    /// @custom:accounting
    /// @custom:affected FUND
    function account() external view returns (uint256, uint256) {
        return (KV.get(CLAIM_KEY), type(uint256).max);
    }
}
