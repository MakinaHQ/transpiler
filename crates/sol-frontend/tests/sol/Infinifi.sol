// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, IMathHelper, IBooleanHelper, IKeyValueStore, IContextHelper} from "./Interfaces.sol";
import {MakinaPosition} from "./MakinaPosition.sol";

interface IInfiniFiGateway {
    function createPosition(uint256 amount, uint32 unwindingEpochs, address recipient) external returns (uint256);
    function mintAndLock(address to, uint256 amount, uint32 unwindingEpochs) external returns (uint256);
    function startUnwinding(uint256 shares, uint32 unwindingEpochs) external;
    function withdraw(uint256 unwindingTimestamp) external;
}

interface ILockingController {
    function shares(address user, uint32 unwindingEpochs) external view returns (uint256);
    function exchangeRate(uint32 unwindingEpochs) external view returns (uint256);
}

interface IUnwindingModule {
    function balanceOf(address user, uint256 startUnwindingTimestamp) external view returns (uint256);
}

/// A locked InfiniFi liUSD bucket, with the unwinding start time in the key-value store:
/// instructions/infinifi-liusd.yaml. The caliber's address comes from the context helper.
/// @custom:protocol infinifi
/// @custom:position-tokens SHARES
abstract contract InfinifiLiusd is MakinaPosition {
    IContextHelper internal constant CONTEXT = IContextHelper(0x0f431322E1fF2500D4C5a4E090A7Da7344F953BE);
    IMathHelper internal constant MATH_HELPER = IMathHelper(0x3D623B199E290358416415eA7e05B635E442e3c0);
    IBooleanHelper internal constant BOOLEAN_HELPER = IBooleanHelper(0x00c93e3b09Ca2f544487d4298339765EadCD8353);
    IERC20 internal constant IUSD = IERC20(0x48f9e38f3070AD8945DFEae3FA70987722E3D89c);
    IERC20 internal constant USDC = IERC20(0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48);
    IInfiniFiGateway internal constant GATEWAY = IInfiniFiGateway(0x3f04b65Ddbd87f9CE0A2e7Eb24d80e7fb87625b5);
    ILockingController internal constant LOCKING = ILockingController(0x1d95cC100D6Cd9C7BbDbD7Cb328d99b3D6037fF7);
    IUnwindingModule internal constant UNWINDING = IUnwindingModule(0x7092A43aE5407666C78dBEA657a1891f42b3dFcc);

    IERC20 internal immutable SHARES;
    uint32 internal immutable EPOCHS;
    IKeyValueStore internal immutable KV;
    bytes32 internal immutable KEY;

    constructor(IERC20 shares, uint32 epochs, IKeyValueStore kv, bytes32 key) {
        SHARES = shares;
        EPOCHS = epochs;
        KV = kv;
        KEY = key;
    }

    /// @custom:management
    /// @custom:affected IUSD
    /// @param iusd_amount iUSD amount to deposit
    /// @custom:slot iusd_amount amount(IUSD)
    function depositIusd(uint256 iusd_amount) external {
        address caliber = CONTEXT.msgSender();
        IUSD.approve(address(GATEWAY), iusd_amount);
        GATEWAY.createPosition(iusd_amount, EPOCHS, caliber);
    }

    /// @custom:management
    /// @custom:affected USDC
    /// @param usdc_amount USDC amount to deposit
    /// @custom:slot usdc_amount amount(USDC)
    function depositUsdc(uint256 usdc_amount) external {
        address caliber = CONTEXT.msgSender();
        USDC.approve(address(GATEWAY), usdc_amount);
        GATEWAY.mintAndLock(caliber, usdc_amount, EPOCHS);
    }

    /// @custom:accounting
    /// @custom:affected IUSD
    function account() external view returns (uint256, uint256) {
        address caliber = CONTEXT.msgSender();
        uint256 shares = LOCKING.shares(caliber, EPOCHS);
        uint256 rate = LOCKING.exchangeRate(EPOCHS);
        uint256 locked = MATH_HELPER.mulDiv(shares, rate, 1000000000000000000);
        uint256 unwindingSince = KV.get(KEY);
        uint256 unwinding = UNWINDING.balanceOf(caliber, unwindingSince);
        return (MATH_HELPER.add(locked, unwinding), type(uint256).max);
    }

    /// @custom:management
    /// @custom:affected IUSD
    /// @param bps_to_unwind Basis points of share balance to unwind (10000 = 100%)
    function startUnwindingRelative(uint256 bps_to_unwind) external {
        BOOLEAN_HELPER.revertIfFalse(MATH_HELPER.eq(KV.get(KEY), 0));
        address caliber = CONTEXT.msgSender();
        uint256 shares = MATH_HELPER.mulDiv(SHARES.balanceOf(caliber), bps_to_unwind, 10000);
        SHARES.approve(address(GATEWAY), shares);
        GATEWAY.startUnwinding(shares, EPOCHS);
        uint256 timestamp = CONTEXT.blockTimestamp();
        KV.set(KEY, bytes32(timestamp));
    }

    /// @custom:management
    /// @custom:affected IUSD
    function completeWithdraw() external {
        uint256 timestamp = KV.get(KEY);
        BOOLEAN_HELPER.revertIfTrue(MATH_HELPER.eq(timestamp, 0));
        address caliber = CONTEXT.msgSender();
        GATEWAY.withdraw(timestamp);
        KV.set(KEY, bytes32(uint256(0)));
    }
}
