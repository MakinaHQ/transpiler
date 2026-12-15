// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

/// Encodes CoreWriter actions. Blueprints pass HyperCore amounts as `uint256` words, so those
/// functions declare `uint256` and keep the deployed selector.
interface ICalldataEncoder {
    /// @custom:selector hlSendAsset_4000567e92(address,address,uint32,uint32,uint64,uint64)
    function sendAsset(
        address destination,
        address subAccount,
        uint32 sourceDex,
        uint32 destinationDex,
        uint64 token,
        uint256 amount
    ) external pure returns (bytes memory);
    /// @custom:selector hlUsdClassTransfer_4005d9c16d(uint64,bool)
    function usdClassTransfer(uint256 amount, bool toPerp) external pure returns (bytes memory);
    /// @custom:selector hlStakingDeposit_0804c51cab(uint64)
    function stakingDeposit(uint256 amount) external pure returns (bytes memory);
    /// @custom:selector hlStakingWithdraw_a0022746c2(uint64)
    function stakingWithdraw(uint256 amount) external pure returns (bytes memory);
    /// @custom:selector hlTokenDelegate_c8066844dc(address,uint64,bool)
    function tokenDelegate(address validator, uint256 amount, bool isUndelegate)
        external
        pure
        returns (bytes memory);
    function hlAddApiWallet_6025dbe3cc(address wallet, string calldata name) external pure returns (bytes memory);
    function hlSetAbstraction_240425c5ca(address account, uint8 abstraction) external pure returns (bytes memory);
}

interface ICoreWriter {
    function sendRawAction(bytes calldata action) external;
}

interface ICoreDepositWallet {
    function depositFor(address recipient, uint256 amount, uint32 destinationDex) external;
}

// The blueprints' own constants.
ICoreWriter constant CORE_WRITER = ICoreWriter(0x3333333333333333333333333333333333333333);
address constant USDC_SYSTEM_ADDRESS = 0x2000000000000000000000000000000000000000;
