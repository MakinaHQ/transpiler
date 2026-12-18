// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IContextHelper, IERC20, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";

interface IEtherfiDepositAdapter {
    struct Permit {
        uint256 value;
        uint256 deadline;
        uint8 v;
        bytes32 r;
        bytes32 s;
    }

    function depositWstETHForWeETHWithPermit(uint256 amount, address referral, Permit calldata permit)
        external
        returns (uint256);
}

interface IWeethWithdrawAdapter {
    function requestWithdraw(uint256 amount, address recipient) external returns (uint256);
}

interface IWithdrawRequestNft {
    function safeTransferFrom(address from, address to, uint256 tokenId) external;
}

interface IAsyncRedeemer {
    function registerRedemption(uint256 requestId) external;
    function unregisterRedemption(uint256 requestId) external;
    function recoverNFT(uint256 requestId) external;
    function recoverFunds() external;
    function totalValueInWETH() external view returns (uint256);
}

// The blueprint's own constants.
IContextHelper constant CONTEXT = IContextHelper(0x0f431322E1fF2500D4C5a4E090A7Da7344F953BE);
IERC20 constant WEETH = IERC20(0xCd5fE23C85820F7B72D0926FC9b05b43E359b7ee);
IERC20 constant WSTETH = IERC20(0x7f39C581F595B53c5cb19bD0b3f8dA6c935E2Ca0);
IWeethWithdrawAdapter constant WEETH_WITHDRAW_ADAPTER = IWeethWithdrawAdapter(0xFbfe6b9cEe0E555Bad7e2E7309EFFC75200cBE38);
IWithdrawRequestNft constant WITHDRAW_REQUEST_NFT = IWithdrawRequestNft(0x7d5706f6ef3F89B3951E23e557CDFBC3239D4E2c);
IEtherfiDepositAdapter constant DEPOSIT_ADAPTER = IEtherfiDepositAdapter(0xcfC6d9Bd7411962Bfe7145451A7EF71A24b6A7A2);

/// tstETH2 mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xCb8AcA2f661f41200B863A2Abac54c2E6d2dAB07,
        ICaliberHelper(address(0)),
        IUnsignedMath(address(0))
    )
{}

/// @notice EtherFi Async Redemption (weETH/wstETH → WETH)
/// @custom:id 322046840994279646166683717130453698757
/// @custom:group 0
/// @custom:label EtherFi Async Redemption
/// @custom:protocol etherfi
contract EtherfiAsyncRedemption is Machine {
    IAsyncRedeemer internal constant REDEEMER = IAsyncRedeemer(0x9C41D1CE48b6118331fAa79AD403C2Ce9c6eE45F);
    IERC20 internal constant WETH = IERC20(0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2);

    /// @custom:management
    /// @custom:affected WSTETH
    /// @param wsteth_amount Amount of wstETH to redeem via etherfi (in 18 decimals)
    function requestRedemptionFromWsteth(uint256 wsteth_amount) external {
        address caliber = CONTEXT.msgSender();
        uint256 deadline = CONTEXT.blockTimestamp();
        WSTETH.approve(address(DEPOSIT_ADAPTER), wsteth_amount);
        // permit() is expected to revert; the deadline only keeps its catch from reverting.
        uint256 weeth = DEPOSIT_ADAPTER.depositWstETHForWeETHWithPermit(
            wsteth_amount, address(0), IEtherfiDepositAdapter.Permit(0, deadline, uint8(0), bytes32(0), bytes32(0))
        );
        WEETH.approve(address(WEETH_WITHDRAW_ADAPTER), weeth);
        uint256 requestId = WEETH_WITHDRAW_ADAPTER.requestWithdraw(weeth, caliber);
        REDEEMER.registerRedemption(requestId);
    }

    /// @custom:management
    /// @custom:affected WEETH
    /// @param weeth_amount Amount of weETH to redeem (in 18 decimals)
    function requestRedemption(uint256 weeth_amount) external {
        address caliber = CONTEXT.msgSender();
        WEETH.approve(address(WEETH_WITHDRAW_ADAPTER), weeth_amount);
        uint256 requestId = WEETH_WITHDRAW_ADAPTER.requestWithdraw(weeth_amount, caliber);
        REDEEMER.registerRedemption(requestId);
    }

    /// @custom:management
    /// @custom:affected WETH
    /// @param request_id Etherfi WithdrawRequestNFT id to claim — must be finalized
    function claimRedemption(uint256 request_id) external {
        address caliber = CONTEXT.msgSender();
        WITHDRAW_REQUEST_NFT.safeTransferFrom(caliber, address(REDEEMER), request_id);
    }

    /// @custom:management
    /// @custom:affected none
    /// @param request_id Etherfi WithdrawRequestNFT id to unregister
    function unregisterRedemption(uint256 request_id) external {
        REDEEMER.unregisterRedemption(request_id);
    }

    /// @custom:management
    /// @custom:affected none
    /// @param request_id Etherfi WithdrawRequestNFT id to recover
    function recoverNft(uint256 request_id) external {
        REDEEMER.recoverNFT(request_id);
    }

    /// @custom:management
    /// @custom:affected WETH
    function recoverFunds() external {
        REDEEMER.recoverFunds();
    }

    /// @custom:accounting
    /// @custom:affected WETH
    function accountPendingRedemption() external view returns (uint256, uint256) {
        return (REDEEMER.totalValueInWETH(), type(uint256).max);
    }
}
