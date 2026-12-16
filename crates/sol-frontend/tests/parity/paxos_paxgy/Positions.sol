// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IERC20, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";

interface IPaxosDepositor {
    struct Attestation {
        string uuid;
        uint256 expiration;
        address attester;
        bytes signature;
    }

    function deposit(
        address asset,
        uint256 amount,
        uint256 minSharesOut,
        address onBehalfOf,
        bytes calldata data,
        Attestation calldata attestation
    ) external returns (uint256);
}

interface IWithdrawQueue {
    struct Approval {
        uint8 method;
        uint8 v;
        bytes32 r;
        bytes32 s;
        bool submitWithSignature;
        uint256 deadline;
        bytes eip2612Signature;
    }

    struct Order {
        uint256 amountOffer;
        address wantAsset;
        address intendedDepositor;
        address receiver;
        address refundReceiver;
        Approval approval;
    }

    function submitOrder(Order calldata order) external returns (uint256);
}

/// chronograph-x mainnet config. The Safe holds the position.
abstract contract Machine is
    MakinaPosition(
        0x9f0f855A7370cc30e24924258214681A782A34aC,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice Paxos Labs PAXGy mint/redeem
/// @custom:id 91652799183800396784430730836352480486
/// @custom:group 0
/// @custom:label PAXGy - Paxos
/// @custom:protocol paxos
contract Paxgy is Machine {
    IERC20 internal constant PAXG = IERC20(0x45804880De22913dAFE09f4980848ECE6EcbAf78);
    IERC20 internal constant PAXGY = IERC20(0x6c6494Fd9962eB98B94ffA48F6679058F820700e);
    IPaxosDepositor internal constant DEPOSITOR = IPaxosDepositor(0xF6dE922D08cF9Ee4e7cE25ca1f3936EC1AA1f62C);
    IWithdrawQueue internal constant QUEUE = IWithdrawQueue(0x69e0BF658bE5600864A946b4e5B911736D248FB4);
    address internal constant SAFE = 0x9f0f855A7370cc30e24924258214681A782A34aC;

    /// @custom:management
    /// @custom:affected PAXG, PAXGY
    /// @param amount_to_deposit Amount of the underlying asset to deposit
    /// @param min_shares_out Minimum vault shares to receive after depositor fees
    function mint(uint256 amount_to_deposit, uint256 min_shares_out) external {
        PAXG.approve(address(DEPOSITOR), amount_to_deposit);
        uint256 shares = DEPOSITOR.deposit(
            address(PAXG),
            amount_to_deposit,
            min_shares_out,
            SAFE,
            hex"",
            IPaxosDepositor.Attestation("", 0, address(0), hex"")
        );
        PAXG.approve(address(DEPOSITOR), 0);
    }

    /// @custom:management
    /// @custom:affected PAXGY
    /// @param shares_to_redeem Vault shares to queue for redemption (at least the queue minimumOrderSize)
    function requestRedeem(uint256 shares_to_redeem) external {
        PAXGY.approve(address(QUEUE), shares_to_redeem);
        uint256 orderIndex = QUEUE.submitOrder(
            IWithdrawQueue.Order(
                shares_to_redeem,
                address(PAXG),
                SAFE,
                SAFE,
                SAFE,
                IWithdrawQueue.Approval(uint8(0), uint8(0), bytes32(0), bytes32(0), false, 0, hex"")
            )
        );
    }
}
