// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IERC20, ICaliberHelper, IKeyValueStore, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {
    AerodromeClStaked,
    IAerodromeClHelper,
    IClGauge,
    IClPool,
    INftManager,
    IRevertableHelper,
    ISwapRouter
} from "../../sol/Aerodrome.sol";

/// tstUSDC3 base caliber config. The caliber helper is the revertable helper.
abstract contract Machine is
    MakinaPosition(
        0xAc9c5477Dd6f2e9D55D408Efe7dE826B8Cd30E67,
        ICaliberHelper(0xA5b2637997148160F3A878E85A978E8303f863CF),
        IUnsignedMath(0x16D120a18334e273FA3C029Ece56bfA5A2ABFCFd)
    )
{}

IKeyValueStore constant KV_STORE = IKeyValueStore(0x42581012bBc8370996Bb8eA35F75B87Af30c223f);
IRevertableHelper constant REVERTABLE_HELPER = IRevertableHelper(0xA5b2637997148160F3A878E85A978E8303f863CF);
IAerodromeClHelper constant AERODROME_CL_HELPER = IAerodromeClHelper(0x3fE39c78670d1A4D826deb97867d653Ae2F564F1);
INftManager constant NFT_MANAGER = INftManager(0x827922686190790b37229fd06084350E74485b72);
ISwapRouter constant SWAP_ROUTER = ISwapRouter(0xBE6D8f0d05cC4be24d5167a3eF062215bE6D18a5);
IERC20 constant WETH = IERC20(0x4200000000000000000000000000000000000006);
IERC20 constant USDC = IERC20(0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913);

/// @notice WETH/USDC Aerodrome CL
/// @custom:id 1
/// @custom:group 0
/// @custom:label weth_usdc
contract WethUsdc is
    Machine,
    AerodromeClStaked(
        KV_STORE,
        keccak256("makina.tstUSDC3.base.aerodrome.0xb2cc224c1c9fee385f8ad6a55b4d94e92359dc59"),
        REVERTABLE_HELPER,
        WETH,
        USDC,
        NFT_MANAGER,
        IClPool(0xb2cc224c1c9feE385f8ad6a55b4d94E92359DC59),
        IClGauge(0xF33a96b5932D9E9B9A0eDA447AbD8C9d48d2e0c8),
        SWAP_ROUTER,
        AERODROME_CL_HELPER
    )
{}
