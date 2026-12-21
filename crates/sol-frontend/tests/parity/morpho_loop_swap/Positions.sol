// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IMorpho, Id} from "../../sol/IMorpho.sol";
import {IERC20, ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {IFlashloanAggregator, IOracle, ISwapModule, MorphoLoopSwap} from "../../sol/MorphoLoop.sol";

/// dusd mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A1C248B253f1fc60eACd90777B9A63F8c8c1BC,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

IMorpho constant MORPHO_BLUE = IMorpho(0xBBBBBbbBBb9cC5e90e3b3Af64bdAF62C37EEFFCb);
IERC20 constant SUSDS = IERC20(0xa3931d71877C0E7a3148CB7Eb4463524FEc27fbD);
IERC20 constant USDT = IERC20(0xdAC17F958D2ee523a2206206994597C13D831ec7);
Id constant MARKET = Id.wrap(0x3274643db77a064abd3bc851de77556a4ad2e2f502f4f0c80845fa8f909ecf0b);
IOracle constant ORACLE = IOracle(0x0C426d174FC88B7A25d59945Ab2F7274Bf7B4C79);
ISwapModule constant SWAP_MODULE = ISwapModule(0x923c98b22F9c367A109E93f7dfBaCa28b20C17C3);
IFlashloanAggregator constant FLASH_LOAN_AGGREGATOR = IFlashloanAggregator(0x820D35e62Ad73a5Dc7b81d54cE993080d2064065);

/// @notice sUSDS/USDT Morpho Loop
/// @custom:id 615507982534160798943526170894352617089
/// @custom:group 0
/// @custom:label sUSDS/USDT Morpho Loop
contract SusdsUsdtLoop is
    Machine,
    MorphoLoopSwap(MORPHO_BLUE, MARKET, SUSDS, USDT, ORACLE, SWAP_MODULE, FLASH_LOAN_AGGREGATOR)
{}
