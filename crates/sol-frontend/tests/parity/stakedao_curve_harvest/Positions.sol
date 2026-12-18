// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {ICaliberHelper, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {oneAddress} from "../../sol/Safe.sol";

interface IStakeDaoAccountant {
    function claim(address[] calldata gauges, bytes[] calldata harvestData) external;
}

/// @custom:array
function oneBytes(bytes memory a) pure returns (bytes[] memory list) {
    list = new bytes[](1);
    list[0] = a;
}

/// dbit mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xD1A3c20488899C038B7DAae1EDE0C6DA6C36c326,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x836C9007DbD73fcFC473190304C72b7E39BaBb91)
    )
{}

/// @notice StakeDAO USDC/crvUSD Harvest
/// @custom:id 778
/// @custom:group 0
/// @custom:label USDC/crvUSD
/// @custom:protocol stakedao-curve
contract UsdcCrvusdHarvest is Machine {
    IStakeDaoAccountant internal constant ACCOUNTANT = IStakeDaoAccountant(0x93b4B9bd266fFA8AF68e39EDFa8cFe2A62011Ce0);
    address internal constant CURVE_GAUGE = 0x95f00391cB5EebCd190EB58728B4CE23DbFa6ac1;

    /// @custom:harvest
    /// @custom:affected none
    function harvest() external {
        ACCOUNTANT.claim(oneAddress(CURVE_GAUGE), oneBytes(hex""));
    }
}
