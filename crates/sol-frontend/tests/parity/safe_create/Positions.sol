// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

import {IBooleanHelper, ICaliberHelper, IKeyValueStore, IUnsignedMath} from "../../sol/Interfaces.sol";
import {MakinaPosition} from "../../sol/MakinaPosition.sol";
import {
    CREATEX,
    SAFE_MATH,
    SAFE_MODULE_SETUP,
    SAFE_PROXY_INIT_CODE,
    SAFE_SENTINEL,
    TUPLE_WORDS,
    ISafe,
    ISafeCalldataEncoder,
    oneAddress
} from "../../sol/Safe.sol";

/// dcm mainnet caliber config.
abstract contract Machine is
    MakinaPosition(
        0xdc385C31C322351DAc9Ff4D7dED24E29B5D94768,
        ICaliberHelper(0x6E2ED2f457c41F38556Ab0c2b1185cc9e6563d8D),
        IUnsignedMath(0x3D623B199E290358416415eA7e05B635E442e3c0)
    )
{}

/// @notice Attached Safe
/// @custom:id 108190441586059729654767051633271106603975264136610275741002200346967568500452
/// @custom:group 0
/// @custom:label Attached Safe
/// @custom:protocol safe
contract AttachedSafe is Machine {
    IBooleanHelper internal constant BOOLEANS = IBooleanHelper(0x00c93e3b09Ca2f544487d4298339765EadCD8353);
    IKeyValueStore internal constant KV = IKeyValueStore(0xDdb6683e487Eb373E9E27A2730BBeea853101762);
    bytes32 internal constant KEY = keccak256("makina.attached-safe");
    ISafe internal constant SAFE = ISafe(0x4d11C8ca92Ff7800457296F98C2A042a1F9Bd1f9);
    bytes32 internal constant SALT = 0xdc385c31c322351dac9ff4d7ded24e29b5d94768000000000000000000000000;
    ISafeCalldataEncoder internal constant ENCODER = ISafeCalldataEncoder(0x6843d773eE6D6F173428EEa127b5a16E09cB041b);

    /// Deploys the attached Safe at its predicted address, owned and moduled by the caliber.
    /// @custom:harvest
    /// @custom:affected none
    function create() external {
        uint256 existing = KV.get(KEY);
        bool empty = SAFE_MATH.eq(existing, 0);
        BOOLEANS.revertIfFalse(empty);
        address deployed = CREATEX.deployCreate2(SALT, SAFE_PROXY_INIT_CODE);
        bool atPredicted = CALIBER_HELPER.addressEq(deployed, address(SAFE));
        BOOLEANS.revertIfFalse(atPredicted);
        bytes memory enableModules = ENCODER.enableModules(oneAddress(CALIBER));
        SAFE.setup(oneAddress(CALIBER), 1, SAFE_MODULE_SETUP, enableModules, address(0), address(0), 0, address(0));
        ISafe.OneOwner memory owners = SAFE.getOwnersWords();
        uint256 ownerCount = TUPLE_WORDS.getTupleWord(abi.encode(owners), 1);
        bool singleOwner = SAFE_MATH.eq(ownerCount, 1);
        BOOLEANS.revertIfFalse(singleOwner);
        address owner = TUPLE_WORDS.getTupleWordAddress(abi.encode(owners), 2);
        bool ownerIsCaliber = CALIBER_HELPER.addressEq(owner, CALIBER);
        BOOLEANS.revertIfFalse(ownerIsCaliber);
        ISafe.OneModule memory modules = SAFE.getModulesWords(SAFE_SENTINEL, 2);
        uint256 moduleCount = TUPLE_WORDS.getTupleWord(abi.encode(modules), 2);
        bool singleModule = SAFE_MATH.eq(moduleCount, 1);
        BOOLEANS.revertIfFalse(singleModule);
        address module = TUPLE_WORDS.getTupleWordAddress(abi.encode(modules), 3);
        bool moduleIsCaliber = CALIBER_HELPER.addressEq(module, CALIBER);
        BOOLEANS.revertIfFalse(moduleIsCaliber);
        KV.set(KEY, bytes32(uint256(uint160(address(SAFE)))));
    }
}
