// SPDX-License-Identifier: MIT
pragma solidity ^0.8.20;

/// A Safe v1.4.1, seen by the words its views return when it has one owner and one module.
interface ISafe {
    /// `address[]` with one owner: offset, length, owner.
    struct OneOwner {
        uint256 offset;
        uint256 length;
        address owner;
    }

    /// `(address[], address)` with one module: offset, next, length, module.
    struct OneModule {
        uint256 offset;
        address next;
        uint256 length;
        address module;
    }

    function setup(
        address[] calldata owners,
        uint256 threshold,
        address to,
        bytes calldata data,
        address fallbackHandler,
        address paymentToken,
        uint256 payment,
        address paymentReceiver
    ) external;
    /// @custom:selector getOwners()
    function getOwnersWords() external view returns (OneOwner memory);
    /// @custom:selector getModulesPaginated(address,uint256)
    function getModulesWords(address start, uint256 pageSize) external view returns (OneModule memory);
    function execTransactionFromModule(address to, uint256 value, bytes calldata data, uint8 operation)
        external
        returns (bool);
}

interface ICreateX {
    function deployCreate2(bytes32 salt, bytes calldata initCode) external returns (address);
}

interface ISafeCalldataEncoder {
    function enableModules(address[] calldata modules) external pure returns (bytes memory);
    function transfer(address to, uint256 amount) external pure returns (bytes memory);
}

/// Returns word `index` of ABI-encoded data.
interface ITupleWords {
    function getTupleWord(bytes calldata data, uint256 index) external pure returns (uint256);
    /// @custom:selector getTupleWord(bytes,uint256)
    function getTupleWordAddress(bytes calldata data, uint256 index) external pure returns (address);
}

interface IEq {
    function eq(uint256 a, uint256 b) external pure returns (bool);
}

/// @custom:array
function oneAddress(address a) pure returns (address[] memory list) {
    list = new address[](1);
    list[0] = a;
}

// The blueprint's own constants.
ICreateX constant CREATEX = ICreateX(0xba5Ed099633D3B313e4D5F7bdc1305d3c28ba5Ed);
address constant SAFE_MODULE_SETUP = 0x2dd68b007B46fBe91B9A7c3EDa5A7a1063cB5b47;
address constant SAFE_SENTINEL = 0x0000000000000000000000000000000000000001;
IEq constant SAFE_MATH = IEq(0x3D623B199E290358416415eA7e05B635E442e3c0);
ITupleWords constant TUPLE_WORDS = ITupleWords(0x74DC739B8F98ad0F76Cd8900695DD8D5083E45D3);
/// SafeProxyFactory v1.4.1 proxyCreationCode() ++ uint256(Safe v1.4.1 L1 singleton).
bytes constant SAFE_PROXY_INIT_CODE =
    hex"608060405234801561001057600080fd5b506040516101e63803806101e68339818101604052602081101561003357600080fd5b8101908080519060200190929190505050600073ffffffffffffffffffffffffffffffffffffffff168173ffffffffffffffffffffffffffffffffffffffff1614156100ca576040517f08c379a00000000000000000000000000000000000000000000000000000000081526004018080602001828103825260228152602001806101c46022913960400191505060405180910390fd5b806000806101000a81548173ffffffffffffffffffffffffffffffffffffffff021916908373ffffffffffffffffffffffffffffffffffffffff1602179055505060ab806101196000396000f3fe608060405273ffffffffffffffffffffffffffffffffffffffff600054167fa619486e0000000000000000000000000000000000000000000000000000000060003514156050578060005260206000f35b3660008037600080366000845af43d6000803e60008114156070573d6000fd5b3d6000f3fea264697066735822122003d1488ee65e08fa41e58e888a9865554c535f2c77126a82cb4c0f917f31441364736f6c63430007060033496e76616c69642073696e676c65746f6e20616464726573732070726f766964656400000000000000000000000041675c099f32341bf84bfc5382af534df5c7461a";
