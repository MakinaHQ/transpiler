//! Weiroll codegen and rootfile assembly from bound IR.

use miette::{WrapErr, miette};
use std::cmp::Ordering;

use alloy::{
    dyn_abi::{DynSolType, DynSolValue},
    primitives::{Bytes, FixedBytes, U128, U256, keccak256},
};
use weiroll::{
    Planner,
    cmds::{CommandFlags, Literal, ReturnValue, Value},
};

use crate::{
    core::{ir, validate::validate_program},
    types::{
        InputSlotType, MakinaInstruction, NamedMakinaInstruction, Rootfile, RootfileInputSlot,
    },
};

/// The rootfile bitmap has one bit per state slot.
const BITMAP_SLOTS: usize = 128;

/// Validates the program, then lowers it. `lite` applies the Makina Lite accounting rule.
pub fn lower_program(program: &ir::Program, lite: bool) -> miette::Result<Rootfile> {
    validate_program(program, lite)?;
    let instructions = program
        .positions
        .iter()
        .flat_map(|position| &position.instructions)
        .map(lower_instruction)
        .collect::<miette::Result<Vec<_>>>()?;
    Ok(Rootfile::from(instructions).with_tokens(program.tokens.clone()))
}

fn lower_instruction(inst: &ir::Instruction) -> miette::Result<NamedMakinaInstruction> {
    Ok(NamedMakinaInstruction {
        inner: codegen(inst).wrap_err_with(|| {
            format!(
                "could not lower instruction (protocol \"{}\", action \"{}\", label \"{}\")",
                inst.protocol, inst.name, inst.label
            )
        })?,
        instruction_name: inst.name.clone(),
        token_name: inst.label.clone(),
        protocol_name: inst.protocol.clone(),
    })
}

pub fn codegen(inst: &ir::Instruction) -> miette::Result<MakinaInstruction> {
    let action = &inst.action;

    let mut planner = Planner::default();
    let mut checked_slots = Vec::new();
    let mut return_values = Vec::new();

    for call in action.calls.iter() {
        let args = transpile_parameters(
            &call.args,
            &action.slots,
            &return_values,
            &mut checked_slots,
        )?;

        let (return_types, mut command_flags) = resolve_call_metadata(call);

        let value = call
            .value
            .as_ref()
            .map(|value| transpile_call_value(value, &action.slots, &mut checked_slots))
            .transpose()?;
        if value.is_some() {
            command_flags =
                (command_flags & !CommandFlags::CALLTYPE_MASK) | CommandFlags::CALL_WITH_VALUE;
        }

        return_values.push(
            planner
                .call(
                    call.target,
                    command_flags,
                    call.selector.into(),
                    args,
                    return_types,
                    value,
                )
                .map_err(|err| miette!("could not add call: {err}"))?,
        );
    }

    for output in &action.outputs {
        if let ir::Output::Return(index) = output
            && *index >= action.calls.len()
        {
            return Err(miette!(
                "output return {index} is out of range ({} calls)",
                action.calls.len()
            ));
        }
    }
    let reserved_slots = transpile_reserved_slots(action, &return_values, &mut checked_slots);
    let inputs_slots = transpile_input_slots(action)?;
    let (commands, state) = planner
        .plan(reserved_slots)
        .map_err(|err| miette!("{}", err))?;
    if state.len() > BITMAP_SLOTS {
        return Err(miette!(
            "planned state has {} slots, but the bitmap covers at most {BITMAP_SLOTS}",
            state.len()
        ));
    }
    let bitmap = generate_bitmap(&state, &checked_slots);

    Ok(MakinaInstruction {
        position_id: inst.position_id,
        description: inst.description.clone(),
        is_debt: inst.is_debt,
        group_id: inst.group_id,
        instruction_type: inst.instruction_type,
        affected_tokens: inst.affected_tokens.clone(),
        position_tokens: inst.position_tokens.clone(),
        commands: commands.iter().map(|c| FixedBytes::from_slice(c)).collect(),
        state,
        bitmap,
        inputs_slots,
    })
}

fn transpile_parameters(
    parameters: &[ir::Operand],
    slots: &[ir::Slot],
    return_values: &[ReturnValue],
    checked_slots: &mut Vec<Bytes>,
) -> miette::Result<Vec<Value>> {
    let mut result = Vec::new();

    for parameter in parameters.iter() {
        let value = transpile_parameter(parameter, slots, return_values, checked_slots)?;

        result.push(value);
    }

    Ok(result)
}

fn transpile_parameter(
    parameter: &ir::Operand,
    slots: &[ir::Slot],
    return_values: &[ReturnValue],
    checked_slots: &mut Vec<Bytes>,
) -> miette::Result<Value> {
    Ok(match parameter {
        ir::Operand::Literal(literal) => {
            let (encoded, is_dynamic) = transpile_literal(literal);

            checked_slots.push(encoded.clone());

            Value::Literal(Literal::new(encoded, is_dynamic))
        }
        ir::Operand::Slot(index) => {
            let input = slots.get(*index).ok_or_else(|| {
                miette!(
                    "slot operand {index} is out of range ({} input slots)",
                    slots.len()
                )
            })?;

            let name_hash: Bytes = keccak256(input.name.as_bytes()).into();

            Value::Literal(Literal::new(name_hash, is_type_dynamic(&input.ty)))
        }
        ir::Operand::Return(index) => Value::Return(
            return_values
                .get(*index)
                .ok_or_else(|| {
                    miette!(
                        "return operand {index} does not refer to an earlier call (call {})",
                        return_values.len()
                    )
                })?
                .clone(),
        ),
        ir::Operand::Array(params) => Value::Array(transpile_parameters(
            params,
            slots,
            return_values,
            checked_slots,
        )?),
        ir::Operand::Tuple(params) => Value::Tuple(transpile_parameters(
            params,
            slots,
            return_values,
            checked_slots,
        )?),
        ir::Operand::FixedArray(params) => Value::FixedArray(transpile_parameters(
            params,
            slots,
            return_values,
            checked_slots,
        )?),
    })
}

/// Resolves a call's native value to the 32-byte word weiroll puts in the state.
///
/// weiroll-rs only takes the value as a `U256` literal, so a slot is passed as its
/// placeholder word `keccak256(name)`. The planner deduplicates literals by their bytes, so
/// the value shares the state slot of the input slot's reserved placeholder.
fn transpile_call_value(
    value: &ir::Operand,
    slots: &[ir::Slot],
    checked_slots: &mut Vec<Bytes>,
) -> miette::Result<U256> {
    match value {
        ir::Operand::Literal(literal) => {
            let (encoded, _) = transpile_literal(literal);
            checked_slots.push(encoded.clone());
            Ok(U256::from_be_slice(&encoded))
        }
        ir::Operand::Slot(index) => {
            let input = slots.get(*index).ok_or_else(|| {
                miette!(
                    "slot operand {index} is out of range ({} input slots)",
                    slots.len()
                )
            })?;
            Ok(U256::from_be_bytes(keccak256(input.name.as_bytes()).0))
        }
        _ => Err(miette!("call value must be a literal or a slot operand")),
    }
}

/// Encodes a literal operand and returns it with its weiroll dynamic flag.
///
/// Quirk kept for root parity: input literals use `abi_encode_params`, while blueprint
/// scalars use `abi_encode` with the length prefix dropped for bytes/string. The two agree
/// for every static value.
fn transpile_literal(literal: &ir::Literal) -> (Bytes, bool) {
    match literal {
        ir::Literal::Input(value) => {
            let encoded: Bytes = match value {
                DynSolValue::String(_) => value.abi_encode_params().into_iter().skip(32).collect(),
                _ => value.abi_encode_params().into(),
            };

            (encoded, value.is_dynamic())
        }
        ir::Literal::Scalar(value) => {
            let mut encoded = value.abi_encode();

            if matches!(value, DynSolValue::String(_) | DynSolValue::Bytes(_)) {
                encoded = encoded.iter().skip(32).cloned().collect();
            }

            (encoded.into(), value.is_dynamic())
        }
    }
}

fn transpile_reserved_slots(
    action: &ir::Action,
    return_values: &[ReturnValue],
    checked_slots: &mut Vec<Bytes>,
) -> Vec<Value> {
    let mut reserved_slots: Vec<_> = action
        .outputs
        .iter()
        .map(|rs| match rs {
            ir::Output::Return(index) => Value::Return(return_values[*index].clone()),
            ir::Output::Literal(value) => {
                let encoded: Bytes = value.abi_encode_params().into();
                checked_slots.push(encoded.clone());
                Value::Literal(Literal::new(encoded, false))
            }
        })
        .collect();

    // Quirk kept for root parity: these placeholders are dynamic only for bytes, string and
    // arrays, while the same slot used as a call argument goes through `is_type_dynamic`
    // (which also treats tuples with dynamic members as dynamic).
    reserved_slots.extend(action.slots.iter().map(|is| {
        let is_dynamic = matches!(
            is.ty,
            DynSolType::Bytes | DynSolType::String | DynSolType::Array(_)
        );
        Value::Literal(Literal::new(keccak256(&is.name).into(), is_dynamic))
    }));

    reserved_slots
}

fn transpile_input_slots(action: &ir::Action) -> miette::Result<Vec<RootfileInputSlot>> {
    action
        .slots
        .iter()
        .enumerate()
        .map(|(i, v)| {
            Ok(RootfileInputSlot {
                name: v.name.clone(),
                description: v.description.clone(),
                r#type: InputSlotType::try_from(v.ty.clone())
                    .map_err(|err| miette!("input slot \"{}\": {err}", v.name))?,
                index: i + action.outputs.len(),
                input_type: v.input_type.clone(),
                meta_type: v.meta_type.clone(),
            })
        })
        .collect()
}

/// Quirk kept for root parity: a state slot is checked when its bytes equal any checked
/// literal, so a slot whose value happens to match a literal (e.g. a placeholder) is
/// checked too.
fn generate_bitmap(state: &[Bytes], checked_slots: &[Bytes]) -> U128 {
    let mut bitmap = 0u128;
    for (i, s) in state.iter().enumerate() {
        if checked_slots.contains(s) {
            bitmap |= 1u128 << (127 - i);
        }
    }
    U128::from(bitmap)
}

fn is_type_dynamic(ty: &DynSolType) -> bool {
    match ty {
        DynSolType::Address
        | DynSolType::Function
        | DynSolType::Bool
        | DynSolType::Uint(..)
        | DynSolType::Int(..)
        | DynSolType::FixedBytes(..) => false,
        DynSolType::Bytes | DynSolType::String | DynSolType::Array(_) => true,
        DynSolType::Tuple(tuple) => tuple.iter().any(is_type_dynamic),
        DynSolType::FixedArray(inner, _) => is_type_dynamic(inner),
        DynSolType::CustomStruct { tuple, .. } => tuple.iter().any(is_type_dynamic),
    }
}

fn resolve_call_metadata(call: &ir::Call) -> (DynSolType, CommandFlags) {
    // Quirk kept for root parity: a call with no declared return is planned as returning
    // `bool`.
    let mut return_type = call
        .returns
        .clone()
        .unwrap_or_else(|| DynSolType::Tuple(vec![DynSolType::Bool]));

    // we always want the return type to be a tuple
    if !matches!(return_type, DynSolType::Tuple(_)) {
        return_type = DynSolType::Tuple(vec![return_type]);
    }

    let mut command_flags = CommandFlags::CALL;

    if let DynSolType::Tuple(t) = return_type.clone() {
        match t.len().cmp(&1) {
            Ordering::Greater => command_flags |= CommandFlags::TUPLE_RETURN,
            Ordering::Equal => return_type = t[0].clone(),
            Ordering::Less => (),
        }
    };

    (return_type, command_flags)
}

#[cfg(test)]
mod test {
    use alloy::{
        dyn_abi::{DynSolType, DynSolValue},
        primitives::{Address, Selector, U256},
    };

    use crate::{
        core::{codegen::codegen, ir},
        types::InstructionType,
    };

    fn call(args: Vec<ir::Operand>) -> ir::Call {
        ir::Call {
            target: Address::repeat_byte(0xee),
            selector: Selector::repeat_byte(0x11),
            args,
            value: None,
            returns: Some(DynSolType::Uint(256)),
        }
    }

    fn literal(value: u64) -> ir::Operand {
        ir::Operand::Literal(ir::Literal::Scalar(DynSolValue::Uint(
            U256::from(value),
            256,
        )))
    }

    fn instruction(calls: Vec<ir::Call>) -> ir::Instruction {
        ir::Instruction {
            protocol: "p".into(),
            name: "a".into(),
            label: "l".into(),
            position_id: U256::ZERO,
            group_id: U256::ZERO,
            is_debt: false,
            instruction_type: InstructionType::Management,
            affected_tokens: vec![],
            position_tokens: vec![],
            description: None,
            action: ir::Action {
                calls,
                outputs: vec![],
                slots: vec![ir::Slot {
                    name: "s".into(),
                    ty: DynSolType::Uint(256),
                    description: None,
                    input_type: None,
                    meta_type: None,
                }],
            },
        }
    }

    fn err(inst: &ir::Instruction) -> String {
        codegen(inst).unwrap_err().to_string()
    }

    #[test]
    fn rejects_invalid_direct_ir() {
        let ret = ir::Operand::Return;
        let mut inst = instruction(vec![call(vec![]), call(vec![ret(0), ir::Operand::Slot(0)])]);
        inst.action.outputs = vec![ir::Output::Return(1)];
        assert_eq!(codegen(&inst).unwrap().commands.len(), 2);

        inst.action.outputs = vec![ir::Output::Return(2)];
        assert!(err(&inst).contains("output return 2 is out of range (2 calls)"));
        inst.action.outputs.clear();

        inst.action.calls[1].args[1] = ir::Operand::Slot(1);
        assert!(err(&inst).contains("slot operand 1 is out of range (1 input slots)"));

        inst.action.calls[1].args = vec![ret(1)];
        assert!(err(&inst).contains("return operand 1 does not refer to an earlier call (call 1)"));
        inst.action.calls[1].args = vec![ret(5)];
        assert!(err(&inst).contains("return operand 5 does not refer to an earlier call (call 1)"));
        inst.action.calls[0].args = vec![ir::Operand::Tuple(vec![ret(1)])];
        assert!(err(&inst).contains("return operand 1 does not refer to an earlier call (call 0)"));

        let mut inst = instruction(vec![]);
        inst.action.slots[0].ty = DynSolType::FixedBytes(4);
        assert!(err(&inst).contains("input slot \"s\": unsupported input slot type bytes4"));
    }

    #[test]
    fn rejects_calls_beyond_command_width() {
        let args = |n: u64| (0..n).map(literal).collect::<Vec<_>>();
        assert_eq!(
            codegen(&instruction(vec![call(args(32))]))
                .unwrap()
                .commands
                .len(),
            2
        );
        assert!(
            err(&instruction(vec![call(args(33))])).contains(
                "call 0 needs 33 argument indices, but a weiroll command holds at most 32"
            )
        );
        let array = |n| ir::Operand::Array(args(n));
        assert!(codegen(&instruction(vec![call(vec![array(29)])])).is_ok());
        let fixed = ir::Operand::FixedArray(args(32));
        assert!(codegen(&instruction(vec![call(vec![fixed])])).is_ok());
        let tuple = |n: u64| {
            let bytes = DynSolValue::Bytes(vec![1, 2, 3]);
            let mut members = vec![ir::Operand::Literal(ir::Literal::Scalar(bytes))];
            members.extend(args(n - 1));
            ir::Operand::Tuple(members)
        };
        assert!(codegen(&instruction(vec![call(vec![tuple(30)])])).is_ok());
        assert!(err(&instruction(vec![call(vec![tuple(31)])])).contains("needs 33"));
        assert!(err(&instruction(vec![call(vec![array(30)])])).contains("needs 33"));
    }

    #[test]
    fn rejects_state_beyond_bitmap() {
        let planned = |literals: u64| {
            let values: Vec<_> = (0..literals).collect();
            let calls = values
                .chunks(6)
                .map(|chunk| call(chunk.iter().copied().map(literal).collect()));
            let mut inst = instruction(calls.collect());
            inst.action.outputs = vec![ir::Output::Literal(DynSolValue::Uint(U256::MAX, 256))];
            codegen(&inst)
        };

        let full = planned(126).unwrap();
        assert_eq!(full.state.len(), 128);
        assert_eq!(full.bitmap.to::<u128>() & 1, 1);
        assert!(
            planned(127)
                .unwrap_err()
                .to_string()
                .contains("planned state has 129 slots, but the bitmap covers at most 128")
        );
    }
}
