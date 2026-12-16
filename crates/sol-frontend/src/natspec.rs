//! NatSpec, read and checked once per contract and once per function: the position's group,
//! label and tokens, and each instruction's type, names, tokens and slot inputs.

use alloy_primitives::{Address, U256};
use solar::{
    interface::{Ident, Span, Symbol},
    sema::hir::{FunctionId, ItemId, NatSpecKind, Res},
};
use transpiler::types::{InputType, InstructionType};

use crate::{R, ctx::Ctx, types::literal_value};

/// NatSpec tags this frontend reads, per place. Any other `@custom:` tag is an error.
pub(crate) const CONTRACT_TAGS: &[&str] = &[
    "id",
    "group",
    "label",
    "protocol",
    "debt",
    "position-tokens",
];
const FUNCTION_TAGS: &[&str] = &[
    "management",
    "accounting",
    "harvest",
    "flashloan",
    "affected",
    "slot",
    "protocol",
    "label",
    "action",
];

pub(crate) struct Tag {
    pub(crate) name: String,
    pub(crate) content: String,
    pub(crate) span: Span,
}

/// What a position contract declares about itself and, where YAML inherits, its bases.
pub(crate) struct ContractSpec {
    /// The contract's own `@custom:id`. IDs are never inherited, derived or generated.
    pub(crate) id: U256,
    pub(crate) group_id: U256,
    /// The contract's own `@custom:label`, the default for its instructions.
    label: Option<String>,
    /// The first `@custom:protocol` on the contract or its bases, most derived first.
    protocol: Option<String>,
    pub(crate) is_debt: bool,
    /// Like the YAML frontend's, they apply to the accounting instruction only.
    pub(crate) position_tokens: Vec<Address>,
    pub(crate) description: Option<String>,
}

/// What an external function declares about its instruction.
pub(crate) struct FunctionSpec {
    pub(crate) kind: InstructionType,
    pub(crate) name: String,
    pub(crate) label: String,
    pub(crate) protocol: String,
    pub(crate) affected: Vec<Address>,
    /// One per parameter, in order.
    pub(crate) params: Vec<SlotSpec>,
}

/// A parameter's `@param` description and `@custom:slot <name> <input type>`.
pub(crate) struct SlotSpec {
    pub(crate) description: Option<String>,
    pub(crate) input_type: Option<InputType>,
}

impl ContractSpec {
    pub(crate) fn parse(ctx: &Ctx<'_>) -> R<Self> {
        let contract = ctx.gcx.hir.contract(ctx.contract);
        let inherited = |name: &str| {
            (contract.linearized_bases.iter()).find_map(|&b| Some((b, ctx.tag(b, name)?)))
        };
        let ids: Vec<_> = (ctx.tags(ctx.contract).into_iter())
            .filter(|t| t.name == "id")
            .collect();
        let id = match &ids[..] {
            [] => {
                let help = format!(
                    "add `/// @custom:id {}` (freshly random) and commit it; an open position keeps its ID for life",
                    fresh_id()
                );
                let msg = "missing `@custom:id <decimal id>`";
                return Err(ctx.error(contract.name.span, msg, "position", Some(&help)));
            }
            [t] => position_id(ctx, t)?,
            [_, t, ..] => {
                let help = "a position has exactly one ID";
                return Err(ctx.error(t.span, "repeated `@custom:id`", "second ID", Some(help)));
            }
        };
        let group_id = (ctx.tag(ctx.contract, "group"))
            .and_then(|t| t.content.parse::<U256>().ok())
            .ok_or_else(|| {
                let msg = "missing `@custom:group <id>`";
                ctx.error(contract.name.span, msg, "position", None)
            })?;
        let position_tokens = match inherited("position-tokens") {
            Some((base, t)) => ctx.token_list(&t, base.into())?,
            None => vec![],
        };
        Ok(Self {
            id,
            group_id,
            label: ctx.tag(ctx.contract, "label").map(|t| t.content),
            protocol: inherited("protocol").map(|(_, t)| t.content),
            is_debt: inherited("debt").is_some(),
            position_tokens,
            description: ctx.tag(ctx.contract, "notice").map(|t| t.content),
        })
    }
}

impl FunctionSpec {
    pub(crate) fn parse(ctx: &Ctx<'_>, fid: FunctionId, contract: &ContractSpec) -> R<Self> {
        ctx.check_tags(fid, FUNCTION_TAGS)?;
        let gcx = ctx.gcx;
        let f = gcx.hir.function(fid);
        let fname = f.name.unwrap();
        let position = gcx.hir.contract(ctx.contract).name.span;
        let tags = ctx.tags(fid);
        let find = |name: &str| tags.iter().find(|t| t.name == name);
        let kinds = [
            ("management", InstructionType::Management),
            ("accounting", InstructionType::Accounting),
            ("harvest", InstructionType::Harvest),
            ("flashloan", InstructionType::FlashloanManagement),
        ];
        let kind = match kinds
            .iter()
            .filter(|(n, _)| find(n).is_some())
            .collect::<Vec<_>>()[..]
        {
            [(_, kind)] => *kind,
            _ => {
                return Err(ctx.error(
                    fname.span,
                    format!(
                        "`{fname}` needs exactly one of `@custom:management`, `@custom:accounting`, `@custom:harvest` or `@custom:flashloan`"
                    ),
                    "position function",
                    None,
                ));
            }
        };
        let Some(affected) = find("affected") else {
            let msg = "missing `@custom:affected <tokens>` (or `none`)";
            return Err(ctx.error(fname.span, msg, "position function", None));
        };
        // A function's own label and protocol override its contract's, as an instruction's
        // label and a blueprint's protocol do.
        let label = (find("label").map(|t| t.content.clone()))
            .or_else(|| contract.label.clone())
            .ok_or_else(|| ctx.error(position, "missing `@custom:label`", "position", None))?;
        let protocol = (find("protocol").map(|t| t.content.clone()))
            .or_else(|| contract.protocol.clone())
            .ok_or_else(|| {
                ctx.error(
                    position,
                    "no base declares `@custom:protocol`",
                    "position",
                    None,
                )
            })?;
        let natspec = gcx.natspec_view(fid.into());
        let params = (f.parameters.iter().enumerate())
            .map(|(i, &p)| {
                let name = gcx
                    .hir
                    .variable(p)
                    .name
                    .map(|n| n.to_string())
                    .unwrap_or_default();
                let slot = tags.iter().find(|t| {
                    t.name == "slot" && t.content.split_whitespace().next() == Some(name.as_str())
                });
                Ok(SlotSpec {
                    description: natspec
                        .parameter(i)
                        .first()
                        .map(|t| t.content().trim().to_owned()),
                    input_type: slot.map(|t| ctx.input_type(t, &name, fid)).transpose()?,
                })
            })
            .collect::<R<_>>()?;
        Ok(Self {
            kind,
            // `@custom:action` names the blueprint action when one position uses it several
            // times, which Solidity cannot name alike.
            name: find("action").map_or_else(|| snake_case(fname.as_str()), |t| t.content.clone()),
            label,
            protocol,
            affected: ctx.token_list(affected, fid.into())?,
            params,
        })
    }
}

impl Ctx<'_> {
    /// `@custom:<name>` tags and `@notice`, in source order.
    pub(crate) fn tags(&self, item: impl Into<ItemId>) -> Vec<Tag> {
        let natspec = self.gcx.natspec_view(item.into());
        (natspec.items().iter())
            .filter_map(|t| {
                let name = match t.kind {
                    NatSpecKind::Custom { name } => name.to_string(),
                    NatSpecKind::Notice => "notice".into(),
                    _ => return None,
                };
                let content = t.content().trim().to_owned();
                Some(Tag {
                    name,
                    content,
                    span: t.span,
                })
            })
            .collect()
    }

    pub(crate) fn tag(&self, item: impl Into<ItemId>, name: &str) -> Option<Tag> {
        self.tags(item).into_iter().find(|t| t.name == name)
    }

    pub(crate) fn check_tags(&self, item: impl Into<ItemId>, allowed: &[&str]) -> R<()> {
        let tags = self.tags(item);
        match tags
            .iter()
            .find(|t| t.name != "notice" && !allowed.contains(&t.name.as_str()))
        {
            Some(t) => Err(self.error(
                t.span,
                format!("unsupported tag `@custom:{}`", t.name),
                "here",
                Some(&format!("this frontend reads only {}", allowed.join(", "))),
            )),
            None => Ok(()),
        }
    }

    /// The addresses `@custom:<tag> A, B` (or `none`) names, resolved in `scope`.
    fn token_list(&self, tag: &Tag, scope: ItemId) -> R<Vec<Address>> {
        if tag.content == "none" {
            return Ok(vec![]);
        }
        (tag.content.split([',', ' ']))
            .filter(|s| !s.is_empty())
            .map(|s| self.natspec_address(s, scope, tag.span))
            .collect()
    }

    /// The input type in `@custom:slot <name> amount(<token>)` or `... relative`.
    fn input_type(&self, tag: &Tag, name: &str, fid: FunctionId) -> R<InputType> {
        let rest = tag.content[name.len()..].trim();
        if rest == "relative" {
            return Ok(InputType::Relative {});
        }
        match rest
            .strip_prefix("amount(")
            .and_then(|r| r.strip_suffix(')'))
        {
            Some(path) => Ok(InputType::Amount {
                token: self.natspec_address(path, fid.into(), tag.span)?,
            }),
            None => Err(self.error(
                tag.span,
                format!("unknown slot input type `{rest}`"),
                "here",
                Some("write `amount(<token>)` or `relative`"),
            )),
        }
    }

    /// Resolves a name written in NatSpec, such as `TOKEN`, in `scope`, to an address
    /// constant or immutable.
    fn natspec_address(&self, path: &str, scope: ItemId, span: Span) -> R<Address> {
        let segments: Vec<_> = (path.split('.'))
            .map(|s| Ident::with_dummy_span(Symbol::intern(s.trim())))
            .collect();
        let item = self.gcx.hir.item(scope);
        let contract = match scope {
            ItemId::Contract(c) => Some(c),
            _ => item.contract(),
        };
        let res = (self
            .gcx
            .source_path_resolutions(&segments, item.source(), contract))
        .and_then(|r| r.last().and_then(|r| r.first().copied()));
        let Some(Res::Item(ItemId::Variable(vid))) = res else {
            let msg = format!("`{path}` does not name a constant or immutable");
            return Err(self.error(span, msg, "here", None));
        };
        let l = self.constant(vid, span)?;
        literal_value(&l)
            .as_address()
            .ok_or_else(|| self.error(span, format!("`{path}` is not an address"), "here", None))
    }
}

/// A nonzero decimal below 2^256, as the Caliber accepts it.
fn position_id(ctx: &Ctx<'_>, tag: &Tag) -> R<U256> {
    let digits = !tag.content.is_empty() && tag.content.bytes().all(|b| b.is_ascii_digit());
    let id = digits.then(|| tag.content.parse::<U256>().ok()).flatten();
    match id {
        Some(id) if id.is_zero() => {
            let help = format!(
                "the Caliber rejects ID 0; use a fresh one, such as {}",
                fresh_id()
            );
            Err(ctx.error(tag.span, "position ID 0 is reserved", "here", Some(&help)))
        }
        Some(id) => Ok(id),
        None => Err(ctx.error(
            tag.span,
            format!("`{}` is not a position ID", tag.content),
            "here",
            Some("write one decimal number below 2^256"),
        )),
    }
}

/// A random nonzero 128-bit ID for the author to paste and commit. Only diagnostics call it.
pub(crate) fn fresh_id() -> u128 {
    rand::random::<u128>().max(1)
}

fn snake_case(name: &str) -> String {
    let mut out = String::new();
    for (i, ch) in name.chars().enumerate() {
        if ch.is_ascii_uppercase() {
            if i > 0 {
                out.push('_');
            }
            out.push(ch.to_ascii_lowercase());
        } else {
            out.push(ch);
        }
    }
    out
}
