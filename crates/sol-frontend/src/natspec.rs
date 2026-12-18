//! NatSpec, read and checked once per contract and once per function: the position's group,
//! label and tokens, and each instruction's type, names, tokens and slot inputs.

use alloy_primitives::{Address, U256};
use solar::{
    interface::{Ident, Span, Symbol},
    sema::hir::{FunctionId, ItemId, NatSpecKind, Res},
};
use transpiler_core::types::{InputType, InstructionType};

use crate::{R, ctx::Ctx};

/// NatSpec tags this frontend reads, per place. Any other `@custom:` tag is an error.
pub(crate) const CONTRACT_TAGS: &[&str] = &[
    "id",
    "group",
    "label",
    "protocol",
    "debt",
    "position-tokens",
];
/// Contract tags a position reads only from itself, never from its bases.
pub(crate) const OWN_TAGS: &[&str] = &["id", "group", "label"];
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
        let Some(id_tag) = ctx.tag(ctx.contract, "id") else {
            let help = "every position needs a unique position ID";
            let msg = "missing `@custom:id <decimal id>`";
            return Err(ctx.error(contract.name.span, msg, "position", Some(help)));
        };
        let id = decimal(ctx, &id_tag, "position ID")?;
        if id.is_zero() {
            let help = "the Caliber rejects ID 0; use a fresh one";
            let msg = "position ID 0 is reserved";
            return Err(ctx.error(id_tag.span, msg, "here", Some(help)));
        }
        let Some(group) = ctx.tag(ctx.contract, "group") else {
            let msg = "missing `@custom:group <id>`";
            return Err(ctx.error(contract.name.span, msg, "position", None));
        };
        let group_id = decimal(ctx, &group, "group ID")?;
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
        let names: Vec<_> = (f.parameters.iter())
            .map(|&p| gcx.hir.variable(p).name.map(|n| n.to_string()))
            .collect();
        let slot_tags = tags.iter().filter(|t| t.name == "slot");
        for (i, t) in slot_tags.clone().enumerate() {
            let name = slot_name(t);
            if !names.iter().any(|n| n.as_deref() == Some(name)) {
                let msg = format!("`@custom:slot` names no parameter `{name}`");
                return Err(ctx.error(t.span, msg, "here", None));
            }
            if slot_tags.clone().take(i).any(|s| slot_name(s) == name) {
                let msg = format!("repeated `@custom:slot` for `{name}`");
                return Err(ctx.error(t.span, msg, "second slot tag", None));
            }
        }
        let natspec = gcx.natspec_view(fid.into());
        let params = (names.iter().enumerate())
            .map(|(i, name)| {
                let name = name.clone().unwrap_or_default();
                let slot = slot_tags.clone().find(|t| slot_name(t) == name);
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

    /// Rejects tags outside `allowed` and repeated tags, since readers take a tag's first
    /// occurrence. `@custom:slot` repeats once per parameter, and Solar reads each line of a
    /// multi-line comment as its own `@notice`.
    pub(crate) fn check_tags(&self, item: impl Into<ItemId>, allowed: &[&str]) -> R<()> {
        let tags = self.tags(item);
        for (i, t) in tags.iter().enumerate() {
            if t.name != "notice" && !allowed.contains(&t.name.as_str()) {
                let help = format!("this frontend reads only {}", allowed.join(", "));
                let msg = format!("unsupported tag `@custom:{}`", t.name);
                return Err(self.error(t.span, msg, "here", Some(&help)));
            }
            let repeatable = matches!(t.name.as_str(), "slot" | "notice");
            if !repeatable && tags[..i].iter().any(|s| s.name == t.name) {
                let msg = format!("repeated `@custom:{}`", t.name);
                return Err(self.error(t.span, msg, "second tag", Some("write each tag once")));
            }
        }
        Ok(())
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
        l.as_address()
            .ok_or_else(|| self.error(span, format!("`{path}` is not an address"), "here", None))
    }
}

/// A decimal below 2^256. `U256::from_str` alone would also take `0x`, `0o` and `0b` prefixes.
fn decimal(ctx: &Ctx<'_>, tag: &Tag, what: &str) -> R<U256> {
    let digits = !tag.content.is_empty() && tag.content.bytes().all(|b| b.is_ascii_digit());
    (digits.then(|| tag.content.parse::<U256>().ok()).flatten()).ok_or_else(|| {
        let msg = format!("`{}` is not a {what}", tag.content);
        let help = "write one decimal number below 2^256";
        ctx.error(tag.span, msg, "here", Some(help))
    })
}

/// The parameter a `@custom:slot <name> <input type>` tag names.
fn slot_name(tag: &Tag) -> &str {
    tag.content.split_whitespace().next().unwrap_or_default()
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
