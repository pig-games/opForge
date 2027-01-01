// SPDX-License-Identifier: GPL-3.0-or-later
//! Immutable operands in package order. A bad field is a deferred error:
//! an earlier mismatch can make it unreachable for a particular instruction.

use crate::selector_encoding_utils::{
    parse_register_class_choice, parse_register_index, RegisterIndexTransform,
};
use opcore::parser::UnaryOp;
use package::{
    MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR, MODE_SELECTOR_PLAN_DUPLICATE_REGISTER_PREFIX,
    MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX, MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX,
    MODE_SELECTOR_PLAN_INDIRECT_TUPLE_QUALIFIED_REGISTER_PREFIX,
    MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX,
    MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX, MODE_SELECTOR_PLAN_INPUT_SEPARATOR,
    MODE_SELECTOR_PLAN_LITERAL_PREFIX, MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR,
    MODE_SELECTOR_PLAN_MEMBER_SHAPE_PREFIX, MODE_SELECTOR_PLAN_OUT_OF_RANGE_PREFIX,
    MODE_SELECTOR_PLAN_REGISTER_MASK_PREFIX, MODE_SELECTOR_PLAN_REGISTER_OR_NAMED_RANGE_PREFIX,
    MODE_SELECTOR_PLAN_REGISTER_QUALIFIER_SEPARATOR, MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX,
    MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX, MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX,
    MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX, MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR,
    MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX,
    MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX,
};

pub(super) fn split_semantic_diagnostic(spec: &str) -> (&str, Option<&str>) {
    spec.split_once(MODE_SELECTOR_PLAN_DIAGNOSTIC_SEPARATOR)
        .map_or((spec, None), |(program, code)| {
            (program, (!code.is_empty()).then_some(code))
        })
}

#[derive(Debug)]
pub(super) enum Plan {
    Branch(Branch),
    Reject {
        code: Box<str>,
        captures: Box<[Result<Capture, String>]>,
        inputs: Inputs,
    },
    Sequence {
        steps: Box<[Result<Step, String>]>,
        diagnostic: Option<Box<str>>,
    },
    Inputs {
        program: Box<str>,
        inputs: Inputs,
        diagnostic: Option<Box<str>>,
    },
    Other,
}

#[derive(Debug)]
pub(super) enum Step {
    Project {
        // A match step performs all the same checks without encoding its values.
        program: Option<Box<str>>,
        inputs: Inputs,
    },
    Fixup(Box<str>, Box<str>),
}

impl Plan {
    pub(super) fn decode(plan: &str) -> Result<Self, String> {
        if let Some(spec) = plan.strip_prefix(MODE_SELECTOR_PLAN_SEMANTIC_SEQUENCE_PREFIX) {
            let (sequence, diagnostic) = split_semantic_diagnostic(spec);
            return Ok(Self::Sequence {
                steps: sequence.split(';').map(Step::decode).collect(),
                diagnostic: diagnostic.map(Into::into),
            });
        }
        if let Some(spec) = plan.strip_prefix(MODE_SELECTOR_PLAN_SEMANTIC_INPUTS_PREFIX) {
            let (spec, diagnostic) = split_semantic_diagnostic(spec);
            let (program, inputs) = spec
                .split_once(MODE_SELECTOR_PLAN_INPUT_SEPARATOR)
                .ok_or("semantic inputs operand plan is missing its input list")?;
            if program.is_empty() {
                return Err("semantic inputs operand plan is missing a program id".into());
            }
            return Ok(Self::Inputs {
                program: program.into(),
                inputs: Inputs::decode(inputs),
                diagnostic: diagnostic.map(Into::into),
            });
        }
        if let Some(spec) = plan.strip_prefix(MODE_SELECTOR_PLAN_SEMANTIC_BRANCH_PREFIX) {
            return Branch::decode(spec).map(Self::Branch);
        }
        if let Some(spec) = plan.strip_prefix(MODE_SELECTOR_PLAN_SEMANTIC_REJECT_PREFIX) {
            let (code, plan) = spec
                .split_once(MODE_SELECTOR_PLAN_INPUT_SEPARATOR)
                .ok_or("semantic reject operand plan is missing its input list")?;
            // Capture predicates run in source order before ordinary projections.
            // A failed predicate can hide any later error in either list.
            let mut captures = Vec::new();
            let mut ordinary = Vec::new();
            for source in plan.split(',') {
                if let Some(spec) = source.strip_prefix(MODE_SELECTOR_PLAN_OUT_OF_RANGE_PREFIX) {
                    captures.push(Capture::range(source, spec));
                } else if let Some(index) =
                    source.strip_prefix(MODE_SELECTOR_PLAN_DUPLICATE_REGISTER_PREFIX)
                {
                    captures.push(index.parse().map(Capture::Duplicate).map_err(|_| {
                        format!(
                        "semantic duplicate-register source '{source}' has an invalid expression"
                    )
                    }));
                } else {
                    ordinary.push(source);
                }
            }
            return Ok(Self::Reject {
                code: code.into(),
                captures: captures.into(),
                inputs: Inputs::for_rejection(&ordinary),
            });
        }
        Ok(Self::Other)
    }
}

#[derive(Debug)]
pub(super) enum Capture {
    Range { index: usize, min: i64, max: i64 },
    Duplicate(usize),
}

impl Capture {
    fn range(source: &str, spec: &str) -> Result<Self, String> {
        let Some((index, bounds)) = spec.split_once(".min") else {
            return Err(format!(
                "semantic out-of-range source '{source}' requires a minimum"
            ));
        };
        let Some((min, max)) = bounds.split_once(".max") else {
            return Err(format!(
                "semantic out-of-range source '{source}' requires a maximum"
            ));
        };
        let index = index.parse::<usize>().map_err(|_| {
            format!("semantic out-of-range source '{source}' has an invalid expression")
        })?;
        let min = min.parse::<i64>().map_err(|_| {
            format!("semantic out-of-range source '{source}' has an invalid minimum")
        })?;
        let max = max.parse::<i64>().map_err(|_| {
            format!("semantic out-of-range source '{source}' has an invalid maximum")
        })?;
        Ok(Self::Range { index, min, max })
    }
}

#[derive(Debug)]
pub(super) struct Branch {
    pub(super) program: Box<str>,
    pub(super) diagnostic: Option<Box<str>>,
    pub(super) target: Option<Box<str>>,
    pub(super) opcode: u8,
    pub(super) requested_candidate: Option<u8>,
    pub(super) automatic_class: u8,
}

impl Branch {
    fn decode(spec: &str) -> Result<Self, String> {
        let (program_and_inputs, diagnostic) = split_semantic_diagnostic(spec);
        let (program, inputs) = program_and_inputs
            .split_once(MODE_SELECTOR_PLAN_INPUT_SEPARATOR)
            .ok_or("semantic branch operand plan is missing its input list")?;
        let mut fields = inputs.split(',');
        let [Some(opcode), Some(target), Some(candidate), Some(class), None] =
            std::array::from_fn(|_| fields.next())
        else {
            return Err(
                "semantic branch operand plan requires opcode,expr0,candidate,class".into(),
            );
        };
        let target = package::branch_target_value_program(target)?.map(Into::into);
        let opcode = opcode
            .parse()
            .map_err(|_| "semantic branch opcode is invalid")?;
        let requested_candidate = if candidate == "auto" {
            None
        } else {
            Some(
                candidate
                    .parse()
                    .map_err(|_| "semantic branch candidate is invalid")?,
            )
        };
        let automatic_class = class
            .parse()
            .map_err(|_| "semantic branch automatic class is invalid")?;
        Ok(Self {
            program: program.into(),
            diagnostic: diagnostic.map(Into::into),
            target,
            opcode,
            requested_candidate,
            automatic_class,
        })
    }
}

impl Step {
    fn decode(step: &str) -> Result<Self, String> {
        let (kind, rest) = step
            .split_once(':')
            .ok_or("semantic sequence step is missing its kind")?;
        let (program, inputs) = rest
            .split_once(MODE_SELECTOR_PLAN_INPUT_SEPARATOR)
            .ok_or("semantic sequence step is missing its input list")?;
        match kind {
            "match" | "encode" => Ok(Self::Project {
                program: (kind == "encode").then(|| program.into()),
                inputs: Inputs::decode(inputs),
            }),
            "fixup" => Ok(Self::Fixup(program.into(), inputs.into())),
            _ => Err(format!(
                "semantic sequence step kind '{kind}' is unsupported"
            )),
        }
    }
}

#[derive(Debug)]
pub(super) struct Inputs(pub(super) Box<[Result<Source, String>]>);

impl Inputs {
    pub(super) fn for_rejection(sources: &[&str]) -> Self {
        // No sources means captures alone decide the result. One empty field
        // is the spelling of a missing input list.
        if sources == [""] {
            return Self(Box::new([Err(
                "semantic inputs operand plan has no inputs".into(),
            )]));
        }
        Self(
            sources
                .iter()
                .map(|source| Source::decode(source))
                .collect(),
        )
    }

    pub(super) fn decode(plan: &str) -> Self {
        if plan.is_empty() {
            return Self(Box::new([]));
        }
        Self(plan.split(',').map(Source::decode).collect())
    }
}

#[derive(Debug)]
pub(super) struct RegisterRange {
    pub(super) index: usize,
    pub(super) classes: Box<[u16]>,
    pub(super) prefix: Box<str>,
    pub(super) minimum: u32,
    pub(super) maximum: u32,
}

#[derive(Debug)]
pub(super) enum Source {
    Literal(i64),
    Register {
        index: usize,
        class: u16,
        projection: RegisterIndexTransform,
    },
    Indirect {
        index: usize,
        class: u16,
        alternative: Option<u16>,
        unary: Option<UnaryOp>,
    },
    Tuple {
        index: usize,
        item: usize,
        qualifier: Option<Box<str>>,
        class: u16,
    },
    Arity {
        index: usize,
        expected: usize,
    },
    MemberShape {
        index: usize,
        field: Box<str>,
    },
    Expression(usize),
    Target {
        index: usize,
        atomic: bool,
    },
    TupleValue {
        index: usize,
        item: usize,
    },
    RegisterRange(Box<RegisterRange>),
    RegisterMask {
        index: usize,
        mappings: Box<[(u16, u16)]>,
        reverse_bits: bool,
    },
    // Extended sources retain their original text for the runtime evaluator.
    Runtime(Box<str>),
}

impl Source {
    pub(super) fn decode(source: &str) -> Result<Self, String> {
        if let Some(spec) =
            source.strip_prefix(MODE_SELECTOR_PLAN_INDIRECT_TUPLE_QUALIFIED_REGISTER_PREFIX)
        {
            return Self::tuple_register(source, spec, true);
        }
        if let Some(spec) = source.strip_prefix(MODE_SELECTOR_PLAN_INDIRECT_TUPLE_REGISTER_PREFIX) {
            return Self::tuple_register(source, spec, false);
        }
        let indirect = source
            .strip_prefix(MODE_SELECTOR_PLAN_INDIRECT_REGISTER_PREFIX)
            .map(|spec| (spec, None))
            .or_else(|| {
                source
                    .strip_prefix(MODE_SELECTOR_PLAN_UNARY_PLUS_INDIRECT_REGISTER_PREFIX)
                    .map(|spec| (spec, Some(UnaryOp::Plus)))
            })
            .or_else(|| {
                source
                    .strip_prefix(MODE_SELECTOR_PLAN_UNARY_MINUS_INDIRECT_REGISTER_PREFIX)
                    .map(|spec| (spec, Some(UnaryOp::Minus)))
            });
        if let Some((spec, unary)) = indirect {
            let kind = if unary.is_some() {
                "unary indirect"
            } else {
                "indirect"
            };
            if spec.contains(".classes") {
                let (index, first, second, transform) = parse_register_class_choice(spec, source)?;
                if transform != RegisterIndexTransform::IDENTITY {
                    return Err(format!(
                        "wrapped register class choice '{source}' requires an untransformed source"
                    ));
                }
                return Ok(Self::Indirect {
                    index,
                    class: first,
                    alternative: Some(second),
                    unary,
                });
            }
            let Some((index, class)) = spec.split_once(".class") else {
                return Err(format!(
                    "semantic {kind} register source '{source}' requires an expected class"
                ));
            };
            let index = index.parse::<usize>().map_err(|_| {
                format!("semantic inputs operand plan has invalid {kind} source '{source}'")
            })?;
            let class = class.parse::<u16>().map_err(|_| {
                format!("semantic inputs operand plan has invalid register class '{source}'")
            })?;
            return Ok(Self::Indirect {
                index,
                class,
                alternative: None,
                unary,
            });
        }
        if let Some(value) = source.strip_prefix(MODE_SELECTOR_PLAN_LITERAL_PREFIX) {
            return value.parse().map(Self::Literal).map_err(|_| {
                format!("semantic inputs operand plan has invalid literal source '{source}'")
            });
        }
        if let Some(spec) = source
            .strip_prefix("reg")
            .filter(|spec| spec.starts_with(|c: char| c.is_ascii_digit()))
        {
            if spec.contains(".classes") {
                parse_register_class_choice(spec, source)?;
                return Ok(Self::Runtime(source.into()));
            }
            let ((index, class), projection) = parse_register_index(spec, source)?;
            return Ok(Self::Register {
                index,
                class,
                projection,
            });
        }
        if let Some(index) = source.strip_prefix("expr") {
            return index.parse().map(Self::Expression).map_err(|_| {
                format!("semantic inputs operand plan has invalid expression source '{source}'")
            });
        }
        if let Some(tuple_spec) =
            source.strip_prefix(MODE_SELECTOR_PLAN_INDIRECT_TUPLE_ARITY_PREFIX)
        {
            let Some((index, expected)) = tuple_spec.split_once(".value") else {
                return Err(format!(
                    "semantic indirect tuple arity source '{source}' requires an expected value"
                ));
            };
            let index = index.parse::<usize>().map_err(|_| {
                format!("semantic inputs operand plan has invalid tuple source '{source}'")
            })?;
            let expected = expected.parse::<usize>().map_err(|_| {
                format!("semantic inputs operand plan has invalid tuple arity '{source}'")
            })?;
            return Ok(Self::Arity { index, expected });
        }
        if let Some(member_spec) = source.strip_prefix(MODE_SELECTOR_PLAN_MEMBER_SHAPE_PREFIX) {
            let Some((index, expected_field)) =
                member_spec.split_once(MODE_SELECTOR_PLAN_MEMBER_FIELD_SEPARATOR)
            else {
                return Err(format!(
                    "semantic member-shape source '{source}' requires an expected field"
                ));
            };
            let index = index.parse::<usize>().map_err(|_| {
                format!("semantic member-shape source '{source}' has an invalid expression")
            })?;
            return Ok(Self::MemberShape {
                index,
                field: expected_field.into(),
            });
        }
        let target = source
            .strip_prefix("target:expr")
            .map(|spec| (spec, false))
            .or_else(|| {
                source
                    .strip_prefix("target_atom:expr")
                    .map(|spec| (spec, true))
            });
        if let Some((index, atomic)) = target {
            let kind = if atomic { "atomic target" } else { "target" };
            let index = index.parse().map_err(|_| {
                format!("semantic {kind} source '{source}' has an invalid expression")
            })?;
            return Ok(Self::Target { index, atomic });
        }
        if let Some(tuple_spec) =
            source.strip_prefix(MODE_SELECTOR_PLAN_INDIRECT_TUPLE_VALUE_PREFIX)
        {
            let Some((index, item)) =
                tuple_spec.split_once(MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR)
            else {
                return Err(format!(
                    "semantic indirect tuple value source '{source}' requires an item index"
                ));
            };
            let index = index.parse::<usize>().map_err(|_| {
                format!("semantic inputs operand plan has invalid tuple source '{source}'")
            })?;
            let item = item.parse::<usize>().map_err(|_| {
                format!("semantic inputs operand plan has invalid tuple item '{source}'")
            })?;
            return Ok(Self::TupleValue { index, item });
        }
        if let Some(spec) = source.strip_prefix(MODE_SELECTOR_PLAN_REGISTER_OR_NAMED_RANGE_PREFIX) {
            return Self::register_range(source, spec);
        }
        if let Some(spec) = source.strip_prefix(MODE_SELECTOR_PLAN_REGISTER_MASK_PREFIX) {
            return Self::register_mask(source, spec);
        }
        Ok(Self::Runtime(source.into()))
    }

    fn register_range(source: &str, spec: &str) -> Result<Self, String> {
        let Some((index_and_classes, pattern)) = spec.split_once(".prefix") else {
            return Err(format!(
                "semantic register-or-named-range source '{source}' requires a prefix"
            ));
        };
        let Some((index, classes)) = index_and_classes.split_once(".classes") else {
            return Err(format!(
                "semantic register-or-named-range source '{source}' requires classes"
            ));
        };
        let index = index.parse::<usize>().map_err(|_| {
            format!("semantic register-or-named-range source '{source}' has an invalid expression")
        })?;
        let classes = classes
            .split('+')
            .map(|class| class.parse::<u16>())
            .collect::<Result<Box<[_]>, _>>()
            .map_err(|_| {
                format!("semantic register-or-named-range source '{source}' has an invalid class")
            })?;
        let (prefix, minimum, maximum) = parse_named_register_range(pattern, source)?;
        Ok(Self::RegisterRange(Box::new(RegisterRange {
            index,
            classes,
            prefix: prefix.into(),
            minimum,
            maximum,
        })))
    }

    fn register_mask(source: &str, mask_spec: &str) -> Result<Self, String> {
        let Some((index, mapping_spec)) = mask_spec.split_once(".map") else {
            return Err(format!(
                "semantic register-mask source '{source}' requires a class mapping"
            ));
        };
        let index = index.parse::<usize>().map_err(|_| {
            format!("semantic register-mask source '{source}' has an invalid expression")
        })?;
        let (mapping_spec, reverse_bits) = mapping_spec
            .strip_suffix(".reverse16")
            .map_or((mapping_spec, false), |mapping| (mapping, true));
        let mappings = mapping_spec
            .split('+')
            .map(|mapping| {
                let Some((class, offset)) = mapping.split_once('=') else {
                    return Err(format!(
                        "semantic register-mask source '{source}' has an invalid class mapping"
                    ));
                };
                Ok((
                    class.parse::<u16>().map_err(|_| {
                        format!("semantic register-mask source '{source}' has an invalid class")
                    })?,
                    offset.parse::<u16>().map_err(|_| {
                        format!("semantic register-mask source '{source}' has an invalid offset")
                    })?,
                ))
            })
            .collect::<Result<Box<[_]>, String>>()?;
        Ok(Self::RegisterMask {
            index,
            mappings,
            reverse_bits,
        })
    }

    fn tuple_register(source: &str, spec: &str, qualified: bool) -> Result<Self, String> {
        let kind = if qualified {
            "qualified-register"
        } else {
            "register"
        };
        let missing = |what: &str| {
            format!("semantic indirect tuple {kind} source '{source}' requires {what}")
        };
        let (index, rest) = spec
            .split_once(MODE_SELECTOR_PLAN_TUPLE_ITEM_SEPARATOR)
            .ok_or_else(|| missing("an item index"))?;
        let (item, qualifier, class) = if qualified {
            let (item, rest) = rest
                .split_once(MODE_SELECTOR_PLAN_REGISTER_QUALIFIER_SEPARATOR)
                .ok_or_else(|| missing("a qualifier"))?;
            let (qualifier, class) = rest
                .split_once(".class")
                .ok_or_else(|| missing("an expected class"))?;
            (item, Some(qualifier), class)
        } else {
            let (item, class) = rest
                .split_once(".class")
                .ok_or_else(|| missing("an expected class"))?;
            (item, None, class)
        };
        let index = index.parse().map_err(|_| {
            format!("semantic inputs operand plan has invalid tuple source '{source}'")
        })?;
        let item = item.parse().map_err(|_| {
            format!("semantic inputs operand plan has invalid tuple item '{source}'")
        })?;
        let class = class.parse().map_err(|_| {
            format!("semantic inputs operand plan has invalid register class '{source}'")
        })?;
        if qualifier == Some("") {
            return Err(format!(
                "semantic indirect tuple {kind} source '{source}' has an empty qualifier"
            ));
        }
        Ok(Self::Tuple {
            index,
            item,
            qualifier: qualifier.map(Into::into),
            class,
        })
    }
}

pub(super) fn parse_named_register_range<'a>(
    pattern: &'a str,
    source: &str,
) -> Result<(&'a str, u32, u32), String> {
    let Some((prefix, bounds)) = pattern.split_once(".min") else {
        return Err(format!(
            "semantic named-register-range source '{source}' requires a minimum"
        ));
    };
    let Some((minimum, maximum)) = bounds.split_once(".max") else {
        return Err(format!(
            "semantic named-register-range source '{source}' requires a maximum"
        ));
    };
    let minimum = minimum.parse::<u32>().map_err(|_| {
        format!("semantic named-register-range source '{source}' has an invalid minimum")
    })?;
    let maximum = maximum.parse::<u32>().map_err(|_| {
        format!("semantic named-register-range source '{source}' has an invalid maximum")
    })?;
    if prefix.is_empty() || minimum > maximum {
        return Err(format!(
            "semantic named-register-range source '{source}' has an invalid range"
        ));
    }
    Ok((prefix, minimum, maximum))
}
