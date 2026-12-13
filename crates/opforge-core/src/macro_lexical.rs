// SPDX-License-Identifier: GPL-3.0-or-later
//! Experimental token-native macro descriptor grammar. Spelling is numeric only;
//! callers retain and copy original bytes independently after successful parsing.
use crate::tokenizer::{OperatorKind, Token, TokenKind};

pub const NONE: u32 = u32::MAX;
pub const ENVELOPE: u16 = 8;
pub const ARGUMENT: u16 = 9;
pub const FORMAL: u16 = 10;
pub const DEFAULT: u16 = 11;
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TokenSpan {
    pub start: u32,
    pub end: u32,
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Descriptor {
    pub kind: u16,
    pub flags: u16,
    pub token_start: u32,
    pub token_end: u32,
    pub source_start: u32,
    pub source_end: u32,
    pub aux: [u32; 3],
}
impl Descriptor {
    pub fn encode(&self) -> [u8; 32] {
        let mut out = [0; 32];
        out[..2].copy_from_slice(&self.kind.to_be_bytes());
        out[2..4].copy_from_slice(&self.flags.to_be_bytes());
        for (i, v) in [
            self.token_start,
            self.token_end,
            self.source_start,
            self.source_end,
            self.aux[0],
            self.aux[1],
            self.aux[2],
        ]
        .iter()
        .enumerate()
        {
            out[4 + i * 4..8 + i * 4].copy_from_slice(&v.to_be_bytes());
        }
        out
    }
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DescriptorError {
    pub status: u32,
    pub offset: u32,
    pub message: &'static str,
}
impl DescriptorError {
    pub fn status(&self) -> u32 {
        self.status
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SpellingExtent {
    pub start: u32,
    pub len: u32,
}
/// A trusted caller classification, not recognition performed by this grammar.
/// The caller must select the role from its ordinary statement namespace.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SelectedRole {
    Call,
    Macro,
    Segment,
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct DescriptorPolicy {
    pub envelope_mode: u8,
    pub envelope_flags: u8,
    pub split_policy: u8,
    pub separator: u8,
    pub formal_policy: Option<u8>,
}
fn failure(status: u32, offset: u32, message: &'static str) -> DescriptorError {
    DescriptorError {
        status,
        offset,
        message,
    }
}
struct Grammar<'a> {
    tokens: &'a [Token],
    spans: Vec<TokenSpan>,
    end: u32,
    copy_start: u32,
    budget: usize,
    cap: usize,
    records: Vec<Descriptor>,
}
impl Grammar<'_> {
    fn tick(&mut self) -> Result<(), DescriptorError> {
        self.budget = self
            .budget
            .checked_sub(1)
            .ok_or(failure(12, 0, "Step budget exceeded"))?;
        Ok(())
    }
    fn kind(&self, i: usize) -> Option<&TokenKind> {
        self.tokens.get(i).map(|t| &t.kind)
    }
    fn start(&self, i: usize) -> u32 {
        self.spans.get(i).map_or(self.end, |s| s.start)
    }
    fn syntax(&self, i: usize, message: &'static str) -> DescriptorError {
        failure(4, self.start(i), message)
    }
    fn name(&mut self, i: usize) -> Result<usize, DescriptorError> {
        self.tick()?;
        let text = match self.kind(i) {
            Some(TokenKind::Identifier(s) | TokenKind::Register(s)) => s,
            _ => return Err(self.syntax(i, "Expected statement name")),
        };
        let mut bytes = text.bytes();
        let valid = bytes
            .next()
            .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
            && bytes.all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'.' | b'$'));
        if !valid {
            return Err(self.syntax(i, "Invalid macro parameter identity"));
        }
        Ok(i + 1)
    }
    fn record(
        &mut self,
        kind: u16,
        a: usize,
        z: usize,
        start: u32,
        end: u32,
    ) -> Result<Descriptor, DescriptorError> {
        self.tick()?;
        if start > end || end > self.end {
            return Err(failure(5, start, "Invalid descriptor span"));
        }
        Ok(Descriptor {
            kind,
            flags: 0,
            token_start: a as u32,
            token_end: z as u32,
            source_start: start,
            source_end: end,
            aux: [NONE; 3],
        })
    }
    fn push(&mut self, r: Descriptor) -> Result<(), DescriptorError> {
        if self.records.len() >= self.cap {
            return Err(failure(7, r.source_start, "Descriptor capacity exceeded"));
        }
        self.records.push(r);
        Ok(())
    }
    fn list(&mut self, a: usize, z: usize) -> Result<(), DescriptorError> {
        if a == z {
            return Ok(());
        }
        let mut depth = [0usize; 3];
        let mut first = a;
        for i in a..=z {
            self.tick()?;
            if i == z || matches!(self.kind(i), Some(TokenKind::Comma)) && depth == [0; 3] {
                if first == i {
                    return Err(self.syntax(i, "Macro argument or parameter cannot be empty"));
                }
                let r =
                    self.record(ARGUMENT, first, i, self.start(first), self.spans[i - 1].end)?;
                self.push(r)?;
                first = i + 1;
            } else {
                let (axis, opening) = match self.kind(i) {
                    Some(TokenKind::OpenParen) => (0, true),
                    Some(TokenKind::CloseParen) => (0, false),
                    Some(TokenKind::OpenBracket) => (1, true),
                    Some(TokenKind::CloseBracket) => (1, false),
                    Some(TokenKind::OpenBrace) => (2, true),
                    Some(TokenKind::CloseBrace) => (2, false),
                    _ => continue,
                };
                depth[axis] = if opening {
                    depth[axis].saturating_add(1)
                } else {
                    depth[axis].saturating_sub(1)
                };
            }
        }
        self.records[0].aux[1] = (self.records.len() - 1) as u32;
        Ok(())
    }
    fn formals(&mut self) -> Result<(), DescriptorError> {
        let count = self.records[0].aux[1] as usize;
        for idx in 1..=count {
            let a = self.records[idx].token_start as usize;
            let z = self.records[idx].token_end as usize;
            let mut eq = None;
            for i in a..z {
                self.tick()?;
                if matches!(self.kind(i), Some(TokenKind::Operator(OperatorKind::Eq))) {
                    if self.spans[i].end - self.spans[i].start != 1 {
                        return Err(self.syntax(i, "Expected standalone default separator"));
                    }
                    eq = Some(i);
                    break;
                }
            }
            let e = eq.unwrap_or(z);
            // The type starts at aux[0] and ends just before the formal.
            // Element names belong to the template binder, not this grammar.
            match e - a {
                1 | 2 => {
                    for i in a..e {
                        self.name(i)?;
                    }
                }
                5 if matches!(
                    self.kind(a + 1),
                    Some(TokenKind::Operator(OperatorKind::Lt))
                ) && matches!(
                    self.kind(a + 3),
                    Some(TokenKind::Operator(OperatorKind::Gt))
                ) && (a..a + 3).all(|i| self.spans[i].end == self.start(i + 1)) =>
                {
                    self.name(a)?;
                    self.name(a + 2)?;
                    self.name(a + 4)?;
                }
                _ => return Err(self.syntax(a, "Invalid macro parameter format")),
            }
            if e - a > 1 && self.spans[e - 2].end == self.start(e - 1) {
                return Err(self.syntax(a, "Invalid macro parameter format"));
            }
            let n = e - 1;
            let mut formal = self.record(FORMAL, n, e, self.start(n), self.spans[n].end)?;
            if e - a > 1 {
                formal.aux[0] = a as u32;
            }
            if let Some(eq) = eq {
                let d = eq + 1;
                let end = self.records[idx].source_end;
                let start = if d == z { end } else { self.start(d) };
                formal.aux[1] = self.records.len() as u32;
                let default = self.record(DEFAULT, d, z, start, end)?;
                self.push(default)?;
            }
            self.records[idx] = formal;
        }
        Ok(())
    }
}

/// Describe a preclassified call/header using lexical rows only. `spelling` ends
/// at the lexical producer's actual code boundary, with trailing trivia included.
/// Tokens may precede its start; only selected copy spans must fit the extent.
/// End rows, when supplied, must be terminal and identify that same code boundary.
/// No records are published on failure. Budgets charge token validation, grammar
/// visits, name checks and descriptor construction, rather than source bytes.
pub fn describe(
    tokens: &[Token],
    spelling: SpellingExtent,
    role: SelectedRole,
    policy: DescriptorPolicy,
    record_capacity: usize,
    steps: usize,
) -> Result<Vec<Descriptor>, DescriptorError> {
    let end = spelling.start.checked_add(spelling.len).ok_or(failure(
        5,
        spelling.start,
        "Input extent overflow",
    ))?;
    if tokens.len() > u32::MAX as usize {
        return Err(failure(5, 0, "Input extent overflow"));
    }
    let header = role != SelectedRole::Call;
    if policy.envelope_mode != if header { 2 } else { 1 }
        || policy.envelope_flags & !15 != 0
        || header && policy.envelope_flags & 4 != 0
        || policy.split_policy != 1
        || policy.separator != b','
        || policy.formal_policy != if header { Some(1) } else { None }
    {
        return Err(failure(6, 0, "Invalid descriptor policy"));
    }
    let mut m = Grammar {
        tokens,
        spans: Vec::new(),
        end,
        copy_start: spelling.start,
        budget: steps,
        cap: record_capacity.min(64),
        records: Vec::new(),
    };
    let mut previous = 0;
    let mut terminal = false;
    for (i, t) in tokens.iter().enumerate() {
        m.tick()?;
        let start = t
            .span
            .col_start
            .checked_sub(1)
            .and_then(|n| u32::try_from(n).ok())
            .ok_or(failure(5, 0, "Invalid token span"))?;
        let finish = t
            .span
            .col_end
            .checked_sub(1)
            .and_then(|n| u32::try_from(n).ok())
            .ok_or(failure(5, start, "Invalid token span"))?;
        if matches!(t.kind, TokenKind::End) {
            if i + 1 != tokens.len() || start != end || finish != end {
                return Err(failure(5, start, "Invalid end token"));
            }
            terminal = true;
        } else {
            if start < previous || start >= finish || finish > end {
                return Err(failure(5, start, "Invalid token span"));
            }
            m.spans.push(TokenSpan { start, end: finish });
            previous = finish;
        }
    }
    if terminal {
        m.tokens = &tokens[..tokens.len() - 1];
    }
    let mut p = 0;
    let mut label = None;
    if policy.envelope_flags & 1 != 0
        && matches!(
            m.kind(p),
            Some(TokenKind::Identifier(_) | TokenKind::Register(_))
        )
    {
        m.name(p)?;
        label = Some(p);
        p += 1;
        if matches!(m.kind(p), Some(TokenKind::Colon)) && m.spans[p - 1].end == m.start(p) {
            p += 1;
        }
    }
    if !matches!(m.kind(p), Some(TokenKind::Dot)) {
        return Err(m.syntax(p, "Expected dot statement"));
    }
    let dot = p;
    p += 1;
    if !header && m.spans[dot].end != m.start(p) {
        return Err(m.syntax(p, "Expected statement name"));
    }
    let head = p;
    p = m.name(p)?;
    let name = if header {
        if let Some(label) = label {
            label
        } else {
            let n = p;
            p = m.name(p).map_err(|e| {
                if e.status == 4 {
                    m.syntax(p, "Macro name is required after directive")
                } else {
                    e
                }
            })?;
            n
        }
    } else {
        head
    };
    let mut a = p;
    let mut z = m.tokens.len();
    let mut list_start = m.start(a);
    let mut list_end = end;
    if policy.envelope_flags & 2 != 0
        && matches!(m.kind(p), Some(TokenKind::OpenParen))
        && (!header || label.is_none())
    {
        let mut depth = 1usize;
        let mut close = None;
        for i in p + 1..m.tokens.len() {
            m.tick()?;
            match m.kind(i) {
                Some(TokenKind::OpenParen) => depth = depth.saturating_add(1),
                Some(TokenKind::CloseParen) => {
                    depth -= 1;
                    if depth == 0 {
                        close = Some(i);
                        break;
                    }
                }
                _ => {}
            }
        }
        let c = close.ok_or(m.syntax(p, "Unterminated argument list"))?;
        if c + 1 != m.tokens.len() {
            return Err(failure(
                4,
                m.spans[c].end,
                "Unexpected tokens after macro list",
            ));
        }
        a = p + 1;
        z = c;
        list_start = m.spans[p].end;
        list_end = m.start(c);
    } else if !header
        && policy.envelope_flags & 4 != 0
        && matches!(m.kind(p), Some(TokenKind::Comma))
    {
        a = p + 1;
        if a == z {
            return Err(m.syntax(p, "Empty macro argument list"));
        }
        list_start = m.start(a);
    }
    if header {
        list_start = if a == z { list_end } else { m.start(a) };
        list_end = if a == z {
            list_start
        } else {
            m.spans[z - 1].end
        };
    }
    let mut line = m.record(ENVELOPE, name, name + 1, m.start(name), m.spans[name].end)?;
    line.flags = match role {
        SelectedRole::Call => 1,
        SelectedRole::Macro => 2,
        SelectedRole::Segment => 3,
    };
    line.source_start = list_start;
    line.source_end = list_end;
    line.aux = [1, 0, label.map_or(NONE, |i| i as u32)];
    m.push(line)?;
    m.list(a, z)?;
    if header {
        m.formals()?;
    }
    for r in &m.records {
        if r.source_start < m.copy_start || r.source_end > end {
            return Err(failure(
                5,
                r.source_start,
                "Descriptor outside spelling extent",
            ));
        }
    }
    Ok(m.records)
}
