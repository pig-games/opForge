//! Name-uniqueness reduction over EXVM constructor events. No values or bindings.
const EVENT_BYTES: usize = 12;
const EVENT_LIMIT: usize = 128;
const STACK_LIMIT: usize = EVENT_LIMIT;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Error {
    Framing,
    Constructor,
    Capacity,
    Name,
}
#[derive(Clone, Copy)]
struct Summary {
    start: usize,
}

/// One operand's caller-composed children, all addressing one packed syntax view.
/// Tuple/Indirect policy comes from the existing operand owner, not this reducer.
#[derive(Default)]
pub struct Accumulator {
    names: Vec<(u16, u16)>,
}
impl Accumulator {
    pub fn begin(&mut self) {
        self.names.clear();
    }
    /// Add one complete expression; failure leaves earlier children untouched.
    pub fn add(
        &mut self,
        tape: &[u8],
        source_bytes: usize,
        base: u16,
        keep: bool,
    ) -> Result<(), Error> {
        let names = retained(tape, source_bytes, base)?;
        if keep {
            if self.names.len() + names.len() > EVENT_LIMIT {
                return Err(Error::Capacity);
            }
            self.names.extend(names);
        }
        Ok(())
    }
    /// Metadata and discarded subtrees never request a spelling.
    pub fn finish<'a>(
        &self,
        mut name: impl FnMut(u16, u16) -> Option<&'a [u8]>,
    ) -> Result<bool, Error> {
        for (index, &(start, end)) in self.names.iter().enumerate() {
            let current = name(start, end).ok_or(Error::Name)?;
            if current.is_empty() {
                return Err(Error::Name);
            }
            for &(prior_start, prior_end) in &self.names[..index] {
                let prior = name(prior_start, prior_end).ok_or(Error::Name)?;
                if current.eq_ignore_ascii_case(prior) {
                    return Ok(true);
                }
            }
        }
        Ok(false)
    }
}

/// Return whether the expression contains a repeated ASCII-casefolded name.
/// The callback borrows original Identifier/Register spellings by packed span.
pub fn duplicate<'a>(
    tape: &[u8],
    source_bytes: usize,
    name: impl FnMut(u16, u16) -> Option<&'a [u8]>,
) -> Result<bool, Error> {
    let mut observation = Accumulator::default();
    observation.add(tape, source_bytes, 0, true)?;
    observation.finish(name)
}

fn retained(tape: &[u8], source_bytes: usize, base: u16) -> Result<Vec<(u16, u16)>, Error> {
    if tape.is_empty()
        || !tape.len().is_multiple_of(EVENT_BYTES)
        || source_bytes > u16::MAX as usize
    {
        return Err(Error::Framing);
    }
    if tape.len() / EVENT_BYTES > EVENT_LIMIT {
        return Err(Error::Capacity);
    }
    let mut stack: Vec<Summary> = Vec::new();
    let mut names: Vec<(u16, u16)> = Vec::new();
    for event in tape.as_chunks::<EVENT_BYTES>().0 {
        let word = |offset| u16::from_be_bytes([event[offset], event[offset + 1]]);
        let kind = event[0];
        let detail = event[1];
        let arity = usize::from(word(2));
        let start = word(4).checked_add(base).ok_or(Error::Framing)?;
        let end = word(6).checked_add(base).ok_or(Error::Framing)?;
        let metadata = matches!(kind, 12..=14 | 16);
        let key_start = if metadata {
            word(8).checked_add(base).ok_or(Error::Framing)?
        } else {
            word(8)
        };
        let key_end = if metadata {
            word(10).checked_add(base).ok_or(Error::Framing)?
        } else {
            word(10)
        };
        if start > end
            || usize::from(end) > source_bytes
            || key_start > key_end
            || usize::from(key_end) > source_bytes
        {
            return Err(Error::Framing);
        }
        let valid = match kind {
            1..=6 => arity == 0 && detail == 0,
            7 => arity == 1 && matches!(detail, 1 | 2 | 7 | 8 | 9 | 10),
            8 => arity == 2 && matches!(detail, 1..=6 | 9..=22),
            9 => arity == 3 && detail == 0,
            10 => detail <= 3 && arity == if detail & 2 == 0 { 2 } else { 3 },
            11..=13 => detail == 0,
            14 | 16 => arity == 1 && detail == 0,
            15 => arity == 2 && detail == 0,
            _ => false,
        };
        if !valid
            || (metadata && (key_start >= key_end || key_start < start || key_end > end))
            || (!metadata && (key_start != 0 || key_end != 0))
        {
            return Err(Error::Constructor);
        }
        if arity > stack.len() {
            return Err(Error::Constructor);
        }
        let first = stack.len() - arity;
        let first_name = stack.get(first).map_or(names.len(), |node| node.start);
        stack.truncate(first);
        let keep_children = matches!(kind, 11 | 12)
            || (kind == 8 && detail == package::ExvmOperatorKind::Divide as u8);
        if !keep_children {
            names.truncate(first_name);
        }
        if matches!(kind, 1 | 2) {
            if start == end {
                return Err(Error::Name);
            }
            names.push((start, end));
        }
        if stack.len() == STACK_LIMIT || names.len() > EVENT_LIMIT {
            return Err(Error::Capacity);
        }
        stack.push(Summary { start: first_name });
    }
    if stack.len() != 1 || stack[0].start != 0 {
        return Err(Error::Constructor);
    }
    Ok(names)
}
