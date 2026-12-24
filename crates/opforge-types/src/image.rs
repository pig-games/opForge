// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

// Image store with hex/bin/S-record output helpers.

use std::cell::Cell;
use std::io::{self, Read, Write};
use tempfile::NamedTempFile;

thread_local! {
    static IMAGE_STORE_FORCE_OPEN_FAILURE: Cell<bool> = const { Cell::new(false) };
}

#[doc(hidden)]
pub fn run_with_forced_open_failure_for_tests<T>(f: impl FnOnce() -> T) -> T {
    IMAGE_STORE_FORCE_OPEN_FAILURE.with(|force| force.set(true));
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f));
    IMAGE_STORE_FORCE_OPEN_FAILURE.with(|force| force.set(false));
    match result {
        Ok(value) => value,
        Err(payload) => std::panic::resume_unwind(payload),
    }
}

// Short writes use a four-byte address followed by the value. At a full
// bulk block store just the values, with one location for the entire run.
const ENTRY_SIZE: usize = 5;
const BULK_BYTES: usize = 8192;

struct ImageRun {
    // Logical entry number, including all earlier short and bulk writes.
    first: usize,
    addr: u32,
    len: usize,
}

#[derive(Clone, Copy)]
struct ImageStoreEntry {
    addr: u32,
    value: u8,
}

/// Stores assembled bytes using a temp-file-backed buffer.
///
/// Bytes are appended via `store`/`store_slice` and later emitted as
/// Intel HEX or raw binary output files.
pub struct ImageStore {
    backing_file: Option<NamedTempFile>,
    entries: usize,
    runs: Vec<ImageRun>,
    write_error: Option<io::Error>,
}

impl ImageStore {
    /// Create a new image store with the default address-space policy.
    pub fn new() -> Self {
        if IMAGE_STORE_FORCE_OPEN_FAILURE.with(Cell::get) {
            return Self {
                backing_file: None,
                entries: 0,
                runs: Vec::new(),
                write_error: Some(io::Error::new(
                    io::ErrorKind::PermissionDenied,
                    "ImageStore temp-file open forced to fail for tests",
                )),
            };
        }
        match NamedTempFile::new() {
            Ok(backing_file) => Self {
                backing_file: Some(backing_file),
                entries: 0,
                runs: Vec::new(),
                write_error: None,
            },
            Err(err) => Self {
                backing_file: None,
                entries: 0,
                runs: Vec::new(),
                write_error: Some(err),
            },
        }
    }

    pub fn init_error(&self) -> Option<&io::Error> {
        self.write_error.as_ref()
    }

    /// Return the number of stored address/byte entries.
    pub fn num_entries(&self) -> usize {
        self.entries
    }

    /// Store a single byte at the given address.
    pub fn store(&mut self, addr: u32, val: u8) {
        self.store_slice(addr, &[val]);
    }

    /// Store a contiguous slice of bytes starting at `addr`.
    pub fn store_slice(&mut self, addr: u32, values: &[u8]) {
        let capacity = ((u32::MAX - addr) as usize).saturating_add(1);
        let len = values.len().min(capacity);
        if self.write_error.is_none() && len != 0 {
            self.write_error = self.append(addr, &values[..len]).err();
        }
        // As with individual stores, keep the prefix and report address overflow
        // even if an earlier write already failed.
        if len < values.len() {
            self.write_error = Some(io::Error::new(
                io::ErrorKind::InvalidInput,
                "Address overflow while storing image slice",
            ));
        }
    }

    fn append(&mut self, addr: u32, values: &[u8]) -> io::Result<()> {
        let file = self
            .backing_file
            .as_mut()
            .ok_or_else(|| io::Error::other("ImageStore unavailable: no writable temp file"))?;
        let len = values.len().min(usize::MAX - self.entries);
        if len >= BULK_BYTES {
            let first = self.entries;
            write_counted(file.as_file_mut(), &values[..len], 1, &mut self.entries)?;
            self.runs.push(ImageRun { first, addr, len });
        } else {
            let mut buf = [[0; ENTRY_SIZE]; 512];
            let mut addresses = addr..=u32::MAX;
            for chunk in values[..len].chunks(buf.len()) {
                let records = &mut buf[..chunk.len()];
                for ((record, &value), address) in records.iter_mut().zip(chunk).zip(&mut addresses)
                {
                    record[..4].copy_from_slice(&address.to_be_bytes());
                    record[4] = value;
                }
                write_entries(
                    file.as_file_mut(),
                    records.as_flattened(),
                    &mut self.entries,
                )?;
            }
        }
        if len < values.len() {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "Image entry count overflow",
            ));
        }
        Ok(())
    }

    fn open_reader(&self) -> io::Result<std::fs::File> {
        if let Some(err) = &self.write_error {
            return Err(io::Error::new(err.kind(), err.to_string()));
        }
        let Some(backing_file) = self.backing_file.as_ref() else {
            return Err(io::Error::other(
                "ImageStore unavailable: no readable temp file",
            ));
        };
        backing_file.as_file().sync_all()?;
        backing_file.reopen()
    }

    fn read_entries(&self) -> io::Result<Vec<ImageStoreEntry>> {
        let reader = self.open_reader()?;
        let mut entries = Vec::with_capacity(self.entries);
        visit_image(reader, &self.runs, |addr, bytes| {
            entries.extend(
                (addr..=u32::MAX)
                    .zip(bytes)
                    .map(|(addr, &value)| ImageStoreEntry { addr, value }),
            );
        })?;
        Ok(entries)
    }

    fn sorted_entries(&self) -> io::Result<Vec<ImageStoreEntry>> {
        let mut entries = self.read_entries()?;
        // A stable sort keeps repeated writes in order. dedup_by passes the
        // later record first and retains the earlier slot.
        entries.sort_by_key(|entry| entry.addr);
        entries.dedup_by(|later, earlier| {
            if later.addr != earlier.addr {
                return false;
            }
            earlier.value = later.value;
            true
        });
        Ok(entries)
    }

    /// Write an Intel HEX file. Deduplicates by address (last write wins)
    /// and sorts records by address. Optional `go_addr` emits a start-address record.
    pub fn write_hex_file<W: Write>(&self, mut out: W, go_addr: Option<&str>) -> io::Result<()> {
        let entries = self.sorted_entries()?;

        let mut current_ela: Option<u16> = None;
        let mut line_addr: u16 = 0;
        let mut line_bytes: u8 = 0;
        let mut checksum: u8 = 0;
        let mut hex_data = String::new();
        const LINE_LIMIT: usize = 32;

        for (ix, entry) in entries.iter().enumerate() {
            let ela = (entry.addr >> 16) as u16;
            if current_ela != Some(ela) {
                if ela != 0 || current_ela.is_some() {
                    write_extended_linear_address_record(&mut out, ela)?;
                }
                current_ela = Some(ela);
                line_bytes = 0;
            }

            let val = entry.value;
            if line_bytes == 0 {
                line_addr = (entry.addr & 0xFFFF) as u16;
                checksum = 0;
                hex_data.clear();
            }
            hex_data.push(hex_digit((val >> 4) & 0x0f));
            hex_data.push(hex_digit(val & 0x0f));
            checksum = checksum.wrapping_add(val);
            line_bytes = line_bytes.wrapping_add(1);

            let should_flush = if (line_bytes as usize) >= LINE_LIMIT {
                true
            } else if let Some(next) = entries.get(ix + 1) {
                let next_ela = (next.addr >> 16) as u16;
                let next_contiguous = entry.addr.checked_add(1) == Some(next.addr);
                next_ela != ela || !next_contiguous
            } else {
                true
            };

            if should_flush {
                checksum = checksum.wrapping_add(line_bytes);
                checksum = checksum.wrapping_add((line_addr >> 8) as u8);
                checksum = checksum.wrapping_add((line_addr & 0xff) as u8);
                checksum = (!checksum).wrapping_add(1);
                writeln!(
                    out,
                    ":{:02X}{:04X}00{}{:02X}",
                    line_bytes, line_addr, hex_data, checksum
                )?;
                line_bytes = 0;
            }
        }

        if let Some(go) = go_addr {
            let addr = match u32::from_str_radix(go, 16) {
                Ok(v) => v,
                Err(_) => {
                    return Err(io::Error::new(
                        io::ErrorKind::InvalidInput,
                        "Invalid start address",
                    ))
                }
            };
            if addr <= u16::MAX as u32 {
                let addr16 = addr as u16;
                let mut csum: u8 = 0;
                csum = csum.wrapping_add(4);
                csum = csum.wrapping_add(3);
                csum = csum.wrapping_add((addr16 >> 8) as u8);
                csum = csum.wrapping_add((addr16 & 0xff) as u8);
                csum = (!csum).wrapping_add(1);
                writeln!(out, ":040000030000{:04X}{:02X}", addr16, csum)?;
            } else {
                // Start Linear Address Record (type 05) for 32-bit start addresses.
                let mut csum: u8 = 0;
                csum = csum.wrapping_add(4);
                csum = csum.wrapping_add(5);
                csum = csum.wrapping_add((addr >> 24) as u8);
                csum = csum.wrapping_add((addr >> 16) as u8);
                csum = csum.wrapping_add((addr >> 8) as u8);
                csum = csum.wrapping_add((addr & 0xff) as u8);
                csum = (!csum).wrapping_add(1);
                writeln!(out, ":04000005{:08X}{:02X}", addr, csum)?;
            }
        }

        writeln!(out, ":00000001FF")?;
        Ok(())
    }

    /// Write a Motorola S-record file. Deduplicates by address (last write
    /// wins) and sorts records by address. Optional `go_addr` selects the
    /// termination record start address; otherwise the termination address is 0.
    pub fn write_srec_file<W: Write>(&self, mut out: W, go_addr: Option<&str>) -> io::Result<()> {
        let entries = self.sorted_entries()?;
        let start_addr = match go_addr {
            Some(go) => u32::from_str_radix(go, 16).map_err(|_| {
                io::Error::new(io::ErrorKind::InvalidInput, "Invalid start address")
            })?,
            None => 0,
        };
        let max_addr = entries.last().map_or(0, |entry| entry.addr).max(start_addr);
        let address_bytes = if max_addr <= 0xffff {
            2
        } else if max_addr <= 0x00ff_ffff {
            3
        } else {
            4
        };
        let data_record = match address_bytes {
            2 => '1',
            3 => '2',
            _ => '3',
        };
        let termination_record = match address_bytes {
            2 => '9',
            3 => '8',
            _ => '7',
        };

        const LINE_LIMIT: usize = 32;
        let mut line_addr = 0u32;
        let mut line_data = Vec::<u8>::with_capacity(LINE_LIMIT);

        for (ix, entry) in entries.iter().enumerate() {
            if line_data.is_empty() {
                line_addr = entry.addr;
            }
            line_data.push(entry.value);

            let should_flush = if line_data.len() >= LINE_LIMIT {
                true
            } else if let Some(next) = entries.get(ix + 1) {
                entry.addr.checked_add(1) != Some(next.addr)
            } else {
                true
            };

            if should_flush {
                write_srec_record(&mut out, data_record, address_bytes, line_addr, &line_data)?;
                line_data.clear();
            }
        }

        write_srec_record(&mut out, termination_record, address_bytes, start_addr, &[])?;
        Ok(())
    }

    /// Write a raw binary file covering `start..=end`, filling gaps with `fill`.
    pub fn write_bin_file<W: Write>(
        &self,
        mut out: W,
        start_addr: u32,
        end_addr: u32,
        fill: u8,
    ) -> io::Result<()> {
        out.write_all(&self.binary_payload(start_addr, end_addr, fill)?)
    }

    /// Build a binary range in write order. The last write to an address wins.
    pub fn binary_payload(&self, start_addr: u32, end_addr: u32, fill: u8) -> io::Result<Vec<u8>> {
        // Image errors take precedence over range errors, even for empty output.
        let Some(span) = end_addr.checked_sub(start_addr) else {
            self.check_readable()?;
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "Invalid binary range: end address is less than start address",
            ));
        };
        let Ok(size) = usize::try_from(u64::from(span) + 1) else {
            self.check_readable()?;
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "Binary range is too large for this host",
            ));
        };

        let reader = self.open_reader()?;
        let mut bytes = vec![fill; size];
        visit_image(reader, &self.runs, |addr, data| {
            if addr > end_addr {
                return;
            }
            let skip = start_addr.saturating_sub(addr) as usize;
            if let Some(data) = data.get(skip..) {
                let offset = addr.saturating_sub(start_addr) as usize;
                let len = data.len().min(bytes.len() - offset);
                bytes[offset..offset + len].copy_from_slice(&data[..len]);
            }
        })?;
        Ok(bytes)
    }

    /// Return the (min, max) address range of emitted bytes, or `None` if empty.
    pub fn output_range(&self) -> io::Result<Option<(u32, u32)>> {
        let mut min = u32::MAX;
        let mut max = 0;
        visit_image(self.open_reader()?, &self.runs, |addr, bytes| {
            min = min.min(addr);
            max = max.max(addr + (bytes.len() - 1) as u32);
        })?;
        Ok((min <= max).then_some((min, max)))
    }

    /// Check the entire backing file without retaining its records.
    pub fn check_readable(&self) -> io::Result<()> {
        visit_image(self.open_reader()?, &self.runs, |_, _| {})
    }

    /// Return all stored `(address, byte)` pairs.
    pub fn entries(&self) -> io::Result<Vec<(u32, u8)>> {
        let entries = self.read_entries()?;
        Ok(entries
            .into_iter()
            .map(|entry| (entry.addr, entry.value))
            .collect())
    }
}

impl Default for ImageStore {
    fn default() -> Self {
        Self::new()
    }
}

// Runs stay in append order, including overlapping or backwards writes.
// The gaps between runs contain ordinary addressed records.
fn visit_image(
    mut reader: impl Read,
    runs: &[ImageRun],
    mut visit: impl FnMut(u32, &[u8]),
) -> io::Result<()> {
    let mut next = 0;
    for run in runs {
        if run.first > next {
            let count = run.first - next;
            let mut records = reader
                .by_ref()
                .take((count as u64).saturating_mul(ENTRY_SIZE as u64));
            visit_entries(&mut records, |entry| visit(entry.addr, &[entry.value]))?;
            if records.limit() != 0 {
                return Ok(());
            }
        }
        let mut buffer = [0; 2 * BULK_BYTES];
        let mut offset = 0;
        while offset < run.len {
            let size = buffer.len().min(run.len - offset);
            let n = read_block(&mut reader, &mut buffer[..size])?;
            if n == 0 {
                return Ok(());
            }
            // store_slice checks the entire address range before appending.
            visit(run.addr + offset as u32, &buffer[..n]);
            offset += n;
        }
        next = run.first + run.len;
    }
    visit_entries(reader, |entry| visit(entry.addr, &[entry.value]))
}

fn read_block(reader: &mut impl Read, data: &mut [u8]) -> io::Result<usize> {
    loop {
        match reader.read(data) {
            Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
            Err(error) if error.kind() == io::ErrorKind::UnexpectedEof => return Ok(0),
            result => return result,
        }
    }
}

// A short read can split an entry. Carry the partial bytes into the next
// read and keep only complete records at EOF, as with read_exact per entry.
fn visit_entries(mut reader: impl Read, mut visit: impl FnMut(ImageStoreEntry)) -> io::Result<()> {
    let mut buffer = [0; 2048 * ENTRY_SIZE];
    let mut carried = 0;
    loop {
        let n = read_block(&mut reader, &mut buffer[carried..])?;
        if n == 0 {
            return Ok(());
        }
        let size = carried + n;
        let (records, tail) = buffer[..size].as_chunks::<ENTRY_SIZE>();
        for &[a, b, c, d, value] in records {
            visit(ImageStoreEntry {
                addr: u32::from_be_bytes([a, b, c, d]),
                value,
            });
        }
        carried = tail.len();
        buffer.copy_within(size - carried..size, 0);
    }
}

// Like write_all, but num_entries must also count complete records preceding
// a failed write, including a short write that ends in the middle of a record.
fn write_entries(out: &mut impl Write, bytes: &[u8], entries: &mut usize) -> io::Result<()> {
    write_counted(out, bytes, ENTRY_SIZE, entries)
}

fn write_counted(
    out: &mut impl Write,
    bytes: &[u8],
    width: usize,
    entries: &mut usize,
) -> io::Result<()> {
    let mut written = 0;
    let result = loop {
        match out.write(&bytes[written..]) {
            Ok(0) => {
                break Err(io::Error::new(
                    io::ErrorKind::WriteZero,
                    "failed to write whole buffer",
                ))
            }
            Ok(n) => written += n,
            Err(err) if err.kind() == io::ErrorKind::Interrupted => continue,
            Err(err) => break Err(err),
        }
        if written == bytes.len() {
            break Ok(());
        }
    };
    *entries += written / width;
    result
}

fn hex_digit(val: u8) -> char {
    match val {
        0..=9 => (b'0' + val) as char,
        _ => (b'A' + (val - 10)) as char,
    }
}

fn write_extended_linear_address_record<W: Write>(out: &mut W, upper: u16) -> io::Result<()> {
    let mut csum: u8 = 0;
    csum = csum.wrapping_add(2); // length
    csum = csum.wrapping_add(4); // record type 04
    csum = csum.wrapping_add((upper >> 8) as u8);
    csum = csum.wrapping_add((upper & 0xff) as u8);
    csum = (!csum).wrapping_add(1);
    writeln!(out, ":02000004{:04X}{:02X}", upper, csum)
}

fn write_srec_record<W: Write>(
    out: &mut W,
    record_type: char,
    address_bytes: usize,
    address: u32,
    data: &[u8],
) -> io::Result<()> {
    debug_assert!((2..=4).contains(&address_bytes));
    let count = u8::try_from(address_bytes + data.len() + 1)
        .map_err(|_| io::Error::new(io::ErrorKind::InvalidInput, "S-record line is too long"))?;
    let mut sum = count;
    let mut address_text = String::new();
    for shift in (0..address_bytes).rev().map(|idx| idx * 8) {
        let byte = ((address >> shift) & 0xff) as u8;
        sum = sum.wrapping_add(byte);
        address_text.push(hex_digit(byte >> 4));
        address_text.push(hex_digit(byte & 0x0f));
    }
    let mut data_text = String::new();
    for byte in data {
        sum = sum.wrapping_add(*byte);
        data_text.push(hex_digit(byte >> 4));
        data_text.push(hex_digit(byte & 0x0f));
    }
    let checksum = 0xffu8.wrapping_sub(sum);
    writeln!(
        out,
        "S{}{:02X}{}{}{:02X}",
        record_type, count, address_text, data_text, checksum
    )
}

#[cfg(test)]
mod tests {
    use super::run_with_forced_open_failure_for_tests;
    use super::ImageStore;
    use std::io;

    fn parse_hex_byte(s: &str) -> u8 {
        u8::from_str_radix(s, 16).unwrap()
    }

    fn verify_checksum(line: &str) {
        assert!(line.starts_with(':'), "record must start with ':'");
        let bytes = &line[1..];
        let len = parse_hex_byte(&bytes[0..2]) as usize;
        let addr_hi = parse_hex_byte(&bytes[2..4]);
        let addr_lo = parse_hex_byte(&bytes[4..6]);
        let rec_type = parse_hex_byte(&bytes[6..8]);
        let data_start = 8;
        let data_end = data_start + len * 2;
        let checksum = parse_hex_byte(&bytes[data_end..data_end + 2]);

        let mut sum: u8 = 0;
        sum = sum.wrapping_add(len as u8);
        sum = sum.wrapping_add(addr_hi);
        sum = sum.wrapping_add(addr_lo);
        sum = sum.wrapping_add(rec_type);
        for idx in (data_start..data_end).step_by(2) {
            let b = parse_hex_byte(&bytes[idx..idx + 2]);
            sum = sum.wrapping_add(b);
        }
        let expected = (!sum).wrapping_add(1);
        assert_eq!(checksum, expected, "checksum mismatch for {line}");
    }

    fn verify_srec_checksum(line: &str) {
        assert!(line.starts_with('S'), "record must start with S");
        let count = parse_hex_byte(&line[2..4]) as usize;
        let rest = &line[4..];
        assert_eq!(rest.len(), count * 2);
        let mut sum = count as u8;
        for idx in (0..rest.len()).step_by(2) {
            sum = sum.wrapping_add(parse_hex_byte(&rest[idx..idx + 2]));
        }
        assert_eq!(sum, 0xff, "checksum mismatch for {line}");
    }

    #[test]
    fn writes_hex_records_with_valid_checksums() {
        let mut image = ImageStore::new();
        image.store_slice(0x1000, &[0x01, 0x02, 0x03]);
        let mut out = Vec::new();
        image.write_hex_file(&mut out, None).unwrap();
        let text = String::from_utf8(out).unwrap();
        let lines: Vec<&str> = text.lines().collect();
        assert!(lines.len() >= 2);
        for line in &lines {
            verify_checksum(line);
        }
        assert_eq!(lines.last().copied(), Some(":00000001FF"));
    }

    #[test]
    fn includes_start_segment_record_when_requested() {
        let mut image = ImageStore::new();
        image.store_slice(0x0000, &[0xaa]);
        let mut out = Vec::new();
        image.write_hex_file(&mut out, Some("1234")).unwrap();
        let text = String::from_utf8(out).unwrap();
        let mut has_start = false;
        for line in text.lines() {
            if line.starts_with(":04000003") {
                has_start = true;
                verify_checksum(line);
            }
        }
        assert!(has_start);
    }

    #[test]
    fn includes_start_linear_record_for_wide_start_address() {
        let mut image = ImageStore::new();
        image.store_slice(0x123456, &[0xaa]);
        let mut out = Vec::new();
        image.write_hex_file(&mut out, Some("123456")).unwrap();
        let text = String::from_utf8(out).unwrap();
        assert!(text
            .lines()
            .any(|line| line.starts_with(":0400000500123456")));
    }

    #[test]
    fn write_bin_preserves_error_order_and_overlaps_across_blocks() {
        let mut out = vec![0x11];
        run_with_forced_open_failure_for_tests(|| {
            let image = ImageStore::new();
            for end in [0, 3] {
                let err = image.write_bin_file(&mut out, 1, end, 0).unwrap_err();
                assert_eq!(err.kind(), io::ErrorKind::PermissionDenied);
            }
        });
        let mut image = ImageStore::new();
        image.store_slice(u32::MAX - 4096, &[1; 4097]);
        image.store_slice(u32::MAX - 2, &[2, 3]);
        image.store(u32::MAX - 1, 4);
        image
            .write_bin_file(&mut out, u32::MAX - 3, u32::MAX, 0)
            .unwrap();
        assert_eq!(out, [0x11, 1, 2, 4, 1]);
        image.store_slice(u32::MAX, &[0, 1]);
        let err = image.write_bin_file(&mut out, 9, 8, 0).unwrap_err();
        assert_eq!(
            err.to_string(),
            "Address overflow while storing image slice"
        );
        assert_eq!(out, [0x11, 1, 2, 4, 1]);
    }

    #[test]
    fn write_bin_respects_range_and_fill() {
        let mut image = ImageStore::new();
        image.store(0x0010, 0xaa);
        image.store(0x0012, 0xbb);
        let mut out = Vec::new();
        image
            .write_bin_file(&mut out, 0x000f, 0x0013, 0xff)
            .unwrap();
        assert_eq!(out.len(), 5);
        assert_eq!(out, vec![0xff, 0xaa, 0xff, 0xbb, 0xff]);
    }

    #[test]
    fn writes_srec_records_with_valid_checksums() {
        let mut image = ImageStore::new();
        image.store_slice(0x1000, &[0xaa, 0xbb, 0xcc]);
        let mut out = Vec::new();
        image.write_srec_file(&mut out, None).unwrap();
        let text = String::from_utf8(out).unwrap();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["S1061000AABBCCB8", "S9030000FC"]);
        for line in &lines {
            verify_srec_checksum(line);
        }
    }

    #[test]
    fn writes_srec_wide_records_and_start_address() {
        let mut image = ImageStore::new();
        image.store_slice(0x123456, &[0xaa, 0xbb]);
        let mut out = Vec::new();
        image.write_srec_file(&mut out, Some("123456")).unwrap();
        let text = String::from_utf8(out).unwrap();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["S206123456AABBF8", "S8041234565F"]);
        for line in &lines {
            verify_srec_checksum(line);
        }
    }

    #[test]
    fn write_bin_rejects_descending_range() {
        let image = ImageStore::new();
        let mut out = Vec::new();
        let err = image
            .write_bin_file(&mut out, 0x2000, 0x1fff, 0xff)
            .expect_err("descending range should fail");
        assert_eq!(err.kind(), io::ErrorKind::InvalidInput);
        assert!(err
            .to_string()
            .contains("end address is less than start address"));
    }

    #[test]
    fn write_hex_emits_extended_linear_address_for_wide_addresses() {
        let mut image = ImageStore::new();
        image.store(0x123456, 0xaa);
        image.store(0x123457, 0xbb);
        let mut out = Vec::new();
        image.write_hex_file(&mut out, None).unwrap();
        let text = String::from_utf8(out).unwrap();
        assert!(text.contains(":020000040012"));
        assert!(text.contains(":02345600AABB"));
    }

    #[test]
    fn image_reads_keep_complete_records_across_blocks_and_ignore_a_partial_tail() {
        use std::io::Write;
        let mut image = ImageStore::new();
        assert_eq!(image.output_range().unwrap(), None);
        let values = (0..10003).map(|i| i as u8).collect::<Vec<_>>();
        image.store_slice(50, &values);
        image.store(0, 7);
        image.store(50, 8);
        image
            .backing_file
            .as_mut()
            .unwrap()
            .write_all(&[0xff; 4])
            .unwrap();

        let mut expected = (50..).zip(values).collect::<Vec<_>>();
        expected.extend([(0, 7), (50, 8)]);
        assert_eq!(image.entries().unwrap(), expected);
        assert_eq!(image.output_range().unwrap(), Some((0, 10052)));
        image.store_slice(u32::MAX, &[0, 0]);
        assert_eq!(
            image.output_range().unwrap_err().kind(),
            io::ErrorKind::InvalidInput
        );
    }

    #[test]
    fn output_range_supports_wide_addresses() {
        let mut image = ImageStore::new();
        image.store(0x010000, 0xaa);
        let range = image.output_range().expect("range").expect("some range");
        assert_eq!(range, (0x010000, 0x010000));
    }

    #[test]
    fn image_preserves_write_order_but_emits_the_last_value_at_each_address() {
        let mut image = ImageStore::new();
        image.store(0x1002, 0x11);
        image.store_slice(0x1000, &[0xaa, 0x22, 0xcc]);
        image.store(0x1001, 0xbb);
        assert_eq!(image.num_entries(), 5);
        assert_eq!(
            image.entries().unwrap(),
            [
                (0x1002, 0x11),
                (0x1000, 0xaa),
                (0x1001, 0x22),
                (0x1002, 0xcc),
                (0x1001, 0xbb),
            ]
        );
        assert_eq!(image.output_range().unwrap(), Some((0x1000, 0x1002)));

        let mut out = Vec::new();
        image
            .write_bin_file(&mut out, 0x0fff, 0x1002, 0xff)
            .unwrap();
        assert_eq!(out, [0xff, 0xaa, 0xbb, 0xcc]);
        out.clear();
        image.write_hex_file(&mut out, None).unwrap();
        assert_eq!(out, b":03100000AABBCCBC\n:00000001FF\n");
        out.clear();
        image.write_srec_file(&mut out, None).unwrap();
        assert_eq!(out, b"S1061000AABBCCB8\nS9030000FC\n");
    }

    #[test]
    fn store_slice_keeps_all_complete_entries_through_the_last_address() {
        let mut image = ImageStore::new();
        let start = u32::MAX - 4096;
        let values = (0..4098).map(|i| i as u8).collect::<Vec<_>>();
        image.store_slice(start, &values);
        image.store(0, 0xff);
        assert_eq!(image.num_entries(), 4097);
        let mut expected = Vec::new();
        for (addr, value) in (start..=u32::MAX).zip(values) {
            expected.extend(addr.to_be_bytes());
            expected.push(value);
        }
        let path = image.backing_file.as_ref().unwrap().path();
        assert_eq!(std::fs::read(path).unwrap(), expected);
        let err = image.entries().unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::InvalidInput);
        assert_eq!(
            err.to_string(),
            "Address overflow while storing image slice"
        );
    }

    #[test]
    fn store_slice_preserves_error_precedence_and_stops_at_the_count_limit() {
        let mut image = ImageStore::new();
        image.entries = usize::MAX - 1;
        image.store_slice(0x1234, &[0xaa, 0xbb]);
        assert_eq!(image.num_entries(), usize::MAX);
        let path = image.backing_file.as_ref().unwrap().path();
        assert_eq!(std::fs::read(path).unwrap(), [0, 0, 0x12, 0x34, 0xaa]);
        assert_eq!(
            image.init_error().unwrap().kind(),
            io::ErrorKind::InvalidData
        );

        run_with_forced_open_failure_for_tests(|| {
            let mut image = ImageStore::new();
            image.store_slice(u32::MAX, &[]);
            image.store_slice(u32::MAX, &[0xaa]);
            assert_eq!(
                image.init_error().unwrap().kind(),
                io::ErrorKind::PermissionDenied
            );
            image.store_slice(u32::MAX, &[0xaa, 0xbb]);
            assert_eq!(
                image.init_error().unwrap().kind(),
                io::ErrorKind::InvalidInput
            );
            assert_eq!(image.num_entries(), 0);
        });
    }

    #[test]
    fn mixed_image_writes_preserve_overlaps_and_clipping_through_the_last_address() {
        let mut image = ImageStore::new();
        let mut reference = Vec::new();
        let mut push = |start, len, seed: u8| {
            let bytes = (0..len)
                .map(|i| seed.wrapping_add(i as u8))
                .collect::<Vec<_>>();
            image.store_slice(start, &bytes);
            reference.extend((start..=u32::MAX).zip(bytes));
        };
        push(7, 6, 12);
        push(100, 8_192, 13);
        push(90, 8_193, 14);
        push(5, 1, 15);
        push(101, 8_191, 16);
        push(u32::MAX - 32_768, 32_769, 19);
        push(121, 21_387, 20);
        push(u32::MAX, 1, 22);
        assert_eq!(image.entries().unwrap(), reference);
        assert_eq!(image.num_entries(), reference.len());
        assert_eq!(image.output_range().unwrap(), Some((5, u32::MAX)));
        for (start, end) in [
            (0, 0),
            (6, 104),
            (100, 9050),
            (8_290, 29_000),
            (u32::MAX - 5, u32::MAX),
        ] {
            let mut expected = vec![44; (end - start + 1) as usize];
            for &(addr, value) in &reference {
                if (start..=end).contains(&addr) {
                    expected[(addr - start) as usize] = value;
                }
            }
            assert_eq!(image.binary_payload(start, end, 44).unwrap(), expected);
        }
        image.check_readable().unwrap();
    }

    #[test]
    fn small_image_records_survive_multiple_blocks_and_a_partial_tail() {
        use std::io::Write;
        let mut image = ImageStore::new();
        let mut reference = Vec::new();
        for n in 0..31 {
            let values = vec![n as u8; 417];
            image.store_slice(n * 5, &values);
            reference.extend((n * 5..).zip(values));
        }
        image
            .backing_file
            .as_mut()
            .unwrap()
            .write_all(&[0x01, 0x02, 0x03])
            .unwrap();
        assert_eq!(image.entries().unwrap(), reference);
    }

    #[test]
    fn short_and_large_slices_preserve_the_same_record_order() {
        let mut image = ImageStore::new();
        let mut expected = Vec::new();
        for len in [0u32, 1, 511, 512, 513, 8191, 8192, 8193, 16387] {
            let bytes: Vec<_> = (0..len).map(|i| (i * 3) as u8).collect();
            let start = u32::MAX.saturating_sub(len.saturating_sub(1));
            image.store_slice(start, &bytes);
            expected.extend((start..=u32::MAX).zip(bytes));
        }
        assert_eq!(image.num_entries(), expected.len());
        assert_eq!(image.entries().unwrap(), expected);
    }

    #[test]
    fn checking_an_image_preserves_records_and_reports_sticky_errors() {
        let mut image = ImageStore::new();
        image.check_readable().unwrap();
        image.store_slice(42, &[1, 2]);
        image.check_readable().unwrap();
        assert_eq!(image.entries().unwrap(), [(42, 1), (43, 2)]);
        image.store_slice(u32::MAX, &[1, 2]);
        let error = image.check_readable().unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::InvalidInput);
        assert_eq!(error.to_string(), image.entries().unwrap_err().to_string());
    }

    #[test]
    fn short_image_reads_preserve_split_entries_and_errors() {
        struct ShortReads<'a>(&'a [u8], bool);
        impl io::Read for ShortReads<'_> {
            fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
                self.1 = !self.1;
                if self.1 {
                    return Err(io::ErrorKind::Interrupted.into());
                }
                if self.0.is_empty() {
                    return Err(io::ErrorKind::PermissionDenied.into());
                }
                let len = buf.len().min(3);
                self.0.read(&mut buf[..len])
            }
        }
        let mut entries = Vec::new();
        let data = [1, 2, 3, 4, 0xab, 0, 0, 0, 0, 0xcd, 8];
        let error = super::visit_entries(ShortReads(&data, false), |entry| {
            entries.push((entry.addr, entry.value));
        })
        .unwrap_err();
        assert_eq!(entries, [(0x01020304, 0xab), (0, 0xcd)]);
        assert_eq!(error.kind(), io::ErrorKind::PermissionDenied);
    }

    #[test]
    fn large_appends_store_one_location_and_preserve_every_short_transfer() {
        use std::io::{self, Read};
        let mut image = ImageStore::new();
        let data = (0..super::BULK_BYTES * 3 + 17)
            .map(|i| i as u8)
            .collect::<Vec<_>>();
        image.store_slice(17, &[8, 7]);
        image.store_slice(9, &data);
        image.store(0, 5);
        let packed = std::fs::read(image.backing_file.as_ref().unwrap().path()).unwrap();
        assert_eq!(packed.len(), data.len() + 3 * super::ENTRY_SIZE);
        assert_eq!(image.runs.len(), 1);
        assert_eq!(image.runs[0].first, 2);
        let mut reference = vec![(17, 8), (18, 7)];
        reference.extend((9..).zip(data.iter().copied()));
        reference.push((0, 5));
        struct ShortReads<'a> {
            bytes: &'a [u8],
            odd: bool,
            error: Option<io::ErrorKind>,
        }
        impl Read for ShortReads<'_> {
            fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
                self.odd = !self.odd;
                if self.odd {
                    return Err(io::ErrorKind::Interrupted.into());
                }
                if self.bytes.is_empty() {
                    if let Some(err) = self.error {
                        return Err(err.into());
                    }
                }
                let n = buf.len().min(7);
                self.bytes.read(&mut buf[..n])
            }
        }
        for (size, entries) in [
            (7, 1),
            (10, 2),
            (27, 19),
            (packed.len() - 1, reference.len() - 1),
            (packed.len(), reference.len()),
        ] {
            for error in [
                None,
                Some(io::ErrorKind::UnexpectedEof),
                Some(io::ErrorKind::PermissionDenied),
            ] {
                let reader = ShortReads {
                    bytes: &packed[..size],
                    odd: false,
                    error,
                };
                let mut actual = Vec::new();
                let result = super::visit_image(reader, &image.runs, |addr, bytes| {
                    actual.extend((addr..).zip(bytes.iter().copied()))
                });
                if error == Some(io::ErrorKind::PermissionDenied) {
                    assert_eq!(result.unwrap_err().kind(), io::ErrorKind::PermissionDenied);
                } else {
                    result.unwrap();
                }
                assert_eq!(actual, reference[..entries]);
            }
        }
        let mut target = [0; 35];
        let mut entries = 4;
        let error =
            super::write_counted(&mut target.as_mut_slice(), &data, 1, &mut entries).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::WriteZero);
        assert_eq!(target, data[..35]);
        assert_eq!(entries, 39);
    }

    #[test]
    fn short_image_write_counts_only_complete_records() {
        let mut target = [0; 12];
        let mut count = 7;
        let err = super::write_entries(&mut target.as_mut_slice(), &[1; 15], &mut count)
            .expect_err("the third five-byte record does not fit");
        assert_eq!(err.kind(), io::ErrorKind::WriteZero);
        assert_eq!(count, 9);
        assert_eq!(target, [1; 12]);
    }

    #[test]
    fn store_slice_reports_address_overflow() {
        let mut image = ImageStore::new();
        image.store_slice(u32::MAX, &[0xaa, 0xbb]);
        let mut out = Vec::new();
        let err = image
            .write_hex_file(&mut out, None)
            .expect_err("overflow should be reported");
        assert_eq!(err.kind(), io::ErrorKind::InvalidInput);
        assert!(err
            .to_string()
            .contains("Address overflow while storing image slice"));
    }

    #[test]
    fn store_reports_entry_count_overflow() {
        let mut image = ImageStore::new();
        image.entries = usize::MAX;
        image.store(0x1000, 0xaa);
        let mut out = Vec::new();
        let err = image
            .write_hex_file(&mut out, None)
            .expect_err("overflow should be reported");
        assert_eq!(err.kind(), io::ErrorKind::InvalidData);
        assert!(err.to_string().contains("Image entry count overflow"));
    }

    #[test]
    fn forced_temp_open_failure_surfaces_early() {
        run_with_forced_open_failure_for_tests(|| {
            let image = ImageStore::new();
            let init_error = image.init_error().expect("init error should be present");
            assert_eq!(init_error.kind(), io::ErrorKind::PermissionDenied);
            let mut out = Vec::new();
            let err = image
                .write_hex_file(&mut out, None)
                .expect_err("write should fail when init failed");
            assert_eq!(err.kind(), io::ErrorKind::PermissionDenied);
        });
    }

    #[test]
    fn secure_tempfile_path_does_not_use_legacy_predictable_prefix() {
        let image = ImageStore::new();
        let path = image
            .backing_file
            .as_ref()
            .expect("backing tempfile should exist")
            .path();
        let filename = path
            .file_name()
            .and_then(|value| value.to_str())
            .expect("tempfile name should be utf-8 for this test");

        assert!(
            !filename.starts_with("opForge-image-"),
            "expected secure tempfile creation instead of legacy predictable naming"
        );
    }
}
