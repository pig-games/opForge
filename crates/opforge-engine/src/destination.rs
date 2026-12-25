// SPDX-License-Identifier: GPL-3.0-or-later

use std::path::{Path, PathBuf};

#[derive(PartialEq, Eq, Hash)]
pub(super) enum DestinationIdentity {
    Path(PathBuf),
    #[cfg(any(unix, windows))]
    File(u64, u64),
}

#[cfg(unix)]
fn existing_file(path: &Path) -> Option<DestinationIdentity> {
    use std::os::unix::fs::MetadataExt;
    let metadata = std::fs::metadata(path).ok()?;
    Some(DestinationIdentity::File(metadata.dev(), metadata.ino()))
}

#[cfg(windows)]
fn metadata_handle(path: &Path) -> Option<std::fs::File> {
    use std::os::windows::fs::OpenOptionsExt;
    use windows_sys::Win32::Storage::FileSystem::FILE_FLAG_BACKUP_SEMANTICS;
    std::fs::OpenOptions::new()
        .access_mode(0)
        .custom_flags(FILE_FLAG_BACKUP_SEMANTICS)
        .open(path)
        .ok()
}

#[cfg(windows)]
fn existing_file(path: &Path) -> Option<DestinationIdentity> {
    use std::os::windows::io::AsRawHandle;
    use windows_sys::Win32::Storage::FileSystem::{
        GetFileInformationByHandle, BY_HANDLE_FILE_INFORMATION,
    };
    let file = metadata_handle(path)?;
    let mut info = BY_HANDLE_FILE_INFORMATION::default();
    // SAFETY: the live file owns the handle and info is the required output record.
    if unsafe { GetFileInformationByHandle(file.as_raw_handle(), &mut info) } == 0 {
        return None;
    }
    let id = (u64::from(info.nFileIndexHigh) << 32) | u64::from(info.nFileIndexLow);
    (id != 0).then_some(DestinationIdentity::File(
        u64::from(info.dwVolumeSerialNumber),
        id,
    ))
}

#[cfg(windows)]
fn ignores_case(directory: &Path) -> bool {
    use std::os::windows::io::AsRawHandle;
    use windows_sys::Win32::Storage::FileSystem::{
        FileCaseSensitiveInfo, GetFileInformationByHandleEx, FILE_CASE_SENSITIVE_INFO,
    };
    use windows_sys::Win32::System::SystemServices::FILE_CS_FLAG_CASE_SENSITIVE_DIR;
    let Some(dir) = metadata_handle(directory) else {
        return true;
    };
    let mut info = FILE_CASE_SENSITIVE_INFO::default();
    // SAFETY: the record type and buffer size match FileCaseSensitiveInfo.
    let known = unsafe {
        GetFileInformationByHandleEx(
            dir.as_raw_handle(),
            FileCaseSensitiveInfo,
            std::ptr::from_mut(&mut info).cast(),
            std::mem::size_of_val(&info) as u32,
        )
    };
    known == 0 || info.Flags & FILE_CS_FLAG_CASE_SENSITIVE_DIR == 0
}

#[cfg(target_os = "macos")]
fn ignores_case(directory: &Path) -> bool {
    use std::os::unix::ffi::OsStrExt;
    let Ok(name) = std::ffi::CString::new(directory.as_os_str().as_bytes()) else {
        return false;
    };
    // SAFETY: name is a live NUL-terminated path. Only a positive reply
    // establishes that two spellings are safe to use as distinct files.
    unsafe { libc::pathconf(name.as_ptr(), libc::_PC_CASE_SENSITIVE) <= 0 }
}

pub(super) fn destination_identity(path: &Path) -> DestinationIdentity {
    #[cfg(any(unix, windows))]
    if let Some(identity) = existing_file(path) {
        return identity;
    }
    let resolved =
        crate::archive_build::canonical_destination(path).unwrap_or_else(|_| path.to_path_buf());
    // For new files, query the existing parent without creating a probe file.
    // Normalize only the missing suffix, never a case-sensitive ancestor.
    #[cfg(any(windows, target_os = "macos"))]
    if let Some(parent) = resolved.ancestors().skip(1).find(|p| p.is_dir()) {
        if ignores_case(parent) {
            let suffix = resolved.strip_prefix(parent).expect("ancestor");
            return DestinationIdentity::Path(parent.join(suffix.as_os_str().to_ascii_lowercase()));
        }
    }
    DestinationIdentity::Path(resolved)
}

pub fn same_destination(left: &Path, right: &Path) -> bool {
    destination_identity(left) == destination_identity(right)
}

/// Host reports can collide with an include even if preprocessing fails
/// before it returns the dependency list. Remember the first such path.
#[derive(Default)]
pub(super) struct HostDestinations<'a> {
    pub paths: &'a [PathBuf],
    pub conflict: std::sync::OnceLock<PathBuf>,
}

impl HostDestinations<'_> {
    pub fn check(&self, path: &Path) -> std::io::Result<()> {
        if self.paths.iter().any(|other| same_destination(path, other)) {
            let _ = self.conflict.set(path.to_owned());
            return Err(std::io::Error::other(
                "destination conflicts with a host report",
            ));
        }
        Ok(())
    }
}
