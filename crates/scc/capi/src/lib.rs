//! C API ownership contracts.
//!
//! Settings are owned handles: [`scc_compile`] consumes and frees them on both success and failure.
//! Setting functions only borrow settings and copy their input strings; callers retain ownership
//! of those strings and may release them after the call.
//!
//! A compilation result is owned by the caller and must be passed to [`scc_free_result`] exactly
//! once. Outputs, source references, and strings obtained from it are read-only borrows, valid
//! only until that result is freed. They must not be freed separately. Source reference functions
//! require a reference from the same output. Non-null handles must be live;
//! NULL handles are handled as documented per function.
//! Settings mutations require exclusive access. No handles or borrows may be
//! used after being consumed or freed. See [`scc_copy_error`] for its
//! zero-sized buffer exception.

use std::ffi::{CStr, c_char};
use std::marker::PhantomData;
#[cfg(unix)]
use std::os::unix::ffi::OsStrExt;
use std::path::{Path, PathBuf};
use std::ptr;

use mimalloc::MiMalloc;
use scc_core::{SccOutput, SccSettings, SourceRef, SourceRefType};

#[global_allocator]
static GLOBAL: MiMalloc = MiMalloc;

/// Creates owned settings to be consumed exactly once by [`scc_compile`].
/// The input string is copied and remains owned by the caller. Returns NULL when `r6_dir` is
/// NULL.
///
/// # Safety
/// The caller must ensure that `r6_dir` is a valid null-terminated UTF-8 string.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_settings_new(r6_dir: *const c_char) -> *mut SccSettings {
    if r6_dir.is_null() {
        return ptr::null_mut();
    }
    let r6_dir = unsafe { c_path(r6_dir) };
    let root_dir = r6_dir.parent().map(Path::to_owned).unwrap_or(r6_dir);
    Box::into_raw(Box::new(SccSettings::new(root_dir)))
}

/// # Safety
/// The caller must ensure that `settings` is a valid pointer to a `SccSettings` struct and
/// `path` is a valid null-terminated UTF-8 string. NULL arguments are ignored.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_settings_set_custom_cache_file(
    settings: *mut SccSettings,
    path: *const c_char,
) {
    let Some(settings) = (unsafe { settings.as_mut() }) else {
        return;
    };
    if path.is_null() {
        return;
    }
    settings.set_custom_cache_file(unsafe { c_path(path) });
}

/// # Safety
/// The caller must ensure that `settings` is a valid pointer to a `SccSettings` struct and
/// `path` is a valid null-terminated UTF-8 string. NULL arguments are ignored.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_settings_set_output_cache_file(
    settings: *mut SccSettings,
    path: *const c_char,
) {
    let Some(settings) = (unsafe { settings.as_mut() }) else {
        return;
    };
    if path.is_null() {
        return;
    }
    settings.set_output_cache_file(unsafe { c_path(path) });
}

/// # Safety
/// The caller must ensure that `settings` is a valid pointer to a `SccSettings` struct and
/// `path` is a valid null-terminated UTF-8 string. NULL arguments are ignored.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_settings_add_script_path(
    settings: *mut SccSettings,
    path: *const c_char,
) {
    let Some(settings) = (unsafe { settings.as_mut() }) else {
        return;
    };
    if path.is_null() {
        return;
    }
    settings.add_script_path(unsafe { c_path(path) });
}

/// Borrows settings exclusively to disable error popups; ownership stays with the caller.
/// A NULL `settings` pointer is ignored.
///
/// # Safety
/// If `settings` is non-null, it must point to a live `SccSettings` and be exclusively
/// accessible for the duration of the call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_settings_disable_error_popup(settings: *mut SccSettings) {
    if let Some(settings) = unsafe { settings.as_mut() } {
        settings.set_show_error_report(false);
    }
}

/// # Safety
/// The caller must ensure that `settings` is a valid pointer to a `SccSettings` struct and
/// `name` is a valid null-terminated string.
/// A name that is not valid UTF-8 is logged and ignored rather than aborting the host.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_settings_register_never_ref_type(
    settings: *mut SccSettings,
    name: *const c_char,
) {
    let Some(settings) = (unsafe { settings.as_mut() }) else {
        return;
    };
    if name.is_null() {
        return;
    }
    match unsafe { CStr::from_ptr(name) }.to_str() {
        Ok(name) => settings.register_never_ref_type(name.to_owned()),
        Err(err) => eprintln!("scc: ignoring @neverRef type with invalid name: {err}"),
    }
}

/// # Safety
/// The caller must ensure that `settings` is a valid pointer to a `SccSettings` struct and
/// `name` is a valid null-terminated string.
/// A name that is not valid UTF-8 is logged and ignored rather than aborting the host.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_settings_register_mixed_ref_type(
    settings: *mut SccSettings,
    name: *const c_char,
) {
    let Some(settings) = (unsafe { settings.as_mut() }) else {
        return;
    };
    if name.is_null() {
        return;
    }
    match unsafe { CStr::from_ptr(name) }.to_str() {
        Ok(name) => settings.register_mixed_ref_type(name.to_owned()),
        Err(err) => eprintln!("scc: ignoring @mixedRef type with invalid name: {err}"),
    }
}

/// Runs the compiler, consuming and freeing `settings` on both success and failure.
/// C callers must pass an owned, non-null handle from [`scc_settings_new`] exactly once
/// and must not access it afterward. The returned result is owned by the caller and must
/// be released exactly once with [`scc_free_result`].
///
/// # Safety
/// `settings` must be a live pointer returned by [`scc_settings_new`] and not used again
/// after this call. NULL is accepted as an error result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_compile(settings: *mut SccSettings) -> *mut SccResult {
    let settings = if settings.is_null() {
        SccResult::Error(anyhow::anyhow!("settings pointer must not be null"))
    } else {
        let settings = unsafe { Box::from_raw(settings) };
        match scc_core::compile(&settings) {
            Ok(output) => SccResult::Success(Box::new(output)),
            Err(err) => SccResult::Error(err),
        }
    };
    Box::into_raw(Box::new(settings))
}

/// Consumes and frees an owned result returned by [`scc_compile`].
/// C callers must pass a live, non-null result exactly once; NULL is a safe no-op.
/// All outputs, source references, and string views borrowed from it become invalid and
/// must not be accessed afterward.
///
/// # Safety
/// Any non-null `result` must be a live result returned by [`scc_compile`] and not freed
/// before this call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_free_result(result: *mut SccResult) {
    if !result.is_null() {
        drop(unsafe { Box::from_raw(result) });
    }
}

/// Borrows the successful output, or returns NULL on failure or a NULL result.
/// The output must not be modified or freed separately and is valid until [`scc_free_result`].
///
/// # Safety
/// A non-null `output` must point to a live result for the duration of the call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_get_success(output: *mut SccResult) -> *mut SccOutput {
    match unsafe { output.as_ref() } {
        Some(SccResult::Success(success)) => ptr::from_ref(success.as_ref()).cast_mut(),
        _ => ptr::null_mut(),
    }
}

/// Copies the error message and its underlying causes into caller-owned storage
/// without consuming `output`.
/// The copied bytes remain valid independently of the result.
/// Returns the number of bytes copied excluding the null terminator.
/// On error, a nonempty buffer is null-terminated and the message is truncated to fit,
/// always ending on a UTF-8 character boundary so the copied bytes stay valid UTF-8.
/// Returns zero without touching the buffer on success, on a NULL result or buffer,
/// or when `buffer_size` is zero.
///
/// # Safety
/// If `output` is non-null, it must point to a live result for the duration of the call.
/// If `buffer_size` is nonzero and `buffer` is non-null, `buffer` must be writable for at
/// least `buffer_size` bytes.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_copy_error(
    output: *mut SccResult,
    buffer: *mut c_char,
    buffer_size: usize,
) -> usize {
    if output.is_null() || buffer.is_null() || buffer_size == 0 {
        return 0;
    }
    match unsafe { &*output } {
        SccResult::Success(_) => 0,
        SccResult::Error(error) => {
            let error = format!("{error:#}");
            // Never cut through a multi-byte character: byte slicing at an
            // arbitrary offset would write invalid UTF-8 into the C buffer.
            let max_len = error.floor_char_boundary(buffer_size - 1);
            unsafe {
                ptr::copy_nonoverlapping(error.as_ptr(), buffer.cast(), max_len);
                buffer.add(max_len).write(0);
            }
            max_len
        }
    }
}

/// Borrows the source reference at `i`, or returns NULL when `output` is NULL or `i` is out
/// of bounds. The reference must not be modified or freed and is valid until
/// [`scc_free_result`].
///
/// # Safety
/// A non-null `output` must point to a live output borrowed from a result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_output_get_source_ref(
    output: *mut SccOutput,
    i: usize,
) -> *const SourceRef {
    let Some(output) = (unsafe { output.as_ref() }) else {
        return ptr::null();
    };
    output.refs().get(i).map_or(ptr::null(), ptr::from_ref)
}

/// Returns the source reference count for a live, borrowed output, or zero for NULL.
///
/// # Safety
/// A non-null `output` must point to a live output borrowed from a result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_output_source_ref_count(output: *mut SccOutput) -> usize {
    unsafe { output.as_ref() }.map_or(0, |output| output.refs().len())
}

/// Returns the entity type. `link` must be a live reference borrowed from `output`;
/// NULL pointers return `Undefined`.
///
/// # Safety
/// Non-null pointers must point to live output and source-reference values from the same
/// owning result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_source_ref_type(
    output: *mut SccOutput,
    link: *mut SourceRef,
) -> SourceRefType {
    let (Some(_output), Some(link)) = (unsafe { output.as_ref() }, unsafe { link.as_ref() }) else {
        return SourceRefType::Undefined;
    };
    link.type_()
}

/// Reports whether the entity is native. Both arguments must be live borrows from the same
/// result; NULL pointers return false.
///
/// # Safety
/// Non-null pointers must point to live output and source-reference values from the same
/// owning result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_source_ref_is_native(
    output: *mut SccOutput,
    link: *mut SourceRef,
) -> bool {
    !output.is_null() && !link.is_null()
}

/// Borrows the entity name as UTF-8 bytes without a null terminator.
/// `link` must belong to `output`; the view must not be modified or freed and is valid only
/// until the owning result is passed to [`scc_free_result`]. NULL pointers return an empty view.
///
/// # Safety
/// Non-null pointers must point to live output and source-reference values from the same
/// owning result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_source_ref_name(
    output: *mut SccOutput,
    link: *mut SourceRef,
) -> StrWithLen<'static> {
    let (Some(output), Some(link)) = (unsafe { output.as_ref() }, unsafe { link.as_ref() }) else {
        return StrWithLen::default();
    };
    output.name(link).unwrap_or_default().into()
}

/// Borrows the parent name as UTF-8 bytes without a null terminator.
/// `link` must belong to `output`; the view must not be modified or freed and is valid only
/// until the owning result is passed to [`scc_free_result`]. NULL pointers return an empty view.
///
/// # Safety
/// Non-null pointers must point to live output and source-reference values from the same
/// owning result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_source_ref_parent_name(
    output: *mut SccOutput,
    link: *mut SourceRef,
) -> StrWithLen<'static> {
    let (Some(output), Some(link)) = (unsafe { output.as_ref() }, unsafe { link.as_ref() }) else {
        return StrWithLen::default();
    };
    output.parent_name(link).unwrap_or_default().into()
}

/// Borrows the source path as UTF-8 bytes without a null terminator.
/// `link` must belong to `output`; the view must not be modified or freed and is valid only
/// until the owning result is passed to [`scc_free_result`]. NULL pointers return an empty view.
///
/// # Safety
/// Non-null pointers must point to live output and source-reference values from the same
/// owning result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_source_ref_path(
    output: *mut SccOutput,
    link: *mut SourceRef,
) -> StrWithLen<'static> {
    let (Some(output), Some(link)) = (unsafe { output.as_ref() }, unsafe { link.as_ref() }) else {
        return StrWithLen::default();
    };
    output
        .path(link)
        .and_then(|path| path.to_str())
        .unwrap_or_default()
        .into()
}

/// Returns the source line. `link` must be a live reference borrowed from `output`;
/// NULL pointers return zero.
///
/// # Safety
/// Non-null pointers must point to live output and source-reference values from the same
/// owning result.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn scc_source_ref_line(
    output: *mut SccOutput,
    link: *mut SourceRef,
) -> usize {
    let (Some(output), Some(link)) = (unsafe { output.as_ref() }, unsafe { link.as_ref() }) else {
        return 0;
    };
    output.line(link).unwrap_or(0)
}

unsafe fn c_path(r6_dir: *const c_char) -> PathBuf {
    if r6_dir.is_null() {
        return PathBuf::new();
    }
    let cstr = unsafe { CStr::from_ptr(r6_dir) };
    #[cfg(unix)]
    {
        PathBuf::from(std::ffi::OsStr::from_bytes(cstr.to_bytes()))
    }
    #[cfg(not(unix))]
    {
        PathBuf::from(cstr.to_string_lossy().as_ref())
    }
}

/// An owned compilation result. C callers must release it with [`scc_free_result`].
pub enum SccResult {
    Success(Box<SccOutput>),
    Error(anyhow::Error),
}

/// A borrowed UTF-8 string view, not null-terminated. Read exactly `len` bytes from `ptr`.
/// An empty view may have a null pointer; do not dereference it when `len` is zero.
/// Views returned by the C API are read-only and valid until [`scc_free_result`] frees their
/// owning result. Neither the pointer nor the view owns an allocation to free.
#[derive(Debug)]
#[repr(C)]
pub struct StrWithLen<'a> {
    ptr: *const c_char,
    len: usize,
    _marker: PhantomData<&'a str>,
}

impl<'a> From<&'a str> for StrWithLen<'a> {
    fn from(value: &str) -> Self {
        Self {
            ptr: value.as_ptr().cast(),
            len: value.len(),
            _marker: PhantomData,
        }
    }
}

impl Default for StrWithLen<'_> {
    fn default() -> Self {
        Self {
            ptr: std::ptr::null(),
            len: 0,
            _marker: PhantomData,
        }
    }
}

#[cfg(test)]
mod tests {
    use redscript_compiler_api::TypeInterner;
    use redscript_compiler_api::ast::{SourceMap, Span};

    use super::*;

    #[test]
    fn copy_error_accepts_null_zero_sized_buffer() {
        let mut result = SccResult::Error(anyhow::anyhow!("test error"));
        assert_eq!(
            unsafe { scc_copy_error(&mut result, ptr::null_mut(), 0) },
            0
        );
    }

    #[test]
    fn copy_error_rejects_null_pointers() {
        let mut result = SccResult::Error(anyhow::anyhow!("test error"));
        let mut buffer = [0xffu8; 16];
        assert_eq!(
            unsafe { scc_copy_error(ptr::null_mut(), buffer.as_mut_ptr().cast(), buffer.len()) },
            0
        );
        assert_eq!(
            unsafe { scc_copy_error(&mut result, ptr::null_mut(), buffer.len()) },
            0
        );
        assert_eq!(buffer, [0xff; 16]);
    }

    #[test]
    fn copy_error_leaves_zero_sized_buffer_untouched() {
        let mut result = SccResult::Error(anyhow::anyhow!("test error"));
        let mut buffer = [0xff];
        assert_eq!(
            unsafe { scc_copy_error(&mut result, buffer.as_mut_ptr().cast(), 0) },
            0
        );
        assert_eq!(buffer, [0xff]);
    }

    #[test]
    fn copy_error_terminates_one_byte_buffer() {
        let mut result = SccResult::Error(anyhow::anyhow!("test error"));
        let mut buffer = [0xff; 2];
        assert_eq!(
            unsafe { scc_copy_error(&mut result, buffer.as_mut_ptr().cast(), 1) },
            0
        );
        assert_eq!(buffer, [0, 0xff]);
    }

    #[test]
    fn copy_error_copies_message_and_terminator() {
        let mut result = SccResult::Error(anyhow::anyhow!("test error"));
        let mut buffer = [0xff; 12];
        let copied =
            unsafe { scc_copy_error(&mut result, buffer.as_mut_ptr().cast(), buffer.len()) };
        assert_eq!(copied, 10);
        assert_eq!(&buffer[..11], b"test error\0");
        assert_eq!(buffer[11], 0xff);
    }

    #[test]
    fn copy_error_truncates_and_terminates_message() {
        let mut result = SccResult::Error(anyhow::anyhow!("test error"));
        let mut buffer = [0xff; 6];
        let copied = unsafe { scc_copy_error(&mut result, buffer.as_mut_ptr().cast(), 5) };
        assert_eq!(copied, 4);
        assert_eq!(&buffer[..5], b"test\0");
        assert_eq!(buffer[5], 0xff);
    }

    #[test]
    fn copy_error_truncates_on_character_boundaries() {
        // `buffer_size - 1` lands inside a multi-byte character for every case
        // below; the copied prefix must still be valid UTF-8.
        for (text, size, expected) in [
            ("é", 2, 0),  // 2-byte char, room for 1 byte
            ("€", 3, 0),  // 3-byte char, room for 2 bytes
            ("😀", 4, 0), // 4-byte char, room for 3 bytes
            ("aé", 2, 1), // fit 'a', back off the 'é'
        ] {
            let mut result = SccResult::Error(anyhow::anyhow!(text));
            let mut buffer = [0xffu8; 8];
            let copied = unsafe { scc_copy_error(&mut result, buffer.as_mut_ptr().cast(), size) };
            assert_eq!(copied, expected, "text {text:?}, size {size}");
            assert_eq!(buffer[copied], 0, "null terminator after {text:?}");
            std::str::from_utf8(&buffer[..copied]).unwrap();
        }
    }

    #[test]
    fn invalid_utf8_type_names_are_ignored() {
        let mut settings = SccSettings::new(PathBuf::from("/"));
        let name = [0xffu8, 0xfe, 0x00];
        // A panic would unwind through `extern "C"` and abort the process, so
        // simply reaching the end of this test is the assertion.
        unsafe {
            scc_settings_register_never_ref_type(&mut settings, name.as_ptr().cast());
            scc_settings_register_mixed_ref_type(&mut settings, name.as_ptr().cast());
        }
    }

    #[test]
    fn null_ffi_handles_are_handled_safely() {
        let mut result = SccResult::Success(Box::new(SccOutput::new(
            SourceMap::new(),
            TypeInterner::default(),
            vec![],
        )));
        unsafe {
            assert!(scc_settings_new(ptr::null()).is_null());
            scc_free_result(ptr::null_mut());
            scc_settings_disable_error_popup(ptr::null_mut());
            scc_settings_set_custom_cache_file(ptr::null_mut(), ptr::null());
            scc_settings_set_output_cache_file(ptr::null_mut(), ptr::null());
            scc_settings_add_script_path(ptr::null_mut(), ptr::null());
            scc_settings_register_never_ref_type(ptr::null_mut(), ptr::null());
            scc_settings_register_mixed_ref_type(ptr::null_mut(), ptr::null());
            assert!(scc_get_success(ptr::null_mut()).is_null());
            assert!(scc_output_get_source_ref(ptr::null_mut(), 0).is_null());
            assert_eq!(scc_output_source_ref_count(ptr::null_mut()), 0);
            assert_eq!(
                scc_source_ref_type(ptr::null_mut(), ptr::null_mut()) as u8,
                SourceRefType::Undefined as u8
            );
            assert!(!scc_source_ref_is_native(ptr::null_mut(), ptr::null_mut()));
            assert!(scc_source_ref_name(ptr::null_mut(), ptr::null_mut()).len == 0);
            assert!(scc_source_ref_parent_name(ptr::null_mut(), ptr::null_mut()).len == 0);
            assert!(scc_source_ref_path(ptr::null_mut(), ptr::null_mut()).len == 0);
            assert_eq!(scc_source_ref_line(ptr::null_mut(), ptr::null_mut()), 0);

            let sources = SourceMap::new();
            let file = sources.push_back("test.reds", "");
            let mut link = SourceRef::Function("f".to_owned(), Span::new(0, 0, file));
            let link_ptr = ptr::from_mut(&mut link);
            assert_eq!(
                scc_source_ref_type(ptr::null_mut(), link_ptr) as u8,
                SourceRefType::Undefined as u8
            );
            assert!(!scc_source_ref_is_native(ptr::null_mut(), link_ptr));
            let first = scc_get_success(ptr::from_mut(&mut result));
            let second = scc_get_success(ptr::from_mut(&mut result));
            assert!(!first.is_null());
            assert_eq!(first, second);
        }
    }

    #[test]
    fn source_ref_lookup_is_bounds_checked() {
        let sources = SourceMap::new();
        let file = sources.push_back("test.reds", "");
        let ref_ = SourceRef::Function("f".to_owned(), Span::new(0, 0, file));
        let mut output = SccOutput::new(sources, TypeInterner::default(), vec![ref_]);
        let first = ptr::from_ref(&output.refs()[0]);
        unsafe {
            assert_eq!(scc_output_get_source_ref(&mut output, 0), first);
            assert!(scc_output_get_source_ref(&mut output, 1).is_null());
            assert!(scc_output_get_source_ref(&mut output, usize::MAX).is_null());
        }
    }

    #[test]
    fn copy_error_preserves_chain_after_result_is_freed() {
        let result = Box::into_raw(Box::new(SccResult::Error(
            anyhow::anyhow!("underlying I/O failure").context("cache context"),
        )));
        let mut buffer = [0xff; 128];
        let copied = unsafe { scc_copy_error(result, buffer.as_mut_ptr().cast(), buffer.len()) };
        unsafe { scc_free_result(result) };
        assert_eq!(&buffer[..copied], b"cache context: underlying I/O failure");
        assert_eq!(buffer[copied], 0);
    }

    #[test]
    fn str_with_len_has_correct_layout() {
        let mut data = [0u8; 16];
        unsafe {
            data.as_mut_ptr()
                .cast::<*const c_char>()
                .write(b"test".as_ptr().cast());
            data.as_mut_ptr().add(8).cast::<usize>().write(4);
            let str = data.as_ptr().cast::<StrWithLen<'_>>().read();
            assert_eq!(
                std::slice::from_raw_parts(str.ptr.cast::<u8>(), str.len),
                b"test"
            );
        }
    }

    #[test]
    fn source_ref_type_is_stable() {
        assert_eq!(SourceRefType::Undefined as u8, 0);
        assert_eq!(SourceRefType::Class as u8, 1);
        assert_eq!(SourceRefType::Field as u8, 2);
        assert_eq!(SourceRefType::Function as u8, 3);
        assert_eq!(SourceRefType::Enum as u8, 4);
    }
}
