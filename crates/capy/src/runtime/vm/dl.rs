use std::collections::HashMap;
use std::sync::LazyLock;

use crate::heap::mmtk::util::Address;
use parking_lot::Mutex;

use crate::prelude::*;
use crate::runtime::prelude::*;

pub(crate) struct DynLib {
    pub path: Option<std::path::PathBuf>,
    pub handle: Address,
    pub flags: i32,
}

pub(crate) static OPEN_HANDLES: LazyLock<Mutex<HashMap<Address, DynLib>>> =
    LazyLock::new(|| Mutex::new(HashMap::new()));

pub(crate) struct Extension {
    pub path: std::path::PathBuf,
    pub handle: Address,
}

pub(crate) static LOADED_EXTENSIONS: LazyLock<Mutex<Vec<Extension>>> =
    LazyLock::new(|| Mutex::new(Vec::new()));

pub type StaticOnLoad =
    unsafe extern "C" fn(*mut crate::api::SniEnv<'static>, *mut libc::c_void) -> libc::c_int;

/// A native extension linked into the executable (`capyc --static --static-native`).
/// `key` is `<package-id>/<name>` for the libmap key `(#%native <package-id> <name>)`; `init` is
/// its `SNI_OnLoad`, given its own symbol so several can be linked in.
#[derive(Clone, Copy)]
pub struct StaticExtension {
    pub key: &'static str,
    pub init: StaticOnLoad,
}

/// Extensions linked into the executable; `%load-native-extension` runs the `init` of a
/// key found here instead of opening a library.
static STATIC_EXTENSIONS: LazyLock<Mutex<Vec<StaticExtension>>> =
    LazyLock::new(|| Mutex::new(Vec::new()));

/// Called by the executable's `main` before the runtime is created; a key registered
/// twice keeps its first entry.
pub fn register_static_extensions(extensions: &[StaticExtension]) {
    let mut table = STATIC_EXTENSIONS.lock();
    for extension in extensions {
        if !table.iter().any(|known| known.key == extension.key) {
            table.push(*extension);
        }
    }
}

fn static_extension(key: &str) -> Option<StaticExtension> {
    STATIC_EXTENSIONS
        .lock()
        .iter()
        .find(|extension| extension.key == key)
        .copied()
}

#[scheme(path=capy)]
mod dl_ops {
    use std::path::PathBuf;

    #[scheme(name = "dlopen")]
    pub fn dlopen(name: Value<'gc>, flags: i32) -> Value<'gc> {
        let handle = if name == Value::new(false) {
            unsafe { libc::dlopen(std::ptr::null(), flags) }
        } else if name.is::<Str>() {
            let s = name.downcast::<Str>().to_string();
            let Ok(cstr) = std::ffi::CString::new(s) else {
                return call.wrong_argument_violation(
                    "dlopen",
                    "expected string without NUL characters",
                    None,
                    None,
                    2,
                    &[name, flags.into()],
                );
            };
            // SAFETY: `cstr` is NUL-terminated.
            unsafe { libc::dlopen(cstr.as_ptr(), flags) }
        } else {
            return call.wrong_argument_violation(
                "dlopen",
                "expected string or false",
                None,
                None,
                2,
                &[name, flags.into()],
            );
        };

        if handle.is_null() {
            let dlerror = unsafe {
                let err_ptr = libc::dlerror();
                if err_ptr.is_null() {
                    "unknown error".to_string()
                } else {
                    let cstr = std::ffi::CStr::from_ptr(err_ptr);
                    cstr.to_string_lossy().into_owned()
                }
            };
            return call.raise_error(
                "dlopen",
                &format!("file: {name}, error: {dlerror}"),
                &[name, flags.into()],
            );
        }
        OPEN_HANDLES.lock().insert(
            Address::from_ptr(handle),
            DynLib {
                handle: Address::from_ptr(handle),
                path: if name.is::<Str>() {
                    Some(PathBuf::from(name.downcast::<Str>().to_string()))
                } else {
                    None
                },
                flags,
            },
        );
        let ptr = ctx.allocate_with(Pointer::new(handle as _), pointer_header_word());
        ptr.into()
    }
    #[scheme(name = "dlclose")]
    pub fn dlclose(handle: Gc<'gc, Pointer<'gc>>) -> Value<'gc> {
        let handle_ptr = handle.value();

        // SAFETY: FFI: handle was obtained from a previous dlopen
        let result = unsafe { libc::dlclose(handle_ptr as _) };
        if result != 0 {
            let dlerror = unsafe {
                let err_ptr = libc::dlerror();
                if err_ptr.is_null() {
                    "unknown error".to_string()
                } else {
                    let cstr = std::ffi::CStr::from_ptr(err_ptr);
                    cstr.to_string_lossy().into_owned()
                }
            };
            return call.raise_error(
                "dlclose",
                &format!("handle: {handle:p}, error: {dlerror}"),
                &[handle.into()],
            );
        }

        OPEN_HANDLES
            .lock()
            .remove(&Address::from_ptr(handle_ptr as _));

        Value::new(true)
    }

    #[scheme(name = "dlsym")]
    pub fn dlsym(handle: Gc<'gc, Pointer<'gc>>, symbol: Value<'gc>) -> Value<'gc> {
        let handle_ptr = handle.value();

        let symbol_cstr = if symbol.is::<Str>() {
            let s = symbol.downcast::<Str>().to_string();
            match std::ffi::CString::new(s) {
                Ok(cstr) => cstr,
                Err(_) => {
                    return call.wrong_argument_violation(
                        "dlsym",
                        "expected string without NUL characters",
                        None,
                        None,
                        2,
                        &[handle.into(), symbol],
                    );
                }
            }
        } else {
            return call.wrong_argument_violation(
                "dlsym",
                "expected string",
                None,
                None,
                2,
                &[handle.into(), symbol],
            );
        };

        let sym_ptr = unsafe { libc::dlsym(handle_ptr as _, symbol_cstr.as_ptr()) };
        if sym_ptr.is_null() {
            let dlerror = unsafe {
                let err_ptr = libc::dlerror();
                if err_ptr.is_null() {
                    "unknown error".to_string()
                } else {
                    let cstr = std::ffi::CStr::from_ptr(err_ptr);
                    cstr.to_string_lossy().into_owned()
                }
            };
            return call.raise_error(
                "dlsym",
                &format!(
                    "handle: {handle:p}, symbol: {}, error: {dlerror}",
                    symbol_cstr.to_string_lossy()
                ),
                &[handle.into(), symbol],
            );
        }

        let ptr = ctx.allocate_with(Pointer::new(sym_ptr as _), pointer_header_word());
        ptr.into()
    }

    /// Whether KEY, a string, names an extension that is linked into the executable.
    #[scheme(name = "%static-native-extension?")]
    pub fn static_native_extension_p(key: StringRef<'gc>) -> Value<'gc> {
        Value::new(static_extension(&key.to_string()).is_some())
    }

    /// Loads the native extension named by PATH: the key of a linked-in extension runs its
    /// `SNI_OnLoad`, any other string is a shared library opened with `dlopen`.
    #[scheme(name = "%load-native-extension")]
    pub fn load_native_extension(path: StringRef<'gc>) -> Result<Value<'gc>, Value<'gc>> {
        if let Some(extension) = static_extension(&path.to_string()) {
            let name = PathBuf::from(path.to_string());
            if LOADED_EXTENSIONS
                .lock()
                .iter()
                .any(|known| known.path == name)
            {
                return Ok(Value::new(true));
            }
            let mut env = crate::api::SniEnv::new(ctx);
            let env_ptr = env.as_ptr();
            // SAFETY: extension OnLoad contract; the table was registered by the executable.
            let rc = unsafe { (extension.init)(env_ptr, std::ptr::null_mut()) };
            if rc != 0 {
                call.raise_error(
                    "load-native-extension",
                    &format!("SNI_OnLoad failed with code {rc} in {path}"),
                    &[path.into()],
                );
                return Err(Value::undefined());
            }
            LOADED_EXTENSIONS.lock().push(Extension {
                path: name,
                handle: Address::ZERO,
            });
            return Ok(Value::new(true));
        }
        let Ok(cpath) = std::ffi::CString::new(path.to_string()) else {
            call.raise_error(
                "load-native-extension",
                &format!("path contains a NUL character: {path}"),
                &[path.into()],
            );
            return Err(Value::undefined());
        };
        // SAFETY: `cpath` is NUL-terminated.
        let handle = unsafe { libc::dlopen(cpath.as_ptr(), libc::RTLD_NOW | libc::RTLD_LOCAL) };
        if handle.is_null() {
            let dlerror = unsafe {
                let err_ptr = libc::dlerror();
                if err_ptr.is_null() {
                    "unknown error".to_string()
                } else {
                    let cstr = std::ffi::CStr::from_ptr(err_ptr);
                    cstr.to_string_lossy().into_owned()
                }
            };
            call.raise_error(
                "load-native-extension",
                &format!("failed to load {}: {}", path, dlerror),
                &[path.into()],
            );
            return Err(Value::undefined());
        }
        // SAFETY: handle is valid; the name is NUL-terminated.
        let version_symbol = unsafe { libc::dlsym(handle, c"SNI_ABIVersion".as_ptr() as _) };
        let fail = |message: String| {
            // SAFETY: handle came from dlopen above and nothing from it is in use.
            unsafe { libc::dlclose(handle) };
            call.raise_error("load-native-extension", &message, &[path.into()]);
        };
        if version_symbol.is_null() {
            fail(format!(
                "{path} does not export SNI_ABIVersion; rebuild it against the capy.h of this runtime"
            ));
            return Err(Value::undefined());
        }
        // SAFETY: the symbol is `unsigned SNI_ABIVersion(void)` by the SNI contract.
        let version = unsafe {
            std::mem::transmute::<*mut libc::c_void, unsafe extern "C" fn() -> u32>(version_symbol)(
            )
        };
        if version != crate::api::SNI_ABI_VERSION {
            fail(format!(
                "{path} was built for SNI ABI version {version}, this runtime is version {}",
                crate::api::SNI_ABI_VERSION
            ));
            return Err(Value::undefined());
        }
        // SAFETY: handle is valid.
        let sni_onload = unsafe { libc::dlsym(handle, c"SNI_OnLoad".as_ptr() as _) };
        if !sni_onload.is_null() {
            type OnLoad = unsafe extern "C" fn(
                *mut crate::api::SniEnv<'static>,
                *mut libc::c_void,
            ) -> libc::c_int;
            // SAFETY: symbol resolved from the extension.
            let init: OnLoad = unsafe { std::mem::transmute(sni_onload) };
            let mut env = crate::api::SniEnv::new(ctx);
            let env_ptr = env.as_ptr();
            // SAFETY: extension OnLoad contract.
            let rc = unsafe { init(env_ptr, std::ptr::null_mut()) };
            if rc != 0 {
                call.raise_error(
                    "load-native-extension",
                    &format!("SNI_OnLoad failed with code {rc} in {path}"),
                    &[path.into()],
                );
                return Err(Value::undefined());
            }
            LOADED_EXTENSIONS.lock().push(Extension {
                path: PathBuf::from(path.to_string()),
                handle: Address::from_ptr(handle),
            });
            return Ok(Value::new(true));
        }

        fail(format!("{path} does not export SNI_OnLoad"));
        Err(Value::undefined())
    }
}
pub(crate) fn init_dl<'gc>(ctx: MutationContext<'gc>) {
    dl_ops::register(ctx);
}
