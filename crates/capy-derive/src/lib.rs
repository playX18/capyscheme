use quote::ToTokens;
use syn::{Meta, punctuated::Punctuated};

/// Exposes a Rust `fn`, `static` or `mod` to Scheme; any other item panics. A function gets a
/// trampoline with argument and result conversion, a static is registered as a variable,
/// and a module has all its items processed.
#[proc_macro_attribute]
pub fn scheme(
    input: proc_macro::TokenStream,
    item: proc_macro::TokenStream,
) -> proc_macro::TokenStream {
    let input = syn::parse_macro_input!(input as Input);
    let item = syn::parse_macro_input!(item as syn::Item);

    match item {
        syn::Item::Fn(fun) => fun::handle(input, fun)
            .map(|mut x| x.emit_tokens())
            .unwrap_or_else(|e| e.to_compile_error())
            .into(),
        syn::Item::Static(static_) => var::handle(input, static_)
            .map(|x| x.to_tokens())
            .unwrap_or_else(|e| e.to_compile_error())
            .into(),
        syn::Item::Mod(module) => module::handle(input, module)
            .map(|mut x| x.emit_tokens())
            .unwrap_or_else(|e| e.to_compile_error())
            .into(),

        _ => panic!("#[scheme] can only be applied to functions"),
    }
}

/// Matches a Scheme [`Value`]: `scm_match!(ctx, value, { PATTERN [if GUARD] => EXPR, .. })`. Arms run
/// top to bottom, a guard runs after its pattern binds, and no match panics. Literal symbols and
/// strings are cached per site; duplicate binding names in a pattern are rejected.
///
/// | Pattern                | Matches                                      |
/// |------------------------|----------------------------------------------|
/// | `_`                    | anything                                     |
/// | `name`                 | anything, bound to a Rust identifier         |
/// | `()`                   | the null value                               |
/// | bool, number, char     | that literal                                 |
/// | string literal         | an `r5rs_equal` string                       |
/// | `'name`, `sym("name")` | that symbol                                  |
/// | `(p1 .. pn)`           | a proper list; patterns may nest             |
/// | `(p1 .. pn . tail)`    | a dotted list, `tail` matching the final cdr |
#[proc_macro]
pub fn scm_match(input: proc_macro::TokenStream) -> proc_macro::TokenStream {
    scm_match::expand(input)
        .unwrap_or_else(|e| e.to_compile_error())
        .into()
}

mod fun;
mod module;
mod scm_match;
mod var;

pub(crate) struct Input {
    pub meta: Punctuated<Meta, syn::token::Comma>,
}

impl syn::parse::Parse for Input {
    fn parse(input: syn::parse::ParseStream) -> syn::Result<Self> {
        let meta = Punctuated::parse_terminated(input)?;
        Ok(Input { meta })
    }
}

#[derive(Clone, PartialEq, Eq)]
pub(crate) enum ModulePath {
    Capy,
    Concrete(syn::Path),
}

impl ModulePath {
    /// Given a path to module, produces code to resolve it.
    pub fn resolve(&self) -> proc_macro2::TokenStream {
        match self {
            ModulePath::Capy => quote::quote! {
                ctx.globals().capy_instance()
            },

            ModulePath::Concrete(path) => {
                let path = path
                    .segments
                    .iter()
                    .map(|seg| seg.ident.to_string())
                    .collect::<Vec<_>>()
                    .join(" ");

                quote::quote! {
                    ctx.ensure_instance(#path)
                }
            }
        }
    }
}

pub(crate) fn get_module_path(
    meta: &Punctuated<Meta, syn::token::Comma>,
) -> syn::Result<ModulePath> {
    let mut module = None;
    for meta in meta {
        match meta {
            syn::Meta::NameValue(kv) if kv.path.is_ident("module") => {
                if let syn::Expr::Path(ref expr_path) = kv.value {
                    if module.is_some() {
                        return Err(syn::Error::new_spanned(
                            kv.clone(),
                            "Duplicate 'module_path' attribute for #[scheme]",
                        ));
                    }
                    module = Some(ModulePath::Concrete(expr_path.path.clone()));
                } else {
                    return Err(syn::Error::new_spanned(
                        kv.clone(),
                        "Expected path for 'module' attribute",
                    ));
                }
            }

            _ => continue,
        }
    }

    Ok(module.unwrap_or(ModulePath::Capy))
}

pub(crate) fn get_name(
    key: Option<&str>,
    meta: &Punctuated<Meta, syn::token::Comma>,
) -> syn::Result<Option<syn::LitStr>> {
    let mut name = None;
    let key = key.unwrap_or("name");
    for meta in meta {
        match meta {
            syn::Meta::NameValue(nv) if nv.path.is_ident(key) => {
                if let syn::Expr::Lit(lit) = &nv.value
                    && let syn::Lit::Str(litstr) = &lit.lit
                {
                    if name.is_some() {
                        return Err(syn::Error::new_spanned(
                            nv,
                            "Duplicate 'name' attribute for #[scheme]",
                        ));
                    }
                    name = Some(litstr.clone());
                } else {
                    return Err(syn::Error::new_spanned(
                        nv,
                        "Expected string literal for 'name'",
                    ));
                }
            }
            _ => {}
        }
    }

    Ok(name)
}

pub(crate) fn get_ident(
    key: Option<&str>,
    meta: &Punctuated<Meta, syn::token::Comma>,
) -> syn::Result<Option<syn::Ident>> {
    let mut ident = None;
    let key = key.unwrap_or("name");
    for meta in meta {
        match meta {
            syn::Meta::NameValue(nv) if nv.path.is_ident(key) => {
                if let syn::Expr::Path(expr_path) = &nv.value {
                    if expr_path.path.segments.len() != 1 {
                        return Err(syn::Error::new_spanned(
                            nv,
                            "Expected single identifier for 'name'",
                        ));
                    }
                    let id = expr_path
                        .path
                        .segments
                        .first()
                        .expect("invariant holds")
                        .ident
                        .clone();
                    if ident.is_some() {
                        return Err(syn::Error::new_spanned(
                            nv,
                            "Duplicate 'name' attribute for #[scheme]",
                        ));
                    }
                    ident = Some(id);
                } else {
                    return Err(syn::Error::new_spanned(
                        nv,
                        "Expected identifier for 'name'",
                    ));
                }
            }
            _ => {}
        }
    }

    Ok(ident)
}

pub(crate) fn get_path(
    key: Option<&str>,
    meta: &Punctuated<Meta, syn::token::Comma>,
) -> syn::Result<Option<syn::Path>> {
    let mut path = None;
    let key = key.unwrap_or("path");
    for meta in meta {
        match meta {
            syn::Meta::NameValue(nv) if nv.path.is_ident(key) => {
                if let syn::Expr::Path(expr_path) = &nv.value {
                    if path.is_some() {
                        return Err(syn::Error::new_spanned(
                            nv,
                            "Duplicate 'path' attribute for #[scheme]",
                        ));
                    }
                    path = Some(expr_path.path.clone());
                } else {
                    return Err(syn::Error::new_spanned(nv, "Expected path for 'path'"));
                }
            }
            _ => {}
        }
    }

    Ok(path)
}

impl std::fmt::Debug for ModulePath {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ModulePath::Capy => write!(f, "(capy)"),
            ModulePath::Concrete(path) => write!(f, "{}", path.to_token_stream()),
        }
    }
}

use proc_macro2::Span;
use quote::{quote, quote_spanned};
use syn::{
    parse::{Parse, ParseStream},
    spanned::Spanned,
    visit_mut::VisitMut,
};
use synstructure::{AddBounds, decl_derive};

#[doc(hidden)]
#[proc_macro]
pub fn __unelide_lifetimes(input: proc_macro::TokenStream) -> proc_macro::TokenStream {
    struct Input {
        lt: syn::Lifetime,
        ty: syn::Type,
    }

    impl Parse for Input {
        fn parse(input: ParseStream) -> syn::Result<Self> {
            let lt: syn::Lifetime = input.parse()?;
            let _: syn::Token!(;) = input.parse()?;
            let ty: syn::Type = input.parse()?;
            Ok(Self { lt, ty })
        }
    }

    struct UnelideLifetimes(syn::Lifetime);

    impl VisitMut for UnelideLifetimes {
        fn visit_lifetime_mut(&mut self, i: &mut syn::Lifetime) {
            if i.ident == "_" {
                *i = self.0.clone();
            }
        }
    }

    let mut input = syn::parse_macro_input!(input as Input);
    UnelideLifetimes(input.lt).visit_type_mut(&mut input.ty);
    input.ty.to_token_stream().into()
}

fn trace_derive(s: synstructure::Structure) -> proc_macro2::TokenStream {
    fn find_collect_meta(attrs: &[syn::Attribute]) -> syn::Result<Option<&syn::Attribute>> {
        let mut found = None;
        for attr in attrs {
            if attr.path().is_ident("collect") && found.replace(attr).is_some() {
                return Err(syn::parse::Error::new_spanned(
                    attr.path(),
                    "Cannot specify multiple `#[collect]` attributes! Consider merging them.",
                ));
            }
        }

        Ok(found)
    }

    // `Drop` is not necessarily safe for `Collect` types, so each derive picks a mode: require
    // `'static`, forbid a `Drop` impl (`no_drop`), or allow one that must not access GC pointers
    // during `drop` (`unsafe_drop`).
    #[derive(PartialEq)]
    enum Mode {
        RequireStatic,
        NoDrop,
        UnsafeDrop,
    }

    let mut mode = None;
    let mut override_bound = None;
    let mut gc_lifetime = None;

    fn usage_error(meta: &syn::meta::ParseNestedMeta, msg: &str) -> syn::parse::Error {
        meta.error(format_args!(
            "{msg}. `#[collect(...)]` requires one mode (`require_static`, `no_drop`, or `unsafe_drop`) and optionally `bound = \"...\"`."
        ))
    }

    let result = match find_collect_meta(&s.ast().attrs) {
        Ok(Some(attr)) => attr.parse_nested_meta(|meta| {
            if meta.path.is_ident("bound") {
                if override_bound.is_some() {
                    return Err(usage_error(&meta, "multiple bounds specified"));
                }

                let lit: syn::LitStr = meta.value()?.parse()?;
                override_bound = Some(lit);
                return Ok(());
            }

            if meta.path.is_ident("gc_lifetime") {
                if gc_lifetime.is_some() {
                    return Err(usage_error(&meta, "multiple `'gc` lifetimes specified"));
                }

                let lit: syn::Lifetime = meta.value()?.parse()?;
                gc_lifetime = Some(lit);
                return Ok(());
            }

            meta.input.parse::<syn::parse::Nothing>()?;

            if mode.is_some() {
                return Err(usage_error(&meta, "multiple modes specified"));
            } else if meta.path.is_ident("require_static") {
                mode = Some(Mode::RequireStatic);
            } else if meta.path.is_ident("no_drop") {
                mode = Some(Mode::NoDrop);
            } else if meta.path.is_ident("unsafe_drop") {
                mode = Some(Mode::UnsafeDrop);
            } else {
                return Err(usage_error(&meta, "unknown option"));
            }
            Ok(())
        }),
        Ok(None) => Ok(()),
        Err(err) => Err(err),
    };

    if let Err(err) = result {
        return err.to_compile_error();
    }

    let mode = mode.unwrap_or(Mode::NoDrop);

    let where_clause = if mode == Mode::RequireStatic {
        quote!(where Self: 'static)
    } else {
        override_bound
            .as_ref()
            .map(|x| {
                x.parse()
                    .expect("`#[collect]` failed to parse explicit trait bound expression")
            })
            .unwrap_or_else(|| quote!())
    };

    let mut errors = vec![];

    let collect_impl = {
        let mut impl_struct = s.clone();

        let mut static_bindings = vec![];

        // A field-level `require_static` adds a `FieldType: 'static` bound: the field holds no `Gc`
        // pointers, so `needs_trace` and `trace` may ignore it.
        impl_struct.filter(|b| match find_collect_meta(&b.ast().attrs) {
            Ok(Some(attr)) => {
                let mut static_binding = false;
                let result = attr.parse_nested_meta(|meta| {
                    if meta.input.is_empty() && meta.path.is_ident("require_static") {
                        static_binding = true;
                        static_bindings.push(b.ast().ty.clone());
                        Ok(())
                    } else {
                        Err(meta.error("Only `#[collect(require_static)]` is supported on a field"))
                    }
                });
                errors.extend(result.err());
                !static_binding
            }
            Ok(None) => true,
            Err(err) => {
                errors.push(err);
                true
            }
        });

        for static_binding in static_bindings {
            impl_struct.add_where_predicate(syn::parse_quote! { #static_binding: 'static });
        }

        // `#[collect(require_static)]` only makes sense on fields, not enum variants.
        if let syn::Data::Enum(..) = impl_struct.ast().data {
            for v in impl_struct.variants() {
                for attr in v.ast().attrs {
                    if attr.path().is_ident("collect") {
                        errors.push(syn::parse::Error::new_spanned(
                            attr.path(),
                            "`#[collect]` is not suppported on enum variants",
                        ));
                    }
                }
            }
        }

        impl_struct.bind_with(|_| synstructure::BindStyle::RefMut);

        let trace_body = impl_struct.each(|bi| {
            let call_span = bi.ast().span().resolved_at(Span::call_site());
            quote_spanned!(call_span=>
                {
                    let bi = #bi;
                    vis.trace(bi);
                }
            )
        });

        let weak_body = impl_struct.each(|bi| {
            let call_span = bi.ast().span().resolved_at(Span::call_site());

            quote_spanned!(call_span=>
                {
                    let bi = #bi;
                    weak_processor.process(bi);
                }
            )
        });

        if gc_lifetime.is_none() {
            let mut all_lifetimes =
                impl_struct
                    .ast()
                    .generics
                    .params
                    .iter()
                    .filter_map(|p| match p {
                        syn::GenericParam::Lifetime(lt) => Some(lt),
                        _ => None,
                    });

            if let Some(lt) = all_lifetimes.next() {
                if all_lifetimes.next().is_none() {
                    gc_lifetime = Some(lt.lifetime.clone());
                } else {
                    panic!(
                        "deriving `Collect` on a type with multiple lifetime parameters requires a `#[collect(gc_lifetime = ...)]` attribute"
                    );
                }
            }
        };

        if override_bound.is_some() {
            impl_struct.add_bounds(AddBounds::None);
        } else {
            impl_struct.add_bounds(AddBounds::Generics);
        };

        if let Some(_gc_lifetime) = gc_lifetime {
            impl_struct.gen_impl(quote! {
                gen unsafe impl  crate::heap::Trace for @Self #where_clause {
                    #[inline]
                    unsafe fn trace(&mut self, vis: &mut   crate::heap::collection::Visitor) {
                        match *self { #trace_body }
                    }

                    #[inline]
                    unsafe fn process_weak_refs(&mut self, weak_processor: &mut   crate::heap::weak::WeakProcessor) {
                        match *self { #weak_body }
                    }
                }
            })
        } else {
            impl_struct.gen_impl(quote! {
                gen unsafe impl<'gc>   crate::heap::Trace for @Self #where_clause {

                    #[inline]
                    unsafe fn trace(&mut self, vis: &mut   crate::heap::collection::Visitor) {
                        match *self { #trace_body }
                    }

                    #[inline]
                    unsafe fn process_weak_refs(&mut self, weak_processor: &mut   crate::heap::weak::WeakProcessor) {
                        match *self { #weak_body }
                    }
                }
            })
        }
    };

    let errors = errors.into_iter().map(|e| e.to_compile_error());
    quote! {
        #collect_impl
        #(#errors)*
    }
}

decl_derive! {
    [Trace, attributes(collect)] =>
    /// Derives `Trace`. `#[collect(..)]` needs `require_static` (no-op trace, `'static` bound),
    /// `no_drop` or `unsafe_drop` (unsound if `Drop` touches GC pointers); optional `bound` and
    /// `gc_lifetime = ".."` (for 2+ lifetimes). Fields accept only `require_static`.
    trace_derive
}
