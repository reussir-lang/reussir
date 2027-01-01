//! Derive structural traversal for the types in `reussir_core::ir`.

use proc_macro2::TokenStream;
use quote::{format_ident, quote, quote_spanned};
use syn::{Attribute, Ident, Result, spanned::Spanned};
use synstructure::{BindStyle, Structure, decl_derive};

decl_derive!([IrVisitable, attributes(visit)] => derive_visit);
decl_derive!([IrFoldable, attributes(visit)] => derive_fold);

fn attribute(attrs: &[Attribute]) -> Result<Option<Ident>> {
    let mut attrs = attrs.iter().filter(|a| a.path().is_ident("visit"));
    let value = attrs.next().map(Attribute::parse_args).transpose()?;
    if let Some(attr) = attrs.next() {
        return Err(syn::Error::new_spanned(attr, "duplicate visit attribute"));
    }
    Ok(value)
}

fn prepare(s: &mut Structure<'_>) -> Result<Option<Ident>> {
    let ast = s.ast();
    for param in &ast.generics.params {
        if !matches!(param, syn::GenericParam::Lifetime(l) if l.lifetime.ident == "tcx" && l.bounds.is_empty())
        {
            return Err(syn::Error::new_spanned(
                param,
                "IR derives accept only the lifetime parameter `'tcx`",
            ));
        }
    }
    let is_enum = matches!(ast.data, syn::Data::Enum(_));
    s.bind_with(|_| BindStyle::Move);
    for variant in s.variants() {
        if is_enum
            && let Some(attr) = variant
                .ast()
                .attrs
                .iter()
                .find(|a| a.path().is_ident("visit"))
        {
            return Err(syn::Error::new_spanned(
                attr,
                "enum variants cannot have a #[visit] attribute",
            ));
        }
        for binding in variant.bindings() {
            if let Some(attr) = attribute(&binding.ast().attrs)?
                && attr != "skip"
            {
                return Err(syn::Error::new_spanned(attr, "expected #[visit(skip)]"));
            }
        }
    }
    attribute(&s.ast().attrs)
}

fn skipped(field: &syn::Field) -> bool {
    field.attrs.iter().any(|a| a.path().is_ident("visit"))
}

fn derive_visit(mut s: Structure<'_>) -> Result<TokenStream> {
    let dispatch = prepare(&mut s)?.map(|name| {
        let hook = format_ident!("visit_{}", name);
        quote! {
            fn visit_with<V: ::reussir_core::ir::IrVisitor<'ir, 'tcx>>(
                &'ir self, visitor: &mut V,
            ) -> ::core::ops::ControlFlow<V::Break> {
                visitor.#hook(self)
            }
        }
    });
    let arms = s.filter(|b| !skipped(b.ast())).each(
        |b| quote_spanned!(b.ast().ty.span()=> ::reussir_core::ir::IrVisitable::visit_with(#b, visitor)?;),
    );
    let name = &s.ast().ident;
    let (_, args, clause) = s.ast().generics.split_for_impl();
    Ok(quote! {
        impl<'ir, 'tcx: 'ir> ::reussir_core::ir::IrVisitable<'ir, 'tcx> for #name #args #clause {
            #dispatch
            fn super_visit_with<V: ::reussir_core::ir::IrVisitor<'ir, 'tcx>>(
                &'ir self, visitor: &mut V,
            ) -> ::core::ops::ControlFlow<V::Break> {
                match self { #arms }
                ::core::ops::ControlFlow::Continue(())
            }
        }
    })
}

fn derive_fold(mut s: Structure<'_>) -> Result<TokenStream> {
    let dispatch = prepare(&mut s)?.map(|name| {
        let hook = format_ident!("fold_{}", name);
        quote! {
            fn fold_with<F: ::reussir_core::ir::IrFolder<'tcx>>(self, folder: &mut F) -> Self {
                folder.#hook(self)
            }
        }
    });
    let arms = s.each_variant(|variant| {
        variant.construct(|field, index| {
            let binding = &variant.bindings()[index];
            if skipped(field) {
                quote!(#binding)
            } else {
                quote_spanned!(field.ty.span()=> ::reussir_core::ir::IrFoldable::fold_with(#binding, folder))
            }
        })
    });
    let name = &s.ast().ident;
    let (_, args, clause) = s.ast().generics.split_for_impl();
    Ok(quote! {
        impl<'tcx> ::reussir_core::ir::IrFoldable<'tcx> for #name #args #clause {
            #dispatch
            fn super_fold_with<F: ::reussir_core::ir::IrFolder<'tcx>>(self, folder: &mut F) -> Self {
                match self { #arms }
            }
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use syn::{DeriveInput, parse_quote};

    fn rejects(input: DeriveInput, expected: &str) {
        for derive in [derive_visit, derive_fold] {
            let error = derive(Structure::new(&input)).unwrap_err();
            assert!(error.to_string().contains(expected), "{error}");
        }
    }

    #[test]
    fn rejects_variant_attribute() {
        rejects(
            parse_quote! {
                enum Node<'tcx> { #[visit(skip)] Hidden(Ty<'tcx>) }
            },
            "enum variant",
        );
    }

    #[test]
    fn rejects_unsupported_generic_parameters() {
        for input in [
            parse_quote!(
                struct Node<'tcx, 'extra>(&'extra Ty<'tcx>);
            ),
            parse_quote!(
                struct Node<T>(T);
            ),
            parse_quote!(
                struct Node<const N: usize>;
            ),
        ] {
            rejects(input, "only the lifetime parameter `'tcx`");
        }
    }
}
