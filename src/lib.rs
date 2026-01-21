use proc_macro::TokenStream;
use quote::quote;
use syn::{
    parse_macro_input, Data, DeriveInput, Error, Field, Fields, Ident, Lit, Meta, NestedMeta,
    Result,
};

#[proc_macro_derive(Builder, attributes(builder))]
pub fn derive(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input as DeriveInput);

    match expand_builder(&input) {
        Ok(tokens) => tokens.into(),
        Err(err) => err.to_compile_error().into(),
    }
}

fn expand_builder(input: &DeriveInput) -> Result<proc_macro2::TokenStream> {
    let struct_name = &input.ident;
    let builder_name = Ident::new(&format!("{}Builder", struct_name), struct_name.span());

    let fields = match &input.data {
        Data::Struct(data) => match &data.fields {
            Fields::Named(fields) => &fields.named,
            _ => {
                return Err(Error::new_spanned(
                    input,
                    "Builder can only be derived for structs with named fields",
                ))
            }
        },
        _ => {
            return Err(Error::new_spanned(
                input,
                "Builder can only be derived for structs",
            ))
        }
    };

    let mut builder_fields = Vec::new();
    let mut builder_inits = Vec::new();
    let mut setters = Vec::new();
    let mut build_bindings = Vec::new();
    let mut build_fields = Vec::new();

    for field in fields {
        let ident = field.ident.as_ref().unwrap();
        let ty = &field.ty;

        let each = parse_builder_each(field)?;

        match each {
            Some(each_name) => {
                let inner = vec_inner_type(ty)
                    .ok_or_else(|| Error::new_spanned(ty, "`each` can only be used with Vec<T>"))?;

                builder_fields.push(quote! { #ident: ::std::vec::Vec<#inner> });
                builder_inits.push(quote! { #ident: ::std::vec::Vec::new() });

                setters.push(quote! {
                    pub fn #each_name(&mut self, value: #inner) -> &mut Self {
                        self.#ident.push(value);
                        self
                    }
                });

                if each_name != *ident {
                    setters.push(quote! {
                        pub fn #ident(&mut self, value: ::std::vec::Vec<#inner>) -> &mut Self {
                            self.#ident = value;
                            self
                        }
                    });
                }

                build_bindings.push(quote! { let #ident = ::std::mem::take(&mut self.#ident); });
                build_fields.push(quote! { #ident });
            }

            None => {
                if let Some(inner) = option_inner_type(ty) {
                    builder_fields.push(quote! { #ident: ::std::option::Option<#inner> });
                    builder_inits.push(quote! { #ident: ::std::option::Option::None });

                    setters.push(quote! {
                        pub fn #ident(&mut self, value: #inner) -> &mut Self {
                            self.#ident = ::std::option::Option::Some(value);
                            self
                        }
                    });

                    build_bindings.push(quote! { let #ident = self.#ident.take(); });
                    build_fields.push(quote! { #ident });
                } else {
                    builder_fields.push(quote! { #ident: ::std::option::Option<#ty> });
                    builder_inits.push(quote! { #ident: ::std::option::Option::None });

                    setters.push(quote! {
                        pub fn #ident(&mut self, value: #ty) -> &mut Self {
                            self.#ident = ::std::option::Option::Some(value);
                            self
                        }
                    });

                    let name_str = ident.to_string();
                    build_bindings.push(quote! {
                        let #ident = self.#ident.take().ok_or_else(|| {
                            let msg = ::std::format!("missing field `{}`", #name_str);
                            ::std::boxed::Box::<dyn ::std::error::Error>::from(msg)
                        })?;
                    });

                    build_fields.push(quote! { #ident });
                }
            }
        }
    }

    Ok(quote! {
        pub struct #builder_name {
            #(#builder_fields,)*
        }

        impl #struct_name {
            pub fn builder() -> #builder_name {
                #builder_name {
                    #(#builder_inits,)*
                }
            }
        }

        impl #builder_name {
            #(#setters)*

            pub fn build(
                &mut self
            ) -> ::std::result::Result<
                #struct_name,
                ::std::boxed::Box<dyn ::std::error::Error>
            > {
                #(#build_bindings)*
                ::std::result::Result::Ok(#struct_name {
                    #(#build_fields,)*
                })
            }
        }
    })
}

fn parse_builder_each(field: &Field) -> Result<Option<Ident>> {
    for attr in &field.attrs {
        if !attr.path.is_ident("builder") {
            continue;
        }

        let meta = attr
            .parse_meta()
            .map_err(|_| Error::new_spanned(attr, "expected `builder(each = \"...\")`"))?;

        let meta_list = match &meta {
            Meta::List(list) => list,
            _ => {
                return Err(Error::new_spanned(
                    attr,
                    "expected `builder(each = \"...\")`",
                ))
            }
        };

        if meta_list.nested.len() != 1 {
            return Err(Error::new_spanned(
                meta_list,
                "expected `builder(each = \"...\")`",
            ));
        }

        let nested = meta_list.nested.first().unwrap();
        let nv = match nested {
            NestedMeta::Meta(Meta::NameValue(nv)) => nv,
            _ => {
                return Err(Error::new_spanned(
                    meta_list,
                    "expected `builder(each = \"...\")`",
                ))
            }
        };

        if !nv.path.is_ident("each") {
            return Err(Error::new_spanned(
                meta_list,
                "expected `builder(each = \"...\")`",
            ));
        }

        let lit = match &nv.lit {
            Lit::Str(s) => s,
            _ => {
                return Err(Error::new_spanned(
                    meta_list,
                    "expected `builder(each = \"...\")`",
                ))
            }
        };

        return Ok(Some(Ident::new(&lit.value(), lit.span())));
    }

    Ok(None)
}

fn single_generic_inner_type<'a>(ty: &'a syn::Type, wrapper: &str) -> Option<&'a syn::Type> {
    if let syn::Type::Path(syn::TypePath { qself: None, path }) = ty {
        if path.segments.len() == 1 && path.segments[0].ident == wrapper {
            if let syn::PathArguments::AngleBracketed(args) = &path.segments[0].arguments {
                if let Some(syn::GenericArgument::Type(inner)) = args.args.first() {
                    return Some(inner);
                }
            }
        }
    }
    None
}

fn option_inner_type(ty: &syn::Type) -> Option<&syn::Type> {
    single_generic_inner_type(ty, "Option")
}

fn vec_inner_type(ty: &syn::Type) -> Option<&syn::Type> {
    single_generic_inner_type(ty, "Vec")
}
