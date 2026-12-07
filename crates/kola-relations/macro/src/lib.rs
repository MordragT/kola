//! Derive implementations for the typed storage traits in `kola-relations`.
//!
//! `RelationStorage` delegates relation operations to fields marked
//! `#[relation]`. `Merge` combines the marked columns, and `TryCast` extracts
//! typed node IDs from matching enum variants. Use the re-exports in the parent
//! crate alongside the corresponding traits.

use proc_macro::TokenStream;
use quote::quote;
use syn::{DeriveInput, Type, parse_macro_input};

fn extract_id_inner_type(ty: &Type) -> Option<Type> {
    let Type::Path(type_path) = ty else {
        return None;
    };
    let segment = type_path.path.segments.last()?;
    if segment.ident != "Id" {
        return None;
    }
    let syn::PathArguments::AngleBracketed(args) = &segment.arguments else {
        return None;
    };
    let syn::GenericArgument::Type(inner_ty) = args.args.first()? else {
        return None;
    };
    Some(inner_ty.clone())
}

fn peel_smart_pointers(ty: &Type) -> Type {
    let Type::Path(type_path) = ty else {
        return ty.clone();
    };
    let Some(segment) = type_path.path.segments.last() else {
        return ty.clone();
    };
    if segment.ident == "Arc" || segment.ident == "Rc" || segment.ident == "Ptr" {
        let syn::PathArguments::AngleBracketed(args) = &segment.arguments else {
            return ty.clone();
        };
        let Some(syn::GenericArgument::Type(inner_ty)) = args.args.first() else {
            return ty.clone();
        };
        return peel_smart_pointers(inner_ty);
    }
    ty.clone()
}

enum Container {
    Vec(Type),
    SideVec(Type, Type),
    MaybeVec(Type, Type),
    SideMap(Type, Type),
}

fn classify_container(ty: &Type) -> Option<Container> {
    let Type::Path(type_path) = ty else {
        return None;
    };
    let segment = type_path.path.segments.last()?;
    let syn::PathArguments::AngleBracketed(args) = &segment.arguments else {
        return None;
    };

    if segment.ident == "Vec" {
        let syn::GenericArgument::Type(v) = args.args.first()? else {
            return None;
        };
        Some(Container::Vec(v.clone()))
    } else if segment.ident == "SideVec" {
        let syn::GenericArgument::Type(k) = args.args.first()? else {
            return None;
        };
        let syn::GenericArgument::Type(v) = args.args.get(1)? else {
            return None;
        };
        Some(Container::SideVec(k.clone(), v.clone()))
    } else if segment.ident == "MaybeVec" {
        let syn::GenericArgument::Type(k) = args.args.first()? else {
            return None;
        };
        let syn::GenericArgument::Type(v) = args.args.get(1)? else {
            return None;
        };
        Some(Container::MaybeVec(k.clone(), v.clone()))
    } else if segment.ident == "SideMap" {
        let syn::GenericArgument::Type(k) = args.args.first()? else {
            return None;
        };
        let syn::GenericArgument::Type(v) = args.args.get(1)? else {
            return None;
        };
        Some(Container::SideMap(k.clone(), v.clone()))
    } else {
        None
    }
}

/// Derive `TryCast<T>` for enum variants with a single `Id<T>` field.
/// Use one such variant per target type.
#[proc_macro_derive(TryCast)]
pub fn derive_try_cast(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input as DeriveInput);
    let enum_name = &input.ident;
    let syn::Data::Enum(data_enum) = &input.data else {
        return syn::Error::new_spanned(&input.ident, "TryCast can only be derived for enums")
            .to_compile_error()
            .into();
    };

    derive_try_cast_for_enum(enum_name, data_enum)
}

fn derive_try_cast_for_enum(enum_name: &syn::Ident, data_enum: &syn::DataEnum) -> TokenStream {
    let mut impls = Vec::new();
    for variant in &data_enum.variants {
        let variant_name = &variant.ident;
        let syn::Fields::Unnamed(fields) = &variant.fields else {
            continue;
        };
        if fields.unnamed.len() != 1 {
            continue;
        }
        let field = &fields.unnamed[0];
        if let Some(target_type) = extract_id_inner_type(&field.ty) {
            let impl_block = quote! {
                impl kola_relations::TryCast<#target_type> for #enum_name {
                    #[inline]
                    fn try_cast(&self) -> Option<kola_relations::Id<#target_type>> {
                        match self {
                            #enum_name::#variant_name(id) => Some(*id),
                            _ => None,
                        }
                    }
                }
            };
            impls.push(impl_block);
        }
    }

    let expanded = quote! {
        #(#impls)*
    };
    expanded.into()
}

/// Delegate a struct's relation operations to fields marked `#[relation]`.
/// Recognizes `Vec`, `SideVec`, `MaybeVec`, and `SideMap` storage.
#[proc_macro_derive(RelationStorage, attributes(relation))]
pub fn derive_relation_storage(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input as DeriveInput);
    let struct_name = &input.ident;
    let syn::Data::Struct(data_struct) = &input.data else {
        return syn::Error::new_spanned(
            &input.ident,
            "RelationStorage can only be derived for structs",
        )
        .to_compile_error()
        .into();
    };

    let mut impls = Vec::new();
    for field in &data_struct.fields {
        let Some(field_name) = &field.ident else {
            continue;
        };

        let mut has_relation = false;
        for attr in &field.attrs {
            if attr.path().is_ident("relation") {
                has_relation = true;
                break;
            }
        }
        if !has_relation {
            continue;
        }

        let field_type = &field.ty;
        let peeled_type = peel_smart_pointers(field_type);
        let Some(container) = classify_container(&peeled_type) else {
            continue;
        };

        match container {
            Container::Vec(v) => {
                let impl_block = quote! {
                    impl kola_relations::RelationIds<#v> for #struct_name {
                        type Ids<'a> = <#field_type as kola_relations::RelationIds<#v>>::Ids<'a> where Self: 'a;

                        #[inline]
                        fn ids(&self) -> Self::Ids<'_> {
                            kola_relations::RelationIds::<#v>::ids(&self.#field_name)
                        }
                    }

                    impl kola_relations::PartialRelation<#v, #v> for #struct_name {
                        #[inline]
                        fn get_opt(&self, id: kola_relations::Id<#v>) -> Option<&#v> {
                            kola_relations::PartialRelation::<#v, #v>::get_opt(&self.#field_name, id)
                        }
                    }

                    impl kola_relations::TotalRelation<#v, #v> for #struct_name {
                        #[inline]
                        fn get(&self, id: kola_relations::Id<#v>) -> &#v {
                            kola_relations::TotalRelation::<#v, #v>::get(&self.#field_name, id)
                        }

                        type Rows<'a> = <#field_type as kola_relations::TotalRelation<#v, #v>>::Rows<'a> where Self: 'a;

                        #[inline]
                        fn rows(&self) -> Self::Rows<'_> {
                            kola_relations::TotalRelation::<#v, #v>::rows(&self.#field_name)
                        }
                    }

                    impl kola_relations::TotalRelationMut<#v, #v> for #struct_name {
                        #[inline]
                        fn get_mut(&mut self, id: kola_relations::Id<#v>) -> &mut #v {
                            kola_relations::TotalRelationMut::<#v, #v>::get_mut(&mut self.#field_name, id)
                        }

                        type RowsMut<'a> = <#field_type as kola_relations::TotalRelationMut<#v, #v>>::RowsMut<'a> where Self: 'a;

                        #[inline]
                        fn rows_mut(&mut self) -> Self::RowsMut<'_> {
                            kola_relations::TotalRelationMut::<#v, #v>::rows_mut(&mut self.#field_name)
                        }
                    }

                    impl kola_relations::Allocate<#v> for #struct_name {
                        type Key = <#field_type as kola_relations::Allocate<#v>>::Key;

                        #[inline]
                        fn alloc(&mut self, value: #v) -> kola_relations::Id<Self::Key> {
                            kola_relations::Allocate::<#v>::alloc(&mut self.#field_name, value)
                        }
                    }
                };
                impls.push(impl_block);
            }
            Container::SideVec(k, v) => {
                let impl_block = quote! {
                    impl kola_relations::RelationIds<#k> for #struct_name {
                        type Ids<'a> = <#field_type as kola_relations::RelationIds<#k>>::Ids<'a> where Self: 'a;

                        #[inline]
                        fn ids(&self) -> Self::Ids<'_> {
                            kola_relations::RelationIds::<#k>::ids(&self.#field_name)
                        }
                    }

                    impl kola_relations::PartialRelation<#k, #v> for #struct_name {
                        #[inline]
                        fn get_opt(&self, id: kola_relations::Id<#k>) -> Option<&#v> {
                            kola_relations::PartialRelation::<#k, #v>::get_opt(&self.#field_name, id)
                        }
                    }

                    impl kola_relations::PartialRelationMut<#k, #v> for #struct_name {
                        #[inline]
                        fn get_mut(&mut self, id: kola_relations::Id<#k>) -> Option<&mut #v> {
                            kola_relations::PartialRelationMut::<#k, #v>::get_mut(&mut self.#field_name, id)
                        }
                    }

                    impl kola_relations::TotalRelation<#k, #v> for #struct_name {
                        #[inline]
                        fn get(&self, id: kola_relations::Id<#k>) -> &#v {
                            kola_relations::TotalRelation::<#k, #v>::get(&self.#field_name, id)
                        }

                        type Rows<'a> = <#field_type as kola_relations::TotalRelation<#k, #v>>::Rows<'a> where Self: 'a;

                        #[inline]
                        fn rows(&self) -> Self::Rows<'_> {
                            kola_relations::TotalRelation::<#k, #v>::rows(&self.#field_name)
                        }
                    }

                    impl kola_relations::TotalRelationMut<#k, #v> for #struct_name {
                        #[inline]
                        fn get_mut(&mut self, id: kola_relations::Id<#k>) -> &mut #v {
                            kola_relations::TotalRelationMut::<#k, #v>::get_mut(&mut self.#field_name, id)
                        }

                        type RowsMut<'a> = <#field_type as kola_relations::TotalRelationMut<#k, #v>>::RowsMut<'a> where Self: 'a;

                        #[inline]
                        fn rows_mut(&mut self) -> Self::RowsMut<'_> {
                            kola_relations::TotalRelationMut::<#k, #v>::rows_mut(&mut self.#field_name)
                        }
                    }
                };
                impls.push(impl_block);
            }
            Container::MaybeVec(k, v) => {
                let impl_block = quote! {
                    impl kola_relations::RelationIds<#k> for #struct_name {
                        type Ids<'a> = <#field_type as kola_relations::RelationIds<#k>>::Ids<'a> where Self: 'a;

                        #[inline]
                        fn ids(&self) -> Self::Ids<'_> {
                            kola_relations::RelationIds::<#k>::ids(&self.#field_name)
                        }
                    }

                    impl kola_relations::PartialRelation<#k, #v> for #struct_name {
                        #[inline]
                        fn get_opt(&self, id: kola_relations::Id<#k>) -> Option<&#v> {
                            kola_relations::PartialRelation::<#k, #v>::get_opt(&self.#field_name, id)
                        }
                    }

                    impl kola_relations::PartialRelationMut<#k, #v> for #struct_name {
                        #[inline]
                        fn get_mut(&mut self, id: kola_relations::Id<#k>) -> Option<&mut #v> {
                            kola_relations::PartialRelationMut::<#k, #v>::get_mut(&mut self.#field_name, id)
                        }
                    }

                    impl kola_relations::PartialRelationSet<#k, #v> for #struct_name {
                        #[inline]
                        fn set(&mut self, id: kola_relations::Id<#k>, value: #v) {
                            kola_relations::PartialRelationSet::<#k, #v>::set(&mut self.#field_name, id, value)
                        }
                    }

                    impl kola_relations::TotalRelation<#k, #v> for #struct_name {
                        #[inline]
                        fn get(&self, id: kola_relations::Id<#k>) -> &#v {
                            kola_relations::TotalRelation::<#k, #v>::get(&self.#field_name, id)
                        }

                        type Rows<'a> = <#field_type as kola_relations::TotalRelation<#k, #v>>::Rows<'a> where Self: 'a;

                        #[inline]
                        fn rows(&self) -> Self::Rows<'_> {
                            kola_relations::TotalRelation::<#k, #v>::rows(&self.#field_name)
                        }
                    }

                    impl kola_relations::TotalRelationMut<#k, #v> for #struct_name {
                        #[inline]
                        fn get_mut(&mut self, id: kola_relations::Id<#k>) -> &mut #v {
                            kola_relations::TotalRelationMut::<#k, #v>::get_mut(&mut self.#field_name, id)
                        }

                        type RowsMut<'a> = <#field_type as kola_relations::TotalRelationMut<#k, #v>>::RowsMut<'a> where Self: 'a;

                        #[inline]
                        fn rows_mut(&mut self) -> Self::RowsMut<'_> {
                            kola_relations::TotalRelationMut::<#k, #v>::rows_mut(&mut self.#field_name)
                        }
                    }
                };
                impls.push(impl_block);
            }
            Container::SideMap(k, v) => {
                let impl_block = quote! {
                    impl kola_relations::RelationIds<#k> for #struct_name {
                        type Ids<'a> = <#field_type as kola_relations::RelationIds<#k>>::Ids<'a> where Self: 'a;

                        #[inline]
                        fn ids(&self) -> Self::Ids<'_> {
                            kola_relations::RelationIds::<#k>::ids(&self.#field_name)
                        }
                    }

                    impl kola_relations::PartialRelation<#k, #v> for #struct_name {
                        #[inline]
                        fn get_opt(&self, id: kola_relations::Id<#k>) -> Option<&#v> {
                            kola_relations::PartialRelation::<#k, #v>::get_opt(&self.#field_name, id)
                        }
                    }

                    impl kola_relations::PartialRelationMut<#k, #v> for #struct_name {
                        #[inline]
                        fn get_mut(&mut self, id: kola_relations::Id<#k>) -> Option<&mut #v> {
                            kola_relations::PartialRelationMut::<#k, #v>::get_mut(&mut self.#field_name, id)
                        }
                    }

                    impl kola_relations::PartialRelationSet<#k, #v> for #struct_name {
                        #[inline]
                        fn set(&mut self, id: kola_relations::Id<#k>, value: #v) {
                            kola_relations::PartialRelationSet::<#k, #v>::set(&mut self.#field_name, id, value)
                        }
                    }
                };
                impls.push(impl_block);
            }
        }
    }

    let expanded = quote! {
        #(#impls)*
    };
    expanded.into()
}

/// Generate a `kola_relations::Merge` impl that merges every `#[relation]`
/// column.
///
/// Every marked field must implement `Merge`, which the relation containers
/// (`MaybeVec`, `SideMap`) do.
#[proc_macro_derive(Merge, attributes(relation))]
pub fn derive_merge(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input as DeriveInput);
    let name = &input.ident;

    let syn::Data::Struct(data) = &input.data else {
        return syn::Error::new_spanned(&input.ident, "Merge can only be derived for structs")
            .to_compile_error()
            .into();
    };

    let accessors = data
        .fields
        .iter()
        .enumerate()
        .filter(|(_, field)| {
            field
                .attrs
                .iter()
                .any(|attr| attr.path().is_ident("relation"))
        })
        .map(|(index, field)| match &field.ident {
            Some(ident) => quote! { #ident },
            None => {
                let index = syn::Index::from(index);
                quote! { #index }
            }
        })
        .collect::<Vec<_>>();

    let (impl_generics, ty_generics, where_clause) = input.generics.split_for_impl();

    let expanded = quote! {
        impl #impl_generics kola_relations::Merge for #name #ty_generics #where_clause {
            fn merge(&mut self, other: Self) {
                #( self.#accessors.merge(other.#accessors); )*
            }
        }
    };

    expanded.into()
}
