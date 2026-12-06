use crate::AnnotationUsage;

pub mod annotation {
    pub const IF: &str = "if";
    pub const WRAP_METHOD: &str = "wrapMethod";
    pub const REPLACE_METHOD: &str = "replaceMethod";
    pub const ADD_METHOD: &str = "addMethod";
    pub const ADD_FIELD: &str = "addField";
    pub const INTRINSIC: &str = "intrinsic";
    pub const ACCEPT_STATIC_ARRAYS: &str = "acceptStaticArrays";
    pub const NEVER_REF: &str = "neverRef";
    pub const MIXED_REF: &str = "mixedRef";
    pub const NAME_IMPLEMENTATION: &str = "nameImplementation";
    pub const RUNTIME_PROPERTY: &str = "runtimeProperty";
    pub const HINT: &str = "hint";
    pub const PROFILE: &str = "profile";
    pub const DERIVE_NEW: &str = "deriveNew";
    pub const PRIVATE_CONSTRUCTOR: &str = "privateConstructor";
}

impl<'a> TryFrom<&'a str> for AnnotationUsage {
    type Error = &'a str;

    /// Maps an annotation's source spelling to its usage hint.
    ///
    /// Kept next to the name constants so a renamed annotation cannot drift
    /// from the diagnostics that mention it.
    fn try_from(name: &'a str) -> Result<Self, Self::Error> {
        Ok(match name {
            annotation::IF => Self::If,
            annotation::WRAP_METHOD => Self::WrapMethod,
            annotation::REPLACE_METHOD => Self::ReplaceMethod,
            annotation::ADD_METHOD => Self::AddMethod,
            annotation::ADD_FIELD => Self::AddField,
            annotation::INTRINSIC => Self::Intrinsic,
            annotation::ACCEPT_STATIC_ARRAYS => Self::AcceptStaticArrays,
            annotation::NEVER_REF => Self::NeverRef,
            annotation::MIXED_REF => Self::MixedRef,
            annotation::NAME_IMPLEMENTATION => Self::NameImplementation,
            annotation::RUNTIME_PROPERTY => Self::RuntimeProperty,
            annotation::HINT => Self::Hint,
            annotation::PROFILE => Self::Profile,
            annotation::DERIVE_NEW => Self::DeriveNew,
            annotation::PRIVATE_CONSTRUCTOR => Self::PrivateConstructor,
            _ => return Err(name),
        })
    }
}

pub mod ident {
    pub const CAST: &str = "Cast";
    pub const THIS: &str = "this";
    pub const WRAPPED_METHOD: &str = "wrappedMethod";
    pub const NEW_METHOD: &str = "New";
}

#[cfg(test)]
mod tests {
    use super::annotation;
    use crate::AnnotationUsage;

    #[test]
    fn every_annotation_name_maps_to_a_usage() {
        for name in [
            annotation::IF,
            annotation::WRAP_METHOD,
            annotation::REPLACE_METHOD,
            annotation::ADD_METHOD,
            annotation::ADD_FIELD,
            annotation::INTRINSIC,
            annotation::ACCEPT_STATIC_ARRAYS,
            annotation::NEVER_REF,
            annotation::MIXED_REF,
            annotation::NAME_IMPLEMENTATION,
            annotation::RUNTIME_PROPERTY,
            annotation::HINT,
            annotation::PROFILE,
            annotation::DERIVE_NEW,
            annotation::PRIVATE_CONSTRUCTOR,
        ] {
            assert!(AnnotationUsage::try_from(name).is_ok(), "{name}");
        }
        assert!(AnnotationUsage::try_from("unknown").is_err());
    }
}
