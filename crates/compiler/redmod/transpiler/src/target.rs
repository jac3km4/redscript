use std::fmt::{self, Write};

use redscript_compiler_frontend::{FieldId, Symbols, Type, TypeSchema, ir, predef};

use crate::{Result, error};

pub fn ident(name: &str) -> Result<&str> {
    if !redscript_redmod_ast::is_target_identifier(name) {
        return Err(error(
            format!("invalid or reserved output name `{name}`"),
            None,
        ));
    }
    Ok(name)
}

pub fn path(name: &str) -> Result<&str> {
    name.split('.')
        .try_for_each(|part| ident(part).map(|_| ()))?;
    Ok(name)
}

pub fn typ<'ctx>(typ: &Type<'ctx>, symbols: &Symbols<'ctx>) -> Result<String> {
    typ_planned(typ, symbols, None)
}

/// Plan-aware type spelling. `plan` resolves the unqualified name of a
/// module-scoped type; without one the simple name is emitted unchecked.
pub(crate) fn typ_planned<'ctx>(
    typ: &Type<'ctx>,
    symbols: &Symbols<'ctx>,
    plan: Option<&crate::names::TargetNamePlan>,
) -> Result<String> {
    let Type::Data(app) = typ else {
        return Err(error(
            "cannot emit this type; use a concrete, non-generic type",
            None,
        ));
    };
    let id = app.id();
    let args = app.args();
    let def = symbols
        .get_type(id)
        .ok_or_else(|| error("missing resolved type", None))?;
    if symbols.is_synthetic_type(id) {
        // Synthetic roots have no engine representation, so emit the concrete
        // root the backend materializes them to instead.
        let root = symbols.root_class();
        return match plan {
            Some(plan) => plan.type_name(root),
            None => ident(&root.simple_name()).map(str::to_owned),
        };
    }
    if id.is_fn() {
        return Err(error(
            "function values are not supported; call a named function directly",
            None,
        ));
    }
    if def
        .schema()
        .as_aggregate()
        .is_some_and(|a| a.flags().is_mixed_ref())
    {
        return Err(error(
            "mixedRef types are not supported by the transpiler",
            None,
        ));
    }
    if def
        .schema()
        .as_aggregate()
        .is_some_and(|a| a.flags().is_never_ref_class())
    {
        return Err(error(
            "neverRef classes are not supported by the transpiler",
            None,
        ));
    }
    if id == predef::STATIC_ARRAY {
        if let [size, element] = args {
            let Some(size) = size.upper_bound().and_then(|app| app.id().size_value()) else {
                return Err(error("static array requires a concrete size", None));
            };
            let element = typ_planned(element, symbols, plan)?;
            return Ok(format!("{element}[{size}]"));
        }
        return Err(error("invalid static array type", None));
    }
    if let [inner] = args {
        let inner_text = typ_planned(inner, symbols, plan)?;
        if id == predef::REF {
            let Type::Data(inner) = inner else {
                return Err(error("invalid strong reference", None));
            };
            if !symbols
                .get_type(inner.id())
                .and_then(|d| d.schema().as_aggregate())
                .is_some_and(|a| a.flags().is_heap_reference())
            {
                return Err(error(
                    "ref<T> requires a class type, not a struct or primitive",
                    None,
                ));
            }
            return Ok(inner_text);
        }
        if id == predef::WREF {
            return Ok(format!("wref<{inner_text}>"));
        }
        if id == predef::SCRIPT_REF {
            return Ok(format!("script_ref<{inner_text}>"));
        }
        if id == predef::ARRAY {
            return Ok(format!("array<{inner_text}>"));
        }
    }
    if !args.is_empty() || !def.params().is_empty() {
        return Err(error(
            "custom generic types are not supported; use a concrete type",
            None,
        ));
    }
    if matches!(def.schema(), TypeSchema::Primitive) && id == predef::NOTHING {
        return Err(error("Nothing has no target type", None));
    }
    match plan {
        Some(plan) => plan.type_name(id),
        None => ident(&id.simple_name()).map(str::to_owned),
    }
}

/// Spells an enum variant literal as `Type.Variant`, resolving the type through
/// the import-aware plan when one is available. Without a plan the simple name
/// is emitted unchecked; with one, an unimported or colliding module-scoped enum
/// fails closed instead of emitting an ambiguous name.
pub(crate) fn enum_variant<'ctx>(
    id: FieldId<'ctx>,
    symbols: &Symbols<'ctx>,
    plan: Option<&crate::names::TargetNamePlan>,
) -> Result<String> {
    let (name, _) = symbols
        .get_enum_variant(id)
        .ok_or_else(|| error("missing resolved enum variant", None))?;
    let parent = match plan {
        Some(plan) => plan.type_name(id.parent())?,
        None => ident(&id.parent().simple_name())?.to_owned(),
    };
    Ok(format!("{parent}.{}", ident(name)?))
}

/// Spell a constant that has a direct target literal representation, shared by
/// expression constants and field-default literals. Returns `None` for constants
/// whose spelling differs by context or requires a `Cast<...>`.
pub(crate) fn direct_literal<'ctx>(
    c: &ir::Const<'ctx>,
    symbols: &Symbols<'ctx>,
    plan: Option<&crate::names::TargetNamePlan>,
) -> Option<Result<String>> {
    use ir::Const as C;
    Some(match c {
        C::Str(s) => string(s).map(|s| s.to_string()),
        C::CName(s) => cname(s).map(|s| s.to_string()),
        C::ResRef(s) => resource_path(s).map(|path| format!("R{path}")),
        C::TweakDbId(s) => resource_string(s).map(|id| format!("T{id}")),
        C::EnumVariant(id) => enum_variant(*id, symbols, plan),
        C::Bool(v) => Ok(v.to_string()),
        C::I32(v) if *v != i32::MIN => Ok(v.to_string()),
        C::F32(v) if v.is_finite() => Ok(crate::body::float_literal(*v)),
        _ => return None,
    })
}

/// Spell a REDmod class/struct field-default value.
///
/// Field defaults have a literal-only grammar: casts, arithmetic, and other
/// expression forms are rejected by the target. Only constants with a faithful
/// literal spelling are accepted; every other constant fails closed so callers
/// can direct the author to initialize the field in a constructor or method.
pub(crate) fn field_default_literal<'ctx>(
    c: &ir::Const<'ctx>,
    symbols: &Symbols<'ctx>,
    plan: Option<&crate::names::TargetNamePlan>,
) -> Result<String> {
    use ir::Const as C;
    if let Some(res) = direct_literal(c, symbols, plan) {
        return res;
    }
    match c {
        C::U32(v) => Ok(v.to_string()),
        C::I32(v) => Err(error(
            format!(
                "field default {v} of type Int32 has no target literal spelling; \
                 initialize it in a constructor or method"
            ),
            None,
        )),
        C::F32(_) => Err(error(
            "field default Float literals must be finite; \
             initialize it in a constructor or method",
            None,
        )),
        C::I8(_) | C::I16(_) | C::I64(_) | C::U8(_) | C::U16(_) | C::U64(_) | C::F64(_) => {
            Err(error(
                format!(
                    "field defaults of type {} are not supported; \
                     initialize it in a constructor or method",
                    c.type_id().simple_name()
                ),
                None,
            ))
        }
        _ => unreachable!("direct_literal handled this constant"),
    }
}

/// A concrete failure to spell a literal faithfully in the verified target subset.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LiteralError {
    EmbeddedDelimiter,
    Nul,
    UnverifiedControl,
    UnverifiedResource,
    NormalizedResource,
}

impl fmt::Display for LiteralError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::EmbeddedDelimiter => "cannot emit a quote inside this literal",
            Self::Nul => "cannot emit a NUL character inside a literal",
            Self::UnverifiedControl => "cannot emit this control character inside a literal",
            Self::NormalizedResource => {
                "REDmod normalizes leading or repeated resource path separators"
            }
            Self::UnverifiedResource => {
                "resource and TweakDBID literals cannot contain control characters"
            }
        })
    }
}

impl std::error::Error for LiteralError {}

/// Validated raw contents; formatting cannot encounter a capability error.
#[derive(Debug)]
pub struct StringLiteral<'a> {
    value: &'a str,
    delimiter: char,
}

pub fn string(value: &str) -> Result<StringLiteral<'_>> {
    literal(value, '"', false)
}

pub fn cname(value: &str) -> Result<StringLiteral<'_>> {
    literal(value, '\'', false)
}

pub fn resource_path(value: &str) -> Result<StringLiteral<'_>> {
    if value.starts_with('\\') || value.contains("\\\\") {
        let kind = LiteralError::NormalizedResource;
        let mut diagnostic = error(kind.to_string(), None);
        diagnostic.literal_error = Some(kind);
        return Err(diagnostic);
    }
    resource_string(value)
}

pub fn resource_string(value: &str) -> Result<StringLiteral<'_>> {
    literal(value, '"', true)
}

fn literal(value: &str, delimiter: char, resource: bool) -> Result<StringLiteral<'_>> {
    for c in value.chars() {
        let kind = if c == delimiter {
            Some(LiteralError::EmbeddedDelimiter)
        } else if c == '\0' {
            Some(LiteralError::Nul)
        } else if c.is_control() && c != '\n' {
            Some(LiteralError::UnverifiedControl)
        } else if resource && c.is_control() {
            Some(LiteralError::UnverifiedResource)
        } else {
            None
        };
        if let Some(kind) = kind {
            let mut diagnostic = error(kind.to_string(), None);
            diagnostic.literal_error = Some(kind);
            return Err(diagnostic);
        }
    }
    Ok(StringLiteral { value, delimiter })
}

impl fmt::Display for StringLiteral<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_char(self.delimiter)?;
        f.write_str(self.value)?;
        f.write_char(self.delimiter)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn synthetic_roots_materialize_to_the_engine_root() {
        // `AnyRef` is compiler-internal and has no engine representation, so a
        // stray mention must name the concrete root instead.
        let symbols = Symbols::with_default_types();
        assert!(symbols.is_synthetic_type(predef::ANY_REF));
        let text = typ_planned(&Type::nullary(predef::ANY_REF), &symbols, None).unwrap();
        assert_eq!(text, "IScriptable");
    }

    #[test]
    fn identifiers_preserve_valid_names_and_reject_invalid_or_reserved_names() {
        for name in [
            "_", "_value2", "Run", "value123", "Override", "null", "Name",
        ] {
            assert_eq!(ident(name).unwrap(), name);
        }
        for name in [
            "", "1name", "a-b", "a.b", "a b", "café", "a\n", "class", "NULL", "override", "do",
            "skip",
        ] {
            let error = ident(name).unwrap_err();
            assert_eq!(
                error.message,
                format!("invalid or reserved output name `{name}`")
            );
            assert_eq!(error.span, None);
            assert_eq!(error.declaration, None);
        }
    }

    #[test]
    fn paths_validate_each_identifier() {
        assert_eq!(
            path("Game._value2.Override").unwrap(),
            "Game._value2.Override"
        );
        for (name, invalid) in [
            ("", ""),
            (".Game", ""),
            ("Game.", ""),
            ("Game..Value", ""),
            ("Game.override", "override"),
            ("override.Value", "override"),
            ("Game.a-b", "a-b"),
        ] {
            assert_eq!(
                path(name).unwrap_err().message,
                format!("invalid or reserved output name `{invalid}`")
            );
        }
    }

    #[test]
    fn string_literals_preserve_raw_values() {
        for value in [
            r"assets\widgets",
            r"assets\",
            r"\n\t\u{22}\\",
            "first\n  second",
            "",
            "café",
        ] {
            let text = string(value).unwrap().to_string();
            assert_eq!(text, format!("\"{value}\""));
            let sources = redscript_community_ast::SourceMap::new();
            let file = sources.push_back("literal.script", text.clone());
            let (tokens, errors) = redscript_redmod_parser::lex(&text, file);
            assert!(errors.is_empty());
            assert_eq!(
                tokens.unwrap()[0].0,
                redscript_redmod_parser::Token::Str(value.into())
            );
            assert_eq!(cname(value).unwrap().to_string(), format!("'{value}'"));
        }
        assert_eq!(cname("say\"hello").unwrap().to_string(), "'say\"hello'");
    }

    #[test]
    fn string_literals_reject_unsupported_controls_before_formatting() {
        for (value, kind) in [
            ("\0", LiteralError::Nul),
            ("\r", LiteralError::UnverifiedControl),
            ("\t", LiteralError::UnverifiedControl),
            ("\u{7f}", LiteralError::UnverifiedControl),
            ("prefix\u{85}suffix", LiteralError::UnverifiedControl),
            ("say\"hello", LiteralError::EmbeddedDelimiter),
        ] {
            assert_eq!(string(value).unwrap_err().literal_error, Some(kind));
        }
        assert_eq!(
            cname("can't").unwrap_err().literal_error,
            Some(LiteralError::EmbeddedDelimiter)
        );
        assert_eq!(
            resource_string("first\nsecond").unwrap_err().literal_error,
            Some(LiteralError::UnverifiedResource)
        );
    }

    #[test]
    fn field_default_literals_accept_only_verified_spellings() {
        use ir::Const as C;
        let symbols = Symbols::with_default_types();
        for (value, expected) in [
            (C::Str("assets\\x".into()), "\"assets\\x\""),
            (C::CName("Tag".into()), "'Tag'"),
            (C::ResRef("base\\r".into()), "R\"base\\r\""),
            (C::TweakDbId("Items.X".into()), "T\"Items.X\""),
            (C::Bool(true), "true"),
            (C::I32(0), "0"),
            (C::I32(i32::MAX), "2147483647"),
            (C::I32(-1), "-1"),
            (C::U32(0), "0"),
            (C::U32(u32::MAX), "4294967295"),
            (C::F32(1.5), "1.5"),
            (C::F32(-0.0), "-0.0"),
        ] {
            assert_eq!(
                field_default_literal(&value, &symbols, None).unwrap(),
                expected,
                "{value:?}"
            );
        }
        for (value, needle) in [
            (C::I32(i32::MIN), "Int32"),
            (C::I8(1), "Int8"),
            (C::I16(1), "Int16"),
            (C::I64(1), "Int64"),
            (C::U8(1), "Uint8"),
            (C::U16(1), "Uint16"),
            (C::U64(1), "Uint64"),
            (C::F64(1.0), "Double"),
            (C::F32(f32::INFINITY), "finite"),
        ] {
            let error = field_default_literal(&value, &symbols, None).unwrap_err();
            assert!(
                error.message.contains(needle),
                "{value:?}: {}",
                error.message
            );
        }
    }
}
