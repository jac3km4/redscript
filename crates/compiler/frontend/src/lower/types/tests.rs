use super::{InferredType as Type, *};
use crate::symbols::{Aggregate, TypeDef, TypeSchema};
use crate::types::TypeInterner;

fn hierarchy(interner: &TypeInterner) -> Symbols<'_> {
    hierarchy_with(interner, false)
}

fn rooted_hierarchy(interner: &TypeInterner) -> Symbols<'_> {
    hierarchy_with(interner, true)
}

fn invariant_cell<'ctx>(arg: PolyType<'ctx>) -> PolyType<'ctx> {
    Type::app(predef::ARRAY, [arg]).into_poly()
}

fn assert_invariant_cell_pair<'ctx>(
    lhs: PolyType<'ctx>,
    rhs: PolyType<'ctx>,
    expected: bool,
    symbols: &Symbols<'ctx>,
) {
    let lhs_key = match &lhs {
        PolyType::Var(var) => Some(var.key()),
        PolyType::Mono(_) => None,
    };
    let lhs_lower = match &lhs {
        PolyType::Var(var) => Some(var.lower()),
        PolyType::Mono(_) => None,
    };
    let lhs_upper = match &lhs {
        PolyType::Var(var) => Some(var.upper()),
        PolyType::Mono(_) => None,
    };
    let lhs_cell = invariant_cell(lhs.clone());
    let rhs_cell = invariant_cell(rhs.clone());
    assert_eq!(
        lhs_cell.is_invariant_compatible(&rhs_cell, symbols),
        expected,
        "{lhs} vs {rhs}"
    );
    assert_eq!(
        lhs_cell.is_subtype_compatible_poly(&rhs_cell, Variance::Covariant, symbols),
        expected,
        "{lhs} vs {rhs}"
    );
    if let PolyType::Var(var) = &lhs {
        assert_eq!(Some(var.key()), lhs_key);
        assert_eq!(Some(var.lower()), lhs_lower);
        assert_eq!(Some(var.upper()), lhs_upper);
    }
}

fn hierarchy_with(interner: &TypeInterner, rooted: bool) -> Symbols<'_> {
    let mut symbols = Symbols::with_default_types();
    for (name, base) in [
        ("Base", None),
        ("Middle", Some("Base")),
        ("Leaf", Some("Middle")),
    ] {
        let mut aggregate = Aggregate::default();
        if name == "Base" && rooted {
            aggregate.set_base(Some(TypeApp::nullary(predef::ISCRIPTABLE)));
        } else {
            aggregate.set_base(base.map(|name| TypeApp::nullary(interner.intern(name))));
        }
        symbols.add_type(
            interner.intern(name),
            TypeDef::new([], TypeSchema::Aggregate(aggregate.into()), []),
        );
    }
    symbols
}

#[test]
fn applicability_respects_directional_and_partial_bounds_without_selecting() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let types =
        ["Leaf", "Middle", "Base"].map(|name| crate::types::Type::nullary(interner.intern(name)));
    for (lower, upper) in [
        (Some(0), Some(0)),
        (Some(1), Some(1)),
        (Some(0), Some(2)),
        (Some(0), None),
        (None, Some(1)),
        (None, None),
    ] {
        let lower_type = lower.map_or(InferredType::Nothing, |i| (&types[i]).into());
        let upper_type = upper.map(|i| (&types[i]).into());
        let inferred = PolyType::with_bounds(lower_type.clone(), upper_type.clone());
        for (i, candidate) in types.iter().enumerate() {
            for variance in [
                Variance::Covariant,
                Variance::Contravariant,
                Variance::Invariant,
            ] {
                let above_lower = lower.is_none_or(|lower| lower <= i);
                let below_upper = upper.is_none_or(|upper| i <= upper);
                let expected = match variance {
                    Variance::Covariant => above_lower,
                    Variance::Contravariant => below_upper,
                    Variance::Invariant => above_lower && below_upper,
                };
                assert_eq!(
                    inferred.is_subtype_compatible(candidate, variance, &symbols),
                    expected,
                    "{lower:?}..{upper:?}, {candidate}, {variance:?}"
                );
            }
        }
        let PolyType::Var(var) = &inferred else {
            unreachable!()
        };
        assert_eq!(var.lower(), lower_type);
        assert_eq!(var.upper(), upper_type);
        // Eligibility must not select an endpoint or add speculative bounds.
        inferred
            .constrain_invariant(
                &PolyType::from_type(&types[lower.unwrap_or(upper.unwrap_or(2))]),
                &symbols,
            )
            .unwrap();
    }
}

#[test]
fn applicability_composes_nested_variance_and_preserves_unknowns() {
    let interner = TypeInterner::default();
    let mut symbols = hierarchy(&interner);
    let leaf = crate::types::Type::nullary(interner.intern("Leaf"));
    let base = crate::types::Type::nullary(interner.intern("Base"));
    let fixed = PolyType::with_bounds((&leaf).into(), Some((&leaf).into()));
    for variance in [
        Variance::Covariant,
        Variance::Contravariant,
        Variance::Invariant,
    ] {
        let id = interner.intern(match variance {
            Variance::Covariant => "Producer",
            Variance::Contravariant => "Consumer",
            Variance::Invariant => "Cell",
        });
        symbols.add_type(
            id,
            TypeDef::new(
                [Shared::new(TypeParamVar::new("T", variance, None, None))],
                TypeSchema::Aggregate(Aggregate::default().into()),
                [],
            ),
        );
        let inferred = Type::app(id, [fixed.clone()]).into_poly();
        assert_eq!(
            inferred.is_subtype_compatible(
                &crate::types::Type::app(id, [base.clone()]),
                Variance::Covariant,
                &symbols,
            ),
            variance == Variance::Covariant
        );
        assert!(inferred.is_subtype_compatible(
            &crate::types::Type::app(id, [leaf.clone()]),
            Variance::Covariant,
            &symbols,
        ));
    }
    for unknown in [PolyType::fresh(), InferredType::Nothing.into_poly()] {
        for variance in [
            Variance::Covariant,
            Variance::Contravariant,
            Variance::Invariant,
        ] {
            assert!(unknown.is_subtype_compatible(&base, variance, &symbols));
            assert!(unknown.is_subtype_compatible(&leaf, variance, &symbols));
        }
    }
}

#[test]
fn applicability_checks_partial_bounds_against_disjoint_types_without_mutating() {
    let interner = TypeInterner::default();
    let mut symbols = hierarchy(&interner);
    let other_id = interner.intern("Other");
    symbols.add_type(
        other_id,
        TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []),
    );
    let base = crate::types::Type::nullary(interner.intern("Base"));
    let leaf = crate::types::Type::nullary(interner.intern("Leaf"));
    let other = crate::types::Type::nullary(other_id);

    let covariant = PolyType::with_bounds(Type::Nothing, Some((&base).into()));
    assert!(covariant.is_subtype_compatible(&leaf, Variance::Covariant, &symbols));
    assert!(!covariant.is_subtype_compatible(&other, Variance::Covariant, &symbols));

    let contravariant = PolyType::with_bounds((&base).into(), None);
    assert!(contravariant.is_subtype_compatible(&leaf, Variance::Contravariant, &symbols));
    assert!(!contravariant.is_subtype_compatible(&other, Variance::Contravariant, &symbols));

    let invariant = PolyType::with_bounds(Type::Nothing, Some((&base).into()));
    assert!(invariant.is_subtype_compatible(&base, Variance::Invariant, &symbols));
    assert!(!invariant.is_subtype_compatible(&other, Variance::Invariant, &symbols));

    for (inferred, lower, upper) in [
        (covariant, Type::Nothing, Some(InferredType::from(&base))),
        (contravariant, InferredType::from(&base), None),
        (invariant, Type::Nothing, Some(InferredType::from(&base))),
    ] {
        let PolyType::Var(var) = inferred else {
            unreachable!()
        };
        assert_eq!(var.lower(), lower);
        assert_eq!(var.upper(), upper);
    }
}

#[test]
fn applicability_checks_nested_generic_bounds_without_mutating() {
    let interner = TypeInterner::default();
    let mut symbols = hierarchy(&interner);
    let other_id = interner.intern("Other");
    symbols.add_type(
        other_id,
        TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []),
    );
    let base_id = interner.intern("Base");
    let leaf_id = interner.intern("Leaf");
    let mut generic = |name: &'static str, variance: Variance| {
        let id = interner.intern(name);
        symbols.add_type(
            id,
            TypeDef::new(
                [Shared::new(TypeParamVar::new("T", variance, None, None))],
                TypeSchema::Aggregate(Aggregate::default().into()),
                [],
            ),
        );
        id
    };
    let producer = generic("Producer", Variance::Covariant);
    let consumer = generic("Consumer", Variance::Contravariant);
    let cell = generic("Cell", Variance::Invariant);

    let upper = Type::app(producer, [PolyType::nullary(base_id)]);
    let inferred = PolyType::with_bounds(Type::Nothing, Some(upper));
    let related = crate::types::Type::app(producer, [crate::types::Type::nullary(leaf_id)]);
    let disjoint = crate::types::Type::app(producer, [crate::types::Type::nullary(other_id)]);
    assert!(inferred.is_subtype_compatible(&related, Variance::Covariant, &symbols));
    assert!(!inferred.is_subtype_compatible(&disjoint, Variance::Covariant, &symbols));

    let upper = Type::app(cell, [PolyType::nullary(base_id)]);
    let inferred = PolyType::with_bounds(Type::Nothing, Some(upper));
    let equal = crate::types::Type::app(cell, [crate::types::Type::nullary(base_id)]);
    let narrowed = crate::types::Type::app(cell, [crate::types::Type::nullary(leaf_id)]);
    assert!(inferred.is_subtype_compatible(&equal, Variance::Covariant, &symbols));
    assert!(!inferred.is_subtype_compatible(&narrowed, Variance::Covariant, &symbols));

    let lower = Type::app(consumer, [PolyType::nullary(base_id)]);
    let inferred = PolyType::with_bounds(lower, None);
    let related = crate::types::Type::app(consumer, [crate::types::Type::nullary(leaf_id)]);
    let disjoint = crate::types::Type::app(consumer, [crate::types::Type::nullary(other_id)]);
    assert!(inferred.is_subtype_compatible(&related, Variance::Contravariant, &symbols));
    assert!(!inferred.is_subtype_compatible(&disjoint, Variance::Contravariant, &symbols));

    for (inferred, lower, upper) in [
        (
            PolyType::with_bounds(
                Type::Nothing,
                Some(Type::app(producer, [PolyType::nullary(base_id)])),
            ),
            Type::Nothing,
            Some(Type::app(producer, [PolyType::nullary(base_id)])),
        ),
        (
            PolyType::with_bounds(
                Type::Nothing,
                Some(Type::app(cell, [PolyType::nullary(base_id)])),
            ),
            Type::Nothing,
            Some(Type::app(cell, [PolyType::nullary(base_id)])),
        ),
        (
            PolyType::with_bounds(Type::app(consumer, [PolyType::nullary(base_id)]), None),
            Type::app(consumer, [PolyType::nullary(base_id)]),
            None,
        ),
    ] {
        let PolyType::Var(var) = inferred else {
            unreachable!()
        };
        assert_eq!(var.lower(), lower);
        assert_eq!(var.upper(), upper);
    }
}

#[test]
fn invariant_constraints_reject_later_widening_and_narrowing() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let middle = PolyType::nullary(interner.intern("Middle"));
    fn wrap<'ctx>(mut typ: PolyType<'ctx>, depth: usize) -> PolyType<'ctx> {
        for _ in 0..depth {
            typ = Type::app(predef::ARRAY, [typ]).into_poly();
        }
        typ
    }
    for depth in [0, 2] {
        let concrete = wrap(middle.clone(), depth);
        for mono_first in [true, false] {
            for (name, widen) in [("Base", true), ("Leaf", false)] {
                let var = PolyType::fresh();
                let inferred = wrap(var.clone(), depth);
                let (lhs, rhs) = if mono_first {
                    (&concrete, &inferred)
                } else {
                    (&inferred, &concrete)
                };
                if depth == 0 {
                    lhs.constrain_invariant(rhs, &symbols).unwrap();
                } else {
                    lhs.constrain_base(rhs, &symbols).unwrap();
                }
                let incompatible = PolyType::nullary(interner.intern(name));
                let result = if widen {
                    incompatible.constrain::<ClassSupertype>(&var, &symbols)
                } else {
                    var.constrain::<ClassSupertype>(&incompatible, &symbols)
                };
                assert!(
                    result.is_err(),
                    "depth={depth}, mono_first={mono_first}, {name}"
                );
            }
        }
    }
}

#[test]
fn invariant_mixed_constraints_accept_compatible_bounds() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let base = PolyType::nullary(interner.intern("Base"));
    let middle = PolyType::nullary(interner.intern("Middle"));
    let leaf = PolyType::nullary(interner.intern("Leaf"));

    for mono_first in [true, false] {
        let var = PolyType::fresh();
        leaf.constrain::<ClassSupertype>(&var, &symbols).unwrap();
        var.constrain::<ClassSupertype>(&base, &symbols).unwrap();
        let (lhs, rhs) = if mono_first {
            (&middle, &var)
        } else {
            (&var, &middle)
        };
        lhs.constrain_invariant(rhs, &symbols).unwrap();

        middle.constrain::<ClassSupertype>(&var, &symbols).unwrap();
        var.constrain::<ClassSupertype>(&middle, &symbols).unwrap();
        leaf.constrain::<ClassSupertype>(&var, &symbols).unwrap();
        var.constrain::<ClassSupertype>(&base, &symbols).unwrap();
        rhs.constrain_invariant(lhs, &symbols).unwrap();
    }
}

#[test]
fn rigid_bounds_follow_lower_bounds_without_equating_upper_bounds() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let base = Type::nullary(interner.intern("Base"));
    let leaf = PolyType::nullary(interner.intern("Leaf"));
    let with_lower = Type::Ctx(Shared::new(TypeParamVar::new(
        "T",
        Variance::Invariant,
        Some(base.clone()),
        None,
    )))
    .into_poly();
    assert!(leaf.satisfies_bound(&with_lower, &symbols));

    let first = Type::Ctx(Shared::new(TypeParamVar::new(
        "T",
        Variance::Invariant,
        None,
        Some(base.clone()),
    )))
    .into_poly();
    let second = Type::Ctx(Shared::new(TypeParamVar::new(
        "U",
        Variance::Invariant,
        None,
        Some(base),
    )))
    .into_poly();
    assert!(!first.satisfies_bound(&second, &symbols));
    assert!(!second.satisfies_bound(&first, &symbols));
}

#[test]
fn rejected_constraints_clear_guards_and_remove_new_edges() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let base = Type::nullary(interner.intern("Base"));
    let leaf = Type::nullary(interner.intern("Leaf"));
    for lower in [false, true] {
        let var = Var::new(leaf.clone(), Some(leaf.clone()));
        let incompatible = if lower { &base } else { &Type::Nothing };
        let mut seen = SmallVec::new();
        assert!(
            var.update(incompatible, lower, &symbols, &mut seen)
                .is_err()
        );
        assert!(seen.is_empty());
        assert!(!var.0.borrow().updating);
        var.select(&leaf, &symbols).unwrap();
    }

    let lhs = Var::new(base.clone(), None);
    let rhs = Var::new(Type::Nothing, Some(leaf.clone()));
    let weak = [Shared::downgrade(&lhs.0), Shared::downgrade(&rhs.0)];
    assert!(lhs.subtype(&rhs, &symbols).is_err());
    assert!(lhs.0.borrow().supers.is_empty());
    assert!(rhs.0.borrow().subs.is_empty());
    assert!(!lhs.0.borrow().updating);
    assert!(!rhs.0.borrow().updating);
    lhs.select(&base, &symbols).unwrap();
    rhs.select(&leaf, &symbols).unwrap();
    drop((lhs, rhs));
    assert!(weak.iter().all(|var| var.upgrade().is_none()));
}

#[test]
fn directional_edges_propagate_before_and_after_linking() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let base = PolyType::nullary(interner.intern("Base"));
    let leaf = PolyType::nullary(interner.intern("Leaf"));
    for link_first in [false, true] {
        for reverse in [false, true] {
            let a = PolyType::fresh();
            let b = PolyType::fresh();
            let c = PolyType::fresh();
            let link = || {
                if reverse {
                    b.constrain_base(&c, &symbols).unwrap();
                    a.constrain_base(&b, &symbols).unwrap();
                } else {
                    a.constrain_base(&b, &symbols).unwrap();
                    b.constrain_base(&c, &symbols).unwrap();
                }
            };
            if link_first {
                link();
            }
            leaf.constrain_base(&a, &symbols).unwrap();
            c.constrain_base(&base, &symbols).unwrap();
            base.constrain_base(&c, &symbols).unwrap();
            if !link_first {
                link();
            }
            for var in [&a, &b] {
                assert_eq!(
                    var.coalesce(&symbols).unwrap(),
                    leaf.coalesce(&symbols).unwrap()
                );
            }
            assert_eq!(
                c.coalesce(&symbols).unwrap(),
                base.coalesce(&symbols).unwrap()
            );
        }
    }
}

#[test]
fn exact_variables_allow_directional_subtype_constraints() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let base = PolyType::nullary(interner.intern("Base"));
    let leaf = PolyType::nullary(interner.intern("Leaf"));
    for exact_lhs in [true, false] {
        let lhs = PolyType::fresh();
        let rhs = PolyType::fresh();
        if exact_lhs {
            lhs.constrain_invariant(&leaf, &symbols).unwrap();
            base.constrain_base(&rhs, &symbols).unwrap();
        } else {
            leaf.constrain_base(&lhs, &symbols).unwrap();
            rhs.constrain_invariant(&base, &symbols).unwrap();
        }
        lhs.constrain_base(&rhs, &symbols).unwrap();
        assert_eq!(
            lhs.coalesce(&symbols).unwrap(),
            crate::types::Type::nullary(interner.intern("Leaf"))
        );
        assert_eq!(
            rhs.coalesce(&symbols).unwrap(),
            crate::types::Type::nullary(interner.intern("Base"))
        );
    }
}

#[test]
fn directional_cycles_merge_only_the_strong_component() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    for reverse in [false, true] {
        let a = PolyType::fresh();
        let b = PolyType::fresh();
        let c = PolyType::fresh();
        let outside = PolyType::fresh();
        let base = PolyType::nullary(interner.intern("Base"));
        let leaf = PolyType::nullary(interner.intern("Leaf"));
        a.constrain_base(&b, &symbols).unwrap();
        b.constrain_base(&c, &symbols).unwrap();
        b.constrain_base(&outside, &symbols).unwrap();
        base.constrain_base(&outside, &symbols).unwrap();
        if reverse {
            leaf.constrain_base(&a, &symbols).unwrap();
        }
        c.constrain_base(&a, &symbols).unwrap();
        if !reverse {
            leaf.constrain_base(&a, &symbols).unwrap();
        }
        for var in [&a, &b, &c] {
            assert_eq!(
                var.coalesce(&symbols).unwrap(),
                crate::types::Type::nullary(interner.intern("Leaf"))
            );
        }
        assert_eq!(
            outside.coalesce(&symbols).unwrap(),
            crate::types::Type::nullary(interner.intern("Base"))
        );
    }
}

fn coalesce_var<'ctx>(var: &Var<'ctx>, symbols: &Symbols<'ctx>) -> crate::types::Type<'ctx> {
    PolyType::Var(var.clone()).coalesce(symbols).unwrap()
}

fn link_mixed_component<'ctx>(
    [x, y, z]: &[Var<'ctx>; 3],
    insertion: [usize; 3],
    symbols: &Symbols<'ctx>,
) {
    for step in insertion {
        match step {
            0 => x.subtype(z, symbols),
            1 => z.add_lower(
                &Type::app(predef::ARRAY, [PolyType::Var(y.clone())]),
                symbols,
            ),
            _ => y.add_lower(
                &Type::app(predef::ARRAY, [PolyType::Var(x.clone())]),
                symbols,
            ),
        }
        .unwrap_or_else(|err| panic!("{insertion:?}: {err:?}"));
    }
}

fn permutations<const N: usize>() -> Vec<[usize; N]> {
    fn visit<const N: usize>(values: &mut [usize; N], start: usize, result: &mut Vec<[usize; N]>) {
        if start == N {
            result.push(*values);
            return;
        }
        for i in start..N {
            values.swap(start, i);
            visit(values, start + 1, result);
            values.swap(start, i);
        }
    }
    let mut result = Vec::new();
    visit(&mut std::array::from_fn(|i| i), 0, &mut result);
    result
}

#[test]
fn nested_predecessors_remain_open_to_late_lower_bounds() {
    let interner = TypeInterner::default();
    let mut symbols = hierarchy(&interner);
    let p = interner.intern("P");
    let mut aggregate = Aggregate::default();
    aggregate.set_base(Some(TypeApp::nullary(predef::ISCRIPTABLE)));
    symbols.add_type(
        p,
        TypeDef::new(
            [Shared::new(TypeParamVar::new(
                "T",
                Variance::Covariant,
                None,
                None,
            ))],
            TypeSchema::Aggregate(aggregate.into()),
            [],
        ),
    );
    // The class hierarchy helper does not implicitly add IScriptable.
    let dog = interner.intern("Dog");
    let mut aggregate = Aggregate::default();
    aggregate.set_base(Some(TypeApp::nullary(predef::ISCRIPTABLE)));
    symbols.add_type(
        dog,
        TypeDef::new([], TypeSchema::Aggregate(aggregate.into()), []),
    );
    for insertion in permutations::<4>() {
        for solve in permutations::<2>() {
            let x = Var::fresh();
            let y = Var::fresh();
            let weak = [Shared::downgrade(&x.0), Shared::downgrade(&y.0)];
            for step in insertion {
                match step {
                    0 => x.subtype(&y, &symbols),
                    1 => y.add_upper(&Type::nullary(predef::ISCRIPTABLE), &symbols),
                    2 => y.add_lower(&Type::app(p, [PolyType::Var(x.clone())]), &symbols),
                    _ => x.add_lower(&Type::nullary(dog), &symbols),
                }
                .unwrap_or_else(|err| panic!("{insertion:?}: {err:?}"));
            }
            assert!(
                x.upper() != Some(Type::Nothing),
                "insertion must not select Nothing"
            );
            for index in solve {
                let (var, expected) = if index == 0 {
                    (&x, dog)
                } else {
                    (&y, predef::ISCRIPTABLE)
                };
                assert_eq!(
                    coalesce_var(var, &symbols),
                    crate::types::Type::nullary(expected),
                    "{insertion:?} {solve:?}"
                );
            }
            drop((x, y));
            assert!(weak.iter().all(|v| v.upgrade().is_none()));
        }
    }
}

#[test]
fn coalescing_rechecks_bounds_tightened_by_nested_dependencies() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    for insertion in permutations::<2>() {
        for solve in permutations::<2>() {
            let x = Var::fresh();
            let y = Var::fresh();
            let weak = [Shared::downgrade(&x.0), Shared::downgrade(&y.0)];
            for step in insertion {
                match step {
                    0 => x.subtype(&y, &symbols),
                    _ => x.add_upper(
                        &Type::app(predef::ARRAY, [PolyType::Var(y.clone())]),
                        &symbols,
                    ),
                }
                .unwrap();
            }
            let vars = [&x, &y];
            for index in solve {
                // The first attempt must succeed, not merely repair bounds
                // enough for a subsequent call to succeed.
                assert_eq!(
                    coalesce_var(vars[index], &symbols),
                    crate::types::Type::Nothing,
                    "{insertion:?} {solve:?}"
                );
            }
            for var in vars {
                assert_eq!(var.lower(), Type::Nothing);
                assert_eq!(var.upper(), Some(Type::Nothing));
            }
            drop((x, y));
            assert!(weak.iter().all(|var| var.upgrade().is_none()));
        }
    }
}

#[test]
fn mixed_component_coalescing_is_independent_of_root_and_insertion_order() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    for insertion in permutations::<3>() {
        for solve in permutations::<3>() {
            let vars = [Var::fresh(), Var::fresh(), Var::fresh()];
            let weak = vars.each_ref().map(|var| Shared::downgrade(&var.0));
            link_mixed_component(&vars, insertion, &symbols);
            let expected = [
                crate::types::Type::Nothing,
                crate::types::Type::app(predef::ARRAY, [crate::types::Type::Nothing]),
                crate::types::Type::app(
                    predef::ARRAY,
                    [crate::types::Type::app(
                        predef::ARRAY,
                        [crate::types::Type::Nothing],
                    )],
                ),
            ];
            for index in solve {
                assert_eq!(
                    coalesce_var(&vars[index], &symbols),
                    expected[index],
                    "{insertion:?} {solve:?}"
                );
            }
            drop(vars);
            assert!(weak.iter().all(|v| v.upgrade().is_none()));
        }
    }
}

#[test]
fn exported_nested_bounds_retain_their_inference_component() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let x = Var::fresh();
    let y = Var::fresh();
    let weak = [Shared::downgrade(&x.0), Shared::downgrade(&y.0)];
    x.subtype(&y, &symbols).unwrap();
    y.add_lower(
        &Type::app(predef::ARRAY, [PolyType::Var(x.clone())]),
        &symbols,
    )
    .unwrap();
    let bound = y.lower();
    drop((x, y));
    assert!(weak.iter().all(|var| var.upgrade().is_some()));
    assert_eq!(
        bound.into_poly().coalesce(&symbols).unwrap(),
        crate::types::Type::app(predef::ARRAY, [crate::types::Type::Nothing])
    );
    assert!(weak.iter().all(|var| var.upgrade().is_none()));
}

#[test]
fn mixed_component_survives_any_remaining_external_handle() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    for survivor in 0..3 {
        let vars = [Var::fresh(), Var::fresh(), Var::fresh()];
        let weak = vars.each_ref().map(|var| Shared::downgrade(&var.0));
        link_mixed_component(&vars, [0, 1, 2], &symbols);
        let remaining = vars[survivor].clone();
        drop(vars);
        assert!(weak.iter().all(|var| var.upgrade().is_some()));
        assert!(PolyType::Var(remaining.clone()).coalesce(&symbols).is_ok());
        drop(remaining);
        assert!(weak.iter().all(|var| var.upgrade().is_none()));
    }
}

#[test]
fn mixed_directional_nested_cycles_have_finite_solutions_and_drop() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    for nodes in [2, 3] {
        for edge_first in [false, true] {
            for finish in [false, true] {
                let vars: Vec<_> = (0..nodes).map(|_| Var::fresh()).collect();
                let weak: Vec<_> = vars.iter().map(|var| Shared::downgrade(&var.0)).collect();
                let x = &vars[0];
                let y = &vars[nodes - 1];
                let link = || {
                    for edge in vars.windows(2) {
                        edge[0].subtype(&edge[1], &symbols).unwrap();
                    }
                };
                if edge_first {
                    link();
                }
                let array_x = Type::app(predef::ARRAY, [PolyType::Var(x.clone())]);
                y.add_lower(&array_x, &symbols).unwrap();
                if !edge_first {
                    link();
                }
                if finish {
                    let array_nothing = Type::app(predef::ARRAY, [Type::Nothing.into_poly()]);
                    y.add_upper(&array_nothing, &symbols).unwrap();
                    assert_eq!(
                        coalesce_var(y, &symbols),
                        crate::types::Type::app(predef::ARRAY, [crate::types::Type::Nothing]),
                        "nodes={nodes}, edge_first={edge_first}"
                    );
                    assert_eq!(coalesce_var(x, &symbols), crate::types::Type::Nothing);
                }
                drop((array_x, vars));
                assert!(weak.iter().all(|var| var.upgrade().is_none()));
            }
        }
    }
}

#[test]
fn coalescing_guard_rejects_recursive_bounds_without_recursing() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let var = Var::fresh();
    // Simulate a malformed bound bypassing constraint insertion, so the
    // coalescing guard remains independently tested from the occurs check.
    var.0.borrow_mut().lower = Type::app(predef::ARRAY, [PolyType::Var(var.clone())]);
    let result = PolyType::Var(var.clone()).coalesce(&symbols);
    var.0.borrow_mut().lower = Type::Nothing;
    assert!(result.is_err());
    assert!(!var.0.borrow().updating);
    assert_eq!(
        PolyType::Var(var).coalesce(&symbols).unwrap(),
        crate::types::Type::Nothing
    );
}

#[test]
fn collapsing_cycles_preserves_external_predecessors() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    for reverse in [false, true] {
        let x = Var::fresh();
        let a = Var::fresh();
        let b = Var::fresh();
        x.subtype(&b, &symbols).unwrap();
        a.subtype(&b, &symbols).unwrap();
        b.subtype(&a, &symbols).unwrap();
        let leaf = Type::nullary(interner.intern("Leaf"));
        if reverse {
            b.add_upper(&leaf, &symbols).unwrap();
        } else {
            a.add_upper(&leaf, &symbols).unwrap();
        }
        assert_eq!(x.upper(), Some(leaf.clone()));
        let later = Var::fresh();
        later.subtype(&b, &symbols).unwrap();
        assert_eq!(later.upper(), Some(leaf));
    }
}

#[test]
fn branching_cycles_propagate_and_release_the_component() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    for branches in [2, 3] {
        let a = Var::fresh();
        let d = Var::fresh();
        let middle: Vec<_> = (0..branches).map(|_| Var::fresh()).collect();
        let weak: Vec<_> = [&a, &d]
            .into_iter()
            .chain(&middle)
            .map(|var| Shared::downgrade(&var.0))
            .collect();
        for var in &middle {
            a.subtype(var, &symbols).unwrap();
            var.subtype(&d, &symbols).unwrap();
        }
        assert_eq!(a.0.borrow().supers.spilled(), branches > 2);
        assert_eq!(d.0.borrow().subs.spilled(), branches > 2);
        d.subtype(&a, &symbols).unwrap();
        let leaf = Type::nullary(interner.intern("Leaf"));
        middle[1].add_lower(&leaf, &symbols).unwrap();
        for var in [&a, &d].into_iter().chain(&middle) {
            assert_eq!(var.lower(), leaf);
            assert_eq!(var.key(), a.key());
        }
        drop((a, d, middle));
        assert!(weak.iter().all(|v| v.upgrade().is_none()));
    }
}

#[test]
fn rigid_lattice_bounds_preserve_identity_and_reject_unknown_meets() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let base = Type::nullary(interner.intern("Base"));
    let leaf = Type::nullary(interner.intern("Leaf"));
    let rigid = Type::Ctx(Shared::new(TypeParamVar::new(
        "T",
        Variance::Invariant,
        None,
        Some(base.clone()),
    )));
    for (l, r) in [(&rigid, &base), (&base, &rigid)] {
        assert_eq!(l.glb(r, &symbols).unwrap(), rigid);
        assert_eq!(l.lub(r, &symbols).unwrap(), base);
    }
    for (l, r) in [(&rigid, &leaf), (&leaf, &rigid)] {
        assert!(l.glb(r, &symbols).is_err());
        assert_eq!(l.lub(r, &symbols).unwrap(), base);
    }
    assert_eq!(rigid.lub(&rigid, &symbols).unwrap(), rigid);
    assert_eq!(rigid.glb(&rigid, &symbols).unwrap(), rigid);
    let lower_bounded = Type::Ctx(Shared::new(TypeParamVar::new(
        "U",
        Variance::Invariant,
        Some(base.clone()),
        None,
    )));
    for (l, r) in [(&lower_bounded, &leaf), (&leaf, &lower_bounded)] {
        assert_eq!(l.lub(r, &symbols).unwrap(), lower_bounded);
        assert_eq!(l.glb(r, &symbols).unwrap(), leaf);
    }
    let unbounded = Type::Ctx(Shared::new(TypeParamVar::new(
        "V",
        Variance::Invariant,
        None,
        None,
    )));
    assert!(unbounded.lub(&leaf, &symbols).is_err());
    assert!(leaf.lub(&unbounded, &symbols).is_err());
}

#[test]
fn application_lattice_operations_respect_all_variances() {
    let interner = TypeInterner::default();
    let mut symbols = hierarchy(&interner);
    let base = PolyType::nullary(interner.intern("Base"));
    let leaf = PolyType::nullary(interner.intern("Leaf"));
    for variance in [
        Variance::Covariant,
        Variance::Contravariant,
        Variance::Invariant,
    ] {
        let id = interner.intern(match variance {
            Variance::Covariant => "Producer",
            Variance::Contravariant => "Consumer",
            Variance::Invariant => "Cell",
        });
        symbols.add_type(
            id,
            TypeDef::new(
                [Shared::new(TypeParamVar::new("T", variance, None, None))],
                TypeSchema::Aggregate(Aggregate::default().into()),
                [],
            ),
        );
        let l = Type::app(id, [leaf.clone()]);
        let r = Type::app(id, [base.clone()]);
        for (l, r) in [(&l, &r), (&r, &l)] {
            if variance == Variance::Invariant {
                assert!(l.lub(r, &symbols).is_err());
                assert!(l.glb(r, &symbols).is_err());
            } else {
                let (joined, met) = if variance == Variance::Covariant {
                    (&base, &leaf)
                } else {
                    (&leaf, &base)
                };
                assert_eq!(l.lub(r, &symbols).unwrap(), Type::app(id, [joined.clone()]));
                assert_eq!(l.glb(r, &symbols).unwrap(), Type::app(id, [met.clone()]));
            }
        }
        let a = PolyType::fresh();
        let b = PolyType::fresh();
        let l = Type::app(id, [a.clone()]);
        let r = Type::app(id, [b.clone()]);
        let joined = l.lub(&r, &symbols).unwrap();
        a.constrain_invariant(&leaf, &symbols).unwrap();
        if variance == Variance::Invariant {
            assert!(b.constrain_invariant(&base, &symbols).is_err());
        } else {
            b.constrain_invariant(&base, &symbols).unwrap();
            assert_eq!(
                joined.into_poly().coalesce(&symbols).unwrap(),
                crate::types::Type::app(
                    id,
                    [crate::types::Type::nullary(interner.intern(
                        if variance == Variance::Covariant {
                            "Base"
                        } else {
                            "Leaf"
                        }
                    ))]
                )
            );
        }
    }
}

#[test]
fn inherited_application_meet_refines_arguments() {
    let interner = TypeInterner::default();
    let mut symbols = hierarchy(&interner);
    let parent = interner.intern("Parent");
    let child = interner.intern("Child");
    let param = Shared::new(TypeParamVar::new("T", Variance::Covariant, None, None));
    symbols.add_type(
        parent,
        TypeDef::new(
            [param.clone()],
            TypeSchema::Aggregate(Aggregate::default().into()),
            [],
        ),
    );
    let mut aggregate = Aggregate::default();
    aggregate.set_base(Some(TypeApp::new(
        parent,
        [crate::types::Type::Ctx(param.clone())],
    )));
    symbols.add_type(
        child,
        TypeDef::new([param], TypeSchema::Aggregate(aggregate.into()), []),
    );
    let lhs = Type::app(child, [PolyType::nullary(interner.intern("Base"))]);
    let rhs = Type::app(parent, [PolyType::nullary(interner.intern("Leaf"))]);
    for (l, r) in [(&lhs, &rhs), (&rhs, &lhs)] {
        assert_eq!(
            l.glb(r, &symbols)
                .unwrap()
                .into_poly()
                .coalesce(&symbols)
                .unwrap(),
            crate::types::Type::app(
                child,
                [crate::types::Type::nullary(interner.intern("Leaf"))]
            )
        );
    }
}

#[test]
fn coalescing_validates_preexisting_bounds() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let invalid = PolyType::with_bounds(
        Type::nullary(interner.intern("Base")),
        Some(Type::nullary(interner.intern("Leaf"))),
    );
    assert!(invalid.coalesce(&symbols).is_err());
}

#[test]
fn variable_lattice_operations_do_not_equate_operands() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let leaf = PolyType::nullary(interner.intern("Leaf"));
    let base = PolyType::nullary(interner.intern("Base"));
    for join in [false, true] {
        for reverse in [false, true] {
            let a = PolyType::fresh();
            let b = PolyType::fresh();
            a.constrain_invariant(&leaf, &symbols).unwrap();
            b.constrain_invariant(&base, &symbols).unwrap();
            let (l, r) = if reverse { (&b, &a) } else { (&a, &b) };
            let result = if join {
                l.lub(r, &symbols)
            } else {
                l.glb(r, &symbols)
            }
            .unwrap();
            assert_eq!(
                result.coalesce(&symbols).unwrap(),
                crate::types::Type::nullary(interner.intern(if join { "Base" } else { "Leaf" }))
            );
            assert_eq!(
                a.coalesce(&symbols).unwrap(),
                crate::types::Type::nullary(interner.intern("Leaf"))
            );
            assert_eq!(
                b.coalesce(&symbols).unwrap(),
                crate::types::Type::nullary(interner.intern("Base"))
            );
        }
    }
}

#[test]
fn nested_edges_retain_inference_and_reject_occurs_cycles() {
    let interner = TypeInterner::default();
    let symbols = hierarchy(&interner);
    let leaf = PolyType::nullary(interner.intern("Leaf"));
    let base = PolyType::nullary(interner.intern("Base"));
    for reverse in [false, true] {
        let a = PolyType::fresh();
        let b = PolyType::fresh();
        let x = PolyType::fresh();
        let y = PolyType::fresh();
        let array = |arg| Type::app(predef::ARRAY, [arg]).into_poly();
        a.constrain_base(&b, &symbols).unwrap();
        if reverse {
            b.constrain_base(&array(y.clone()), &symbols).unwrap();
            array(x.clone()).constrain_base(&a, &symbols).unwrap();
        } else {
            array(x.clone()).constrain_base(&a, &symbols).unwrap();
            b.constrain_base(&array(y.clone()), &symbols).unwrap();
        }
        x.constrain_invariant(&leaf, &symbols).unwrap();
        assert_eq!(
            y.coalesce(&symbols).unwrap(),
            crate::types::Type::nullary(interner.intern("Leaf"))
        );
        assert!(base.constrain_base(&x, &symbols).is_err());
    }
    let recursive = PolyType::fresh();
    assert!(
        Type::app(predef::ARRAY, [recursive.clone()])
            .into_poly()
            .constrain_base(&recursive, &symbols)
            .is_err()
    );
}

#[test]
fn distinct_rigid_parameters_share_bounded_supertypes() {
    let interner = TypeInterner::default();
    let mut symbols = hierarchy(&interner);
    let other_id = interner.intern("Other");
    symbols.add_type(
        other_id,
        TypeDef::new([], TypeSchema::Aggregate(Aggregate::default().into()), []),
    );
    let base = Type::nullary(interner.intern("Base"));
    let other = Type::nullary(other_id);
    let bounded = |name| {
        Type::Ctx(Shared::new(TypeParamVar::new(
            name,
            Variance::Invariant,
            None,
            Some(base.clone()),
        )))
    };
    let first = bounded("A");
    let second = bounded("B");
    let unrelated = Type::Ctx(Shared::new(TypeParamVar::new(
        "C",
        Variance::Invariant,
        None,
        Some(other),
    )));
    assert!(first.has_common_supertype(&second, &symbols));
    assert!(second.has_common_supertype(&first, &symbols));
    assert!(!first.has_common_supertype(&unrelated, &symbols));
    assert!(!unrelated.has_common_supertype(&first, &symbols));
}

#[test]
fn invariant_vars_require_overlapping_bounds_without_mutating_them() {
    let interner = TypeInterner::default();
    let symbols = rooted_hierarchy(&interner);
    let base = Type::nullary(interner.intern("Base"));
    let any_ref = Type::nullary(predef::ANY_REF);
    assert_invariant_cell_pair(
        PolyType::with_bounds(Type::Nothing, Some(base.clone())),
        PolyType::with_bounds(Type::Nothing, Some(base.clone())),
        true,
        &symbols,
    );
    let bound = PolyType::with_bounds(Type::Nothing, Some(base));
    let alias = PolyType::fresh();
    bound.constrain_invariant(&alias, &symbols).unwrap();
    assert_ne!(bound, alias);
    assert_invariant_cell_pair(bound, alias, true, &symbols);
    assert_invariant_cell_pair(
        PolyType::with_bounds(Type::nullary(predef::INT32), None),
        PolyType::with_bounds(Type::nullary(predef::STRING), None),
        false,
        &symbols,
    );
    assert_invariant_cell_pair(
        PolyType::with_bounds(Type::Nothing, Some(any_ref)),
        PolyType::with_bounds(Type::nullary(predef::INT32), None),
        false,
        &symbols,
    );
}

#[test]
fn invariant_compatibility_is_symmetric_for_nothing_and_rigid_bounds() {
    let interner = TypeInterner::default();
    let symbols = rooted_hierarchy(&interner);
    let nothing = invariant_cell(PolyType::Mono(Type::Nothing));
    let int = invariant_cell(PolyType::nullary(predef::INT32));
    assert!(nothing.is_invariant_compatible(&int, &symbols));
    assert!(int.is_invariant_compatible(&nothing, &symbols));
    let base = Type::nullary(interner.intern("Base"));
    let rigid = Type::Ctx(Shared::new(TypeParamVar::new(
        "T",
        Variance::Invariant,
        None,
        Some(base.clone()),
    )));
    let rigid_cell = invariant_cell(PolyType::Mono(rigid));
    let base_cell = invariant_cell(PolyType::Mono(base));
    assert!(rigid_cell.is_invariant_compatible(&base_cell, &symbols));
    assert!(base_cell.is_invariant_compatible(&rigid_cell, &symbols));
}

#[test]
fn nullable_bounds_respect_rigid_upper_bounds() {
    let interner = TypeInterner::default();
    let symbols = rooted_hierarchy(&interner);
    let null = PolyType::with_bounds(Type::Nothing, Some(Type::nullary(predef::ANY_REF)));
    let int_rigid = PolyType::Mono(Type::Ctx(Shared::new(TypeParamVar::new(
        "T",
        Variance::Invariant,
        None,
        Some(Type::nullary(predef::INT32)),
    ))));
    let base_rigid = PolyType::Mono(Type::Ctx(Shared::new(TypeParamVar::new(
        "U",
        Variance::Invariant,
        None,
        Some(Type::nullary(interner.intern("Base"))),
    ))));
    for variance in [Variance::Contravariant, Variance::Invariant] {
        assert!(
            !null.is_subtype_compatible_poly(&int_rigid, variance, &symbols),
            "{variance:?}"
        );
        assert!(
            null.is_subtype_compatible_poly(&base_rigid, variance, &symbols),
            "{variance:?}"
        );
    }
    let fixed = PolyType::with_bounds(
        Type::nullary(predef::ANY_REF),
        Some(Type::nullary(predef::ANY_REF)),
    );
    assert!(!fixed.is_subtype_compatible_poly(&base_rigid, Variance::Invariant, &symbols));
}

#[test]
fn generic_inheritance_projects_possible_subtype_arguments() {
    let interner = TypeInterner::default();
    let mut symbols = rooted_hierarchy(&interner);
    let base_id = interner.intern("GenericBase");
    let base_param = Shared::new(TypeParamVar::new("T", Variance::Covariant, None, None));
    symbols.add_type(
        base_id,
        TypeDef::new(
            [base_param],
            TypeSchema::Aggregate(Aggregate::default().into()),
            [],
        ),
    );
    let middle_id = interner.intern("Middle");
    let leaf_id = interner.intern("Leaf");
    let sub_id = interner.intern("Sub");
    let mut aggregate = Aggregate::default();
    aggregate.set_base(Some(crate::types::TypeApp::new(
        base_id,
        [crate::types::Type::nullary(middle_id)],
    )));
    symbols.add_type(
        sub_id,
        TypeDef::new([], TypeSchema::Aggregate(aggregate.into()), []),
    );
    let covariant_sub_id = interner.intern("CovariantSub");
    let covariant_param = Shared::new(TypeParamVar::new("X", Variance::Covariant, None, None));
    let mut aggregate = Aggregate::default();
    aggregate.set_base(Some(crate::types::TypeApp::new(
        base_id,
        [crate::types::Type::Ctx(covariant_param.clone())],
    )));
    symbols.add_type(
        covariant_sub_id,
        TypeDef::new(
            [covariant_param],
            TypeSchema::Aggregate(aggregate.into()),
            [],
        ),
    );
    let invariant_sub_id = interner.intern("InvariantSub");
    let invariant_param = Shared::new(TypeParamVar::new("X", Variance::Invariant, None, None));
    let mut aggregate = Aggregate::default();
    aggregate.set_base(Some(crate::types::TypeApp::new(
        base_id,
        [crate::types::Type::Ctx(invariant_param.clone())],
    )));
    symbols.add_type(
        invariant_sub_id,
        TypeDef::new(
            [invariant_param],
            TypeSchema::Aggregate(aggregate.into()),
            [],
        ),
    );
    let base_leaf = InferredTypeApp::new(base_id, [PolyType::nullary(leaf_id)]);
    let sub = InferredTypeApp::nullary(sub_id);
    assert!(!sub.has_common_subtype(&base_leaf, &symbols));
    assert!(!base_leaf.has_common_subtype(&sub, &symbols));

    let covariant_middle = InferredTypeApp::new(covariant_sub_id, [PolyType::nullary(middle_id)]);
    assert!(covariant_middle.has_common_subtype(&base_leaf, &symbols));
    assert!(base_leaf.has_common_subtype(&covariant_middle, &symbols));

    let invariant_middle = InferredTypeApp::new(invariant_sub_id, [PolyType::nullary(middle_id)]);
    assert!(!invariant_middle.has_common_subtype(&base_leaf, &symbols));
    assert!(!base_leaf.has_common_subtype(&invariant_middle, &symbols));

    let argument = PolyType::with_bounds(Type::Nothing, Some(Type::nullary(middle_id)));
    let PolyType::Var(var) = &argument else {
        unreachable!()
    };
    let key = var.key();
    let lower = var.lower();
    let upper = var.upper();
    let covariant_var = InferredTypeApp::new(covariant_sub_id, [argument.clone()]);
    assert!(covariant_var.has_common_subtype(&base_leaf, &symbols));
    assert_eq!(var.key(), key);
    assert_eq!(var.lower(), lower);
    assert_eq!(var.upper(), upper);
}

#[test]
fn static_array_display_uses_var_size_bounds() {
    let element = PolyType::nullary(predef::INT32);
    let display = |size: PolyType<'static>| {
        InferredTypeApp::new(predef::STATIC_ARRAY, [size, element.clone()]).to_string()
    };

    assert_eq!(display(PolyType::nullary(TypeId::size(3))), "[Int32; 3]");
    assert_eq!(
        display(PolyType::with_bounds(
            InferredType::Nothing,
            Some(InferredType::nullary(TypeId::size(3))),
        )),
        "[Int32; 3]"
    );
    assert_eq!(
        display(PolyType::with_bounds(InferredType::Nothing, None)),
        "[Int32; _]"
    );
}
