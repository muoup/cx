---
title: Intrinsics
description: A compact index of built-in operation families.
---

# Intrinsics

Intrinsic names begin with `@` and are grouped by family.

## Built-in operations (`@builtin.*`)

```chl
int sum = @builtin.add(int, 2, 3);
auto inferred = @builtin.mul(_, 4, 5);
double quotient = @builtin.div(double, 6.0, 2.0);
usize size = @builtin.size_of(int);
usize alignment = @builtin.align_of(int);
```

- **Binary operations**: `add`, `sub`, `mul`, `div`, `mod`, `eq`, `neq`, `lt`, `le`, `gt`, `ge`, `b_and`, `b_or`, `b_xor`, `l_shift`, `r_shift`. Each takes `(T, lhs, rhs)`; pass `_` for `T` to deduce via standard coercion rules, or specify a type `T` to coerce both operands.
- **Unary operations**: `neg`, `b_not`, `pre_inc`, `pre_dec`, `post_inc`, `post_dec`, taking `(T, operand)`.
- **Logical operations**: `l_and(lhs, rhs)`, `l_or(lhs, rhs)`, `l_not(operand)`.
- **Layout queries**: `size_of(subject)`, `align_of(subject)`, `offset_of(T, member)`.
- **Casts** (`@builtin.cast.*`): `c`, `as`, `int`, `int_to_float`, `float_to_int`, `float`, `int_to_ptr`, `ptr_to_int`, `bitcast`. Each takes `(TargetType, value)`.

```chl
u32 bits = @builtin.cast.bitcast(u32, 1.0f);
```

## Type queries (`@type.*`)

```chl
comptime type T = @type.type_of(3);
comptime bool equal = T == int;
comptime bool is_int = @type.is_int(T);
```

Type equality uses ordinary `==` and `!=` at compile time. `@type.*` queries include `type_of`, `decay`, `unqualify`, `pointer_inner`, `reference_inner`, `is_int`, `is_float`, `is_pointer`, `is_signed`, `is_reference`, `is_const`, `is_nodrop`, `is_nocopy` and `is_unsafe_move`.

## Ownership (`@ownership.*`)

```chl
int value = 1;
int copy = @ownership.copy(value);
```

`@ownership.copy`, `@ownership.move`, `@ownership.adopt` and `@ownership.leak` operate on value ownership. `@unpack` destructures aggregates into owned bindings. See [ownership](ownership.md) and [safety](safety.md).

## Control and internal (`@control.*`, `@internal.*`)

```chl
@internal.assert(1 + 1 == 2, "arithmetic");
```

- `@control.break()`, `@control.continue()` and `@control.unreachable()` emit control-flow transfers.
- `@internal.assert(condition[, message])` checks a condition, `@internal.assume(condition)` states an assumption, and `@internal.trap()` emits an unconditional trap.
