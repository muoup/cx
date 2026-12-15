---
title: Intrinsics
description: A compact index of built-in operation families.
---

# Intrinsics

Intrinsic names begin with `@`.

## Types and layout

```chl
comptime type T = @type.type_of(3);
comptime bool equal = @type.equal(T, int);
comptime usize size = @type.c_sizeof(T);
comptime usize alignment = @type.align_of(T);
```

Other queries include `@type.is_int`, `@type.is_pointer`, `@type.is_reference`, `@type.pointer_inner` and `@type.reference_inner`.

## Arithmetic and pointers

```chl
int sum = @int.add(2, 3);
double quotient = @float.div(6.0, 2.0);
int ref* pointer = &sum;
```

The `@int` and `@float` families include arithmetic, comparisons and conversions such as `@int.cast`, `@int.to_float` and `@float.to_int`. `@pointer.add` and `@pointer.diff` operate on pointers.

## Ownership and assertions

```chl
int value = 1;
int copy = @copy(value);
@internal.assert(copy == 1, "copy");
```

`@copy`, `@adopt`, `@unpack` and `@leak` operate on ownership. `@internal.assert` checks a condition and `@internal.assume` states an assumption. `@internal.bitcast` performs a bit-level conversion. See [ownership](ownership.md) and [safety](safety.md).
