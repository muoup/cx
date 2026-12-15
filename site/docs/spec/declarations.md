---
title: Declarations
description: Variables, types and aggregate declarations.
---

# Declarations

## Primitive types

Chloro includes C scalar types and fixed-width integer names `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32` and `u64`. `isize` and `usize` are pointer-sized integer types. `f32` and `f64` name floating-point types.

```chl
i32 count = 3;
usize length = sizeof(count);
```

:::caution[Compiler behavior]
`i64`, `u64` and `f64` are available only when the target pointer size is at least eight bytes.
:::

## Variables

```chl
int x = 1;
auto y : int = 2;
auto z = x;
auto values : int[2] = { 1, 2 };
```

A typed declaration uses a C declarator or `auto name : type`. For locals and globals, `auto` removes the initializer’s reference and top-level `const`.

```chl
const int source = 7;
auto global_copy = source;
```

## Types

```chl
struct Point { int x; int y; };
enum Color { RED, GREEN, BLUE };
typedef int Count;
typedef @strong int Identifier;
Point point = { .x = 1, .y = 2 };
```

A `typedef` aliases a type. `@strong` creates a distinct type. Explicit casts cross its underlying type boundary. Aggregate initializers may use positional or designated fields.

```chl
comptime type Number = int;
comptime type Box(type T) => struct { T value; };
Box(Number) boxed = { 3 };
```

A compile-time type function produces a type. See [compile time](comptime.md) for deduction and specialization.

## Scoped enums

```chl
enum Color : @strong int { Red, Green };
Color color = Color::Red;
```

A strong enum has a distinct type and qualified enumerators. Cast explicitly to its underlying integer type. The base must be `int`.

:::caution[Compiler behavior]
The compiler rejects `enum Color : @strong unsigned int` even when all enumerators fit.
:::
