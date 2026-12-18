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

:::caution[Known limitation]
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

:::caution[Known limitation]
The compiler rejects `enum Color : @strong unsigned int` even when all enumerators fit.
:::

## Qualifiers

Chloro supports C type qualifiers `const`, `volatile`, and `restrict` (on pointer types; lowered to LLVM `noalias`).

```chl
volatile u32* mmio_reg;
void copy_words(u32* restrict dst, const u32* restrict src, usize n);
```

## Layout and section attributes

Alignment, packed layout, and explicit ELF sections are controlled with `alignas` / `_Alignas`, `@packed`, and `@section` (as well as their GNU `__attribute__` equivalents):

```chl
alignas(64) u32 cache_line_value = 42;
comptime usize line_align = alignof(alignas(64) u32);

struct Header : @packed {
    u8 magic;
    u32 length;
};

@section(".custom_ro") const u32 tag = 0x12345678;
```

- `alignas(N)` / `alignas(T)` raises alignment to a power-of-two byte boundary on variables, struct fields, and type aliases (`alignas(0)` is a no-op; weakening below a type's natural alignment is rejected).
- `@packed` removes inter-field padding from structs. Taking the address of or forming a reference to a packed field whose alignment is reduced is rejected.
- `@section("name")` places globals or functions into a named linker section.
