---
title: Patterns and tagged unions
description: Tagged unions, tests and exhaustive matching.
---

# Patterns and tagged unions

## Tagged unions

```chl
enum union Shape { circle :: int, square :: int, empty };
Shape shape = Shape::circle(7);
Shape none = Shape::empty();
```

Each variant has a distinct tag and an optional payload. A payload variant takes one argument. A unit variant takes none. When the destination type is known, `_::circle(7)` can supply the variant.

## Tests and bindings

```chl
if (shape is circle(auto& radius) && radius > 0) {
    radius = 9;
}
```

`is` tests the tag. Its binding is usable where the match is known to have succeeded, including the right side of `&&`. `auto&` borrows the payload slot. `auto` binds the payload value. `_` discards it.

A bare identifier in a pattern names an enum member or variant. Use `auto name` to bind a value, and `auto& name` to borrow it.

```chl
enum Color { RED, GREEN };
int code = match (RED) { RED => 1, GREEN => 2, _ => 0 };
```

:::caution[Compiler behavior]
Matching every named constant of a plain C enum still requires a catch-all arm.
:::

## Match

```chl
int size = match (shape) {
    circle(const auto& radius) => radius,
    square(auto side) => side,
    empty() => 0,
};

int label = match (size) {
    0 => 0,
    auto other => other,
};
```

`match` dispatches on tagged unions, enums and integers. Arms have independent scopes and must cover the subject. `_` or an `auto` binding covers remaining cases. An expression arm yields its expression. A value block uses `yield`.

```chl
int value = match (shape) {
    circle(auto radius) => .{ yield radius + 1; },
    _ => 0,
};
```

:::caution[Compiler behavior]
A pointer is not a tagged-union subject. Dereference it before matching or testing a variant.
:::
