---
title: Compile time
description: Compile-time evaluation, dependent declarations and deduction.
---

# Compile time

## Evaluation

```chl
comptime int square(int n) => n * n;
comptime int nine = square(3);
constexpr int twice(int value) => 2 * value;
int constant = comptime twice(3);
```

A `comptime` function is evaluated at compile time. `constexpr` functions can be evaluated at compile time or called at runtime. `comptime expression` requests compile-time evaluation.

## Dependent types

```chl
comptime type Box(type T) => struct { T value; };
T identity(comptime type T, T value) => value;
Box(int) boxed = { 3 };
int value = identity(int, 4);
```

Parameters can determine later parameter and result types. Compile-time arguments specialize the call. Type functions can construct aggregates and tagged unions.

## Deduction and defaults

```chl
T identity(comptime type T = _, T value) => value;
int value = identity(4);
void bounded(comptime type A = int[_], A* array);
```

`_` in a default or type application is a deduction hole. The compiler can infer a type or a component from a compatible argument. Use a [named argument](functions.md#arguments) to override a default.

:::caution[Known limitation]
Unused polymorphic compile-time function bodies are not universally checked at definition time. Some errors are reported when a body is elaborated for a call.
:::

## Capturing deduction results

```chl
comptime type Box(type T) => struct { T value; };
usize size(const Box(_: T)& value) => sizeof(T);
```

`_: T` captures a deduced component under the name `T`. Nested applications and named arguments can contain holes, such as `holder(_: T, .count = _)`.

## Type operations

```chl
comptime bool same = int == int;
comptime usize size = @builtin.size_of(int);
comptime usize alignment = @builtin.align_of(int);
```

Types are first-class compile-time values that can be compared directly with `==` and `!=` and queried with layout and [`@type.*` intrinsics](intrinsics.md).
