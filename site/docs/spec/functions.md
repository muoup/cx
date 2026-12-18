---
title: Functions
description: Function declarations, pointers and callbacks.
---

# Functions

## Declarations

```chl
int add(int a, int b) { return a + b; }
auto increment(int value) -> int => value + 1;
fn* callback(int) -> int = increment;
```

`=> expression` defines an expression body. `fn(parameters) -> result` names a function type and `fn*(parameters) -> result` a function pointer type. A named function can coerce to a pointer.

## Associated functions

```chl
struct Point { int x; int y; };
Point Point::new(int x, int y) => { x, y };
int Point::sum(Point value) => value.x + value.y;
```

Associated functions are called by qualified name. Their arguments are explicit.

## Callbacks

```chl
comptime ^void each(type T = _, ^T first, ^T second, fn callback(^T) -> ^void)
    => emit .{ callback(first); callback(second); };

each(emit 2, emit 3, |^auto item| => emit consume(item));
```

The expected callback signature supplies the type of `item`. See [staging](staging.md) for quotation and `@reify`.

## Closures and partial application

```chl
auto double_value = |int x| => x * 2;
int result = double_value(5);
constexpr int add(comptime int amount, int value) => amount + value;
int later = add(4)(8);
```

A closure can be called directly or supplied where a compatible callback is expected. A partial application retains supplied arguments for a later call. A staged result remains code until it is used or forced.

## Arguments

```chl
comptime type holder(type T, int count = 2) => struct { T data[count]; };
holder(int, .count = 3) three;
```

Compile-time arguments can name a parameter with `.name = value`. A [pipe](expressions.md#pipes) can supply an argument by index. Defaults and deduction holes are described in [compile time](comptime.md).
