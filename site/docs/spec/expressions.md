---
title: Expressions
description: Operators, pipes and expression blocks.
---

# Expressions

## Operators

Chloro retains C arithmetic, comparison, assignment and short-circuit operators. `as` provides a postfix-style cast. `is` tests a pattern.

```chl
int n = 3;
long wide = n as long;
bool set = (n & 1) == 1;
```

Operator groups, tightest first

1. Member access, calls and indexing
2. Pipes `|>` and `<|`
3. `as`
4. `*`, `/`, `%`
5. `+`, `-`
6. `<<`, `>>`
7. `<`, `>`, `<=`, `>=`
8. Bitwise `&`
9. Bitwise `^`
10. Bitwise `|`, `==`, `!=`
11. `&&`
12. `||`
13. Conditional `?:`
14. Assignment
15. Comma

Binary operators associate left to right, except assignment, which associates right to left. `^` is bitwise XOR in an expression and marks staged code in a type.

:::caution[Compiler behavior]
Bitwise `&` and `^` bind more tightly than equality. Bitwise `|` and equality have the same precedence. These differ from C.
:::

## Strings and member access

```chl
const str ref* text = "hello";
const char* bytes = text;
char exact[5] = "hello";
char embedded[_] = "a\0" "b";
```

A Chloro string literal has a `str ref*` type with an extent that includes its terminating zero. Different extents have distinct types. An unsized `str ref*` erases that extent. Adjacent literals concatenate, and embedded zeros are retained. A string reference can convert to a character pointer with compatible constness. Array initialization may omit the terminator when the array fits the characters exactly.

```chl
struct Point { int x; };
Point point = { 1 };
Point ref* pointer = &point;
int a = point.x;
int b = pointer->x;
```

`.` accesses a member of a value and `->` accesses a member through a pointer.

## Pipes

```chl
int sum_three(int a, int b, int c) => a + b + c;
int first = 1 |> sum_three(2, 3);
int last = sum_three(1, 2) <| 3;
int middle = 2 |>(1) sum_three(1, 3);
```

`|>` inserts its left operand as argument zero. `|>(n)` selects a zero-based argument position. `<|` appends its right operand.

## Value blocks

```chl
int result = .{
    int value = 2;
    yield value + 1;
};
```

`yield` supplies the result of a value block. A block used as a match arm may also be a statement block. See [patterns](patterns.md).

## Quotation precedence

```chl
comptime ^int steps(^int x) => emit x |> emit twice();
comptime ^int sum(^int a, ^int b) => emit $ a + b;
```

`emit` binds after calls and member access but before infix operators. `emit $` extends the quoted expression across infix operators. `|> emit` quotes the piped call. See [staging](staging.md).
