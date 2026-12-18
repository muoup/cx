---
title: Language Basics
description: "Primitive and reference types, member access, and string literals."
---

# Language Basics

## Primitive Types

On top of C's base intrinsic types like `int` and `float`, Chloro provides a set of fixed-size types for predictable
behavior across different architectures and operating systems:

- `i8`, `i16`, `i32`, `i64`, `i128`: n-bit signed integers
- `u8`, `u16`, `u32`, `u64`, `u128`: n-bit unsigned integers
- `f32`, `f64`: n-bit floating-point values
- `usize`, `isize`: pointer-sized signed/unsigned integer types

## Integer Enums

Plain `enum` uses C-style integer constants in the surrounding scope. A
definition can explicitly select `int` with `enum Name : int`. To give a named
enum its own type and scope, use `@strong int` as the base.

```chl
enum socket_type : @strong int {
    STREAM = 1,
    DGRAM,
};

socket_type kind = socket_type::DGRAM;
```

Members of a strong enum have the enum's type. Use an explicit cast to convert
between the enum and `int`. For both explicit base forms, member values must fit
the base type, including values assigned by implicit increments.

## Reference Types

References are declared with a `&` type suffix and provide an alternative to C's pointer types with a stronger invariant. A reference type
`T&` is non-null, does not require explicit dereferencing, and may be used as a standard value.

```chl
void increment(int& x) {
    x = x + 1;
}
```

References are non-owning views of values. The [Ownership and Moves](./move-semantics.md) chapter explains the distinction between references and owned values, while [Safe Functions and Verification](./safe-functions.md) describes the narrower rules for references in safe code.

## Member Access

The `.` and `->` operators from C are interchangeable. If the left-hand side of a `.` operator is a pointer, it will be implicitly dereferenced
before the access is evaluated.

```chl
struct Data {
    i32 x;
};

void print_data(Data* data) {
    printf("%d\n", data->x);
    printf("%d\n", data.x);
}
```

## String Literals

A Chloro string literal has type `str ref*`, pointing to static, read-only storage. Its pointee has a known byte extent that includes the terminating null byte, so `sizeof(*"hello")` is 6. The pointer implicitly converts to `char*` or `const char*` for C interoperability. Writing through a pointer to literal storage is undefined behavior.

The type `str` represents null-terminated string data. A `const str ref*` parameter documents that zero termination is required. A pointer to a zero-terminated runtime buffer can be explicitly cast to `const str ref*`; this operation is unsafe, and casting a non-terminated buffer is undefined behavior.

```chl
usize string_length(const str ref* value) {
    return strlen(value);
}

usize literal_length = string_length("hello");

const char* runtime_string = create_zero_terminated_string();
usize runtime_length = string_length((const str ref*)runtime_string);
```
