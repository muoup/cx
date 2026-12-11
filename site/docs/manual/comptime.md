---
title: Comptime and Staged Expressions
description: "Compile-time functions and staged expressions that emit typed runtime code."
---

# Comptime and Staged Expressions

Chloro provides compile-time functions that can compute values and produce typed runtime code. The latter mechanism uses staged expressions: runtime expressions retained in a typed form so a comptime function can compose them and emit the result at its call site.

A `constexpr` function can run at compile time or at runtime. A `comptime` function runs during compilation and can produce code to emit at its call site.

## Comptime Functions

A comptime function is declared with `comptime`. Its ordinary parameters are compile-time values, and calling it evaluates the function during compilation:

```chl
comptime int add(int lhs, int rhs) {
    return lhs + rhs;
}
```

Comptime functions may also be templated or associated with a namespace using the syntax described in the preceding chapters.

## Type Arguments

Instead of supporting generic types via templates, Chloro treats types as values in compile time environments. As such, types are passed as values:

```chl
T add(comptime @type T, T lhs, T rhs) {
    return lhs + rhs;
}
```

Note that @type must be used in comptime contexts, either a comptime function or a non-comptime function with a comptime marker on the parameter.

Comptime functions also support returning comptime types like @type, and as such the canonical way to produce types generic over certain comptime arguments is via a comptime function:

```chl
@type vec(comptime @type T) {
    return struct : @nodrop {
        T* data;
        usize length;
        usize capacity;
    };
}
```

enabling not only varying members based on provided arguments, but also the type shape itself.

## Staged Expressions

The syntax `expr T` denotes a staged expression that will produce a runtime value of type `T`. It is not a compile-time-known `T`, and the comptime function cannot inspect its eventual runtime value. Instead, the function can place the expression is used for codegen, acting as a 'frozen' expression which can be inserted and manipulated as needed to enable richer code generation. For instance, Rust's `?` operator, which serves to return None from a optional-returning function if its operand is none, allowing for a concise and safe unwrap, can be neatly reimplemented in Chloro using a comptime function and staged expressions like so:

```chl
comptime expr T opt::try(expr opt<T> this) {
    return emit match (move this) {
        some(auto val) => val;
        none => return _::none();
    };
}
```

`emit` quotes its operand as a staged expression. It binds after calls, member access, and indexing, and before infix operators. Use parentheses or `emit $` to quote a larger expression.

```chl
emit values[index]            // Quote the indexed element
emit (value + 1)              // Quote the sum
emit $ value |> f() |> g()    // Quote the whole pipeline
```

`emit $` extends to the current expression delimiter. For example, `combine(emit $ a + b, emit c)` passes two staged arguments. A quote can be passed to a staged parameter or used inside another quote. Using `emit` directly where ordinary runtime code expects a value is an error.

A pipe to a staged parameter can quote its input automatically. The example above can be invoked like so:

```chl
std::opt<int> parse_integer(const str ref* input) { ... }

int i = parse_integer(string)
    |> std::opt::try();
```

For a more technical explanation, expressions are lowered eagerly to derive their value-producing semantic instructions which are implicitly inserted into the function body. 'emit' defers this, allowing the compiler to lower the expression and store its semantic instructions separately in a 'templated'-like form, only inserted into the function body at materialization point -- i.e. where the compiler lowers a staged expression, either through a variable reference or directly as an rvalue. This enables staged expressions to defer things like the target of a break/continue expression as well so that it properly aligns with the context in which the instructions are inserted.

In the future, runtime functions will be able to store comptime variables and as such will need to use the 'emit' operator to stage the initialization rather than evaluate it directly to a value. This however is to-be-implemented.

## Block Expressions

The syntax `.{ ... }` creates a block in a position where Chloro expects an expression. They are semantically identical to standard blocks, however in places where an expression value is expected, the dot-prefix is used to parse the subsequent expression as a block rather than an initializer list. This syntax proves useful when you want to pass a staged implementation block to a comptime function:

```chl
comptime expr T if_then(bool condition, expr void proc) {
    if (condition) proc;
}

if_then(cond, .{ printf("Condition was true!"); });
```

## Closures and staged callbacks

An ordinary closure such as `|int value| => value * 2` has a runtime function signature. It can also be evaluated at compile time when its body and arguments satisfy the `constexpr` rules. A staged callback can accept that function through eta expansion, which emits a runtime call.

```chl
stream |> std::pull_stream::map(|auto value| => value * 2);
```

The parameter type is inferred from the callback context. Bare `auto` binds a value, and `auto&` binds a reference. Use a lifted annotation when the closure should receive code and control where it is spliced. The arrow returns the result of its body, and `emit` explicitly constructs code.

```chl
stream |> std::pull_stream::map(|^auto value| => emit (value * 2));
```

## Continuations with `then`

The `then` body quotes the remaining statements of the nearest enclosing block. An intervening parenthesized expression, argument list, subscript, or initializer stops the search for that block.

```chl
resource_handle |> with_resource() <| |^auto resource| then

action1(resource);
action2(resource);
```

The above code snippet would be equivalent to:

```chl
resource_handle |> with_resource() <| |^auto resource| => emit .{
    action1(resource);
    action2(resource);
};
```

The main use-case for the 'then' keyword is to avoid excess indentation. If the example say was:

```chl
resource_handle1 |> with_resource() <| |^auto resource1| then
resource_handle2 |> with_resource() <| |^auto resource2| then
resource_handle3 |> with_resource() <| |^auto resource3| then

action1(resource1, resource2);
action2(resource3, resource1);
action3(resource2, resource3);
```

Trying to desugar this into its indented form would thus contain 3 layers of nested block contexts, which can quickly hinder the readability
of the code, especially for what is a rather common idiom in the language.
