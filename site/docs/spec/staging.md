---
title: Staging
description: Quoted code, contextuality, callbacks and control flow.
---

# Staging

## Quotation

```chl
comptime ^int add(^int a, ^int b) => emit (a + b);
int value = 3;
int result = add(emit value, emit 2);
```

`^T` represents code producing `T`. `emit expression` quotes an expression and `emit .{ ... }` quotes a block. A staged argument can be forwarded directly to another staged parameter. A compile-time consumer requiring `T` can force independent staged code when evaluation succeeds.

## Contextuality

```chl
comptime -^int constant() => -emit 42;
comptime ^int identity(^int value) => value;
comptime -type Pure(-type T) => T;
comptime +type lifted(+type T) => ^T;
```

`-^T` denotes independent code and `+^T` contextual code. `-type` and `+type` apply the corresponding constraint to type values. Bare `^T` and `type` allow contextuality to be determined by the surrounding signature and arguments. `-emit` explicitly creates independent code and `+emit` contextual code.

Independent code cannot depend on a caller's runtime context. A contextual code value may depend on that context. Independent code can be used where contextual code is accepted. The reverse narrowing is rejected, even if a particular caller supplied independent code.

```chl
comptime -^int literal() => -emit 42;
comptime int force(-^int value) => value;
comptime int answer = force(literal());
```

Forcing also requires the quoted computation to be evaluable at compile time. A contextual signature does not promise that property.

:::caution[Compiler behavior]
`comptime -^int narrow(^int code) => code;` is rejected because the signature permits contextual code. `comptime int force(^int code) => code;` is likewise rejected even when a caller passes `emit 7`. `-emit` cannot capture a contextual staged parameter.
:::

## Callbacks and reification

```chl
comptime ^void each(type T = _, ^T a, ^T b, fn callback(^T) -> ^void)
    => emit .{ callback(a); callback(b); };

fn* difference(int, int) -> int =
    @reify(fn(int, int) -> int, |auto a, auto b| => a - b);
```

Staged callbacks accept and return code. `@reify` forms a runtime function from suitable staged code or a capture-free callback.

## Control and continuations

```chl
comptime ^void with_value(^int value, fn proc(^int) -> ^void)
    => emit .{ proc(value); };

with_value(emit 3) <| |^auto value| => emit consume(value);
```

Postfix `!` permits staged control flow to escape into the caller. `then` supplies the following continuation as a callback body.

```chl
with_trace(emit source)! <| |^auto& value| then
return value + 1;
```

The continuation may leave its enclosing function when the staged call permits that escape. Deferred actions in exited scopes still run.
