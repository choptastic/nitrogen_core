<!-- dash: Safe Conversions | Guide | ###:Section -->

## Safe conversions: `wf:to_*` with a default

Nitrogen's conversion helpers have a two-argument form that returns a default
instead of raising when the value cannot be converted. Use them for user input,
config values and anything else that arrives from outside the program.

```erlang
%% Raises badarg
N = wf:to_integer("abc").

%% Returns -1 instead
N = wf:to_integer("abc", -1).
```

### The functions

| function                       | returns                  |
| ------------------------------ | ------------------------ |
| `wf:to_integer(Term, Default)` | an integer, or `Default` |
| `wf:to_float(Term, Default)`   | a float, or `Default`    |
| `wf:to_list(Term, Default)`    | a string, or `Default`   |
| `wf:to_binary(Term, Default)`  | a binary, or `Default`   |
| `wf:to_atom(Term, Default)`    | an atom, or `Default`    |

Each is the one-argument function wrapped in `?WF_SAFE/2`, so behaviour on
valid input is identical to the unsafe version.

```erlang
wf:to_integer("42")        %% 42
wf:to_integer("abc")       %% ** exception error: bad argument
wf:to_integer("abc", 0)    %% 0

wf:to_float("1.5", 0.0)    %% 1.5
wf:to_list(<<"hi">>, "-")  %% "hi"
wf:to_binary(345, <<>>)    %% <<"345">>
```

### Rolling your own

`?WF_SAFE/2` is the macro the helpers use, and is public in `wf.hrl`:

```erlang
-define(WF_SAFE(Exp, Default), (try Exp catch _:_ -> Default end)).
-define(WF_SAFE(Exp), ?WF_SAFE(Exp, undefined)).
```

```erlang
Port = ?WF_SAFE(list_to_integer(os:getenv("PORT")), 8080),
```

It catches _every_ exception class (`throw`, `error`, `exit`), which is what
you want for parsing input and not what you want around a computation whose
failure should be visible.

### Notes

- `wf:to_atom/2` is still `list_to_atom/1` under the hood: it creates atoms.
  For user-supplied values prefer `binary_to_existing_atom/2` or a lookup
  table, or a typo in a URL will grow the atom table.
- Only the conversion helpers have a default-taking variant. There is no
  general "safe" wrapper for the rest of `wf:`; wrap the call in `?WF_SAFE/2`
  when you need one.

### See Also

- [`wf:to_integer/1`, `wf:to_list/1` and friends](api.md#convenience-functions)
- [`?WF_SAFE` and other macros](api.md#macros)
