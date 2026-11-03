<!-- dash: ?PRINT | Macro | ###:Section -->

## `?PRINT` macro

Prints a value to the Erlang log, together with the process, module and line it
was called from. It is a debugging aid, not a logging API - it is compiled in
unconditionally, so remove the calls you do not want to keep.

### Usage

```erlang
Value = compute_something(),
?PRINT(Value).
```

The output names the expression as well as the value:

```
DEBUG: <0.312.0>
my_module:42
  Value
  {ok,[1,2,3]}
```

A formatted variant:

```erlang
?PRINT("User ~p logged in from ~s", [UserId, Address]).
```

### Definition

`?PRINT/1` and `?PRINT/2` are defined in `wf.hrl`. When `logger.hrl` has
already been included (the `LOGGER_HRL` guard), the macros use
`?LOG_INFO/2` from `logger.hrl`; otherwise they use
`error_logger:info_msg/2`. Both land in the standard log.

### Notes

- Compare with `wf:info/1,2`, which is the framework's own logging call and can
  be redirected by a log handler.
- For a "here I am" marker, `?DEBUG` is shorter.

### See Also

- [`?DEBUG`](debug.md)
- [`?WF_LOG`](wf_log.md)
- [Logging](log.md)
