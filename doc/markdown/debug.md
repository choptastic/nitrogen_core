<!-- dash: ?DEBUG | Macro | ###:Section -->

## `?DEBUG` macro

Prints the current module and line number to the Erlang log. It is the
shortest way to answer "is this clause being reached?".

### Usage

```erlang
event(save) ->
    ?DEBUG,
    save(wf:q(field)).
```

Output:

```
DEBUG: my_module:17
```

### Definition

`?DEBUG` is defined in `wf.hrl` as an `error_logger:info_msg/2` call (or
`?LOG_INFO/2` when `logger.hrl` is already included). It takes no arguments and
always evaluates to `ok`, so it can be dropped into an action list.

### Notes

- It is a compile-time macro with no runtime guard: remove the calls before
  shipping, or the log will fill up.
- To print a value as well, use [`?PRINT`](print.md); to log at runtime with the
  framework's log handler, use [`?WF_LOG`](wf_log.md).

### See Also

- [`?PRINT`](print.md)
- [`?WF_LOG`](wf_log.md)
- [Logging](log.md)
