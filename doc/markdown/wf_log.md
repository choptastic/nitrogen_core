<!-- dash: ?WF_LOG | Macro | ###:Section -->

## `?WF_LOG` macro

Logs a formatted message from anywhere in a page, element or action.

### Usage

```erlang
?WF_LOG("Saving user ~p from ~s", [UserId, Address]).
```

### Definition

In `wf.hrl`:

```erlang
-define(WF_LOG(Msg, Args), error_logger:info_msg(Msg, Args)).
```

When `logger.hrl` has already been included (the `LOGGER_HRL` guard exists to
avoid redefining OTP's own `?LOG` macro), it becomes
`?LOG_INFO(Msg, Args)` instead, so the message goes through `logger`.

### Notes

- The message is a `io:format/2` format string plus arguments - it is not
  evaluated if logging is filtered out.
- This is a compile-time macro. `wf:info/1,2` is the runtime equivalent and
  can be redirected by a log handler; see [Logging](log.md).
- `?PRINT` is for dumping a term while debugging; `?WF_LOG` is for messages
  you mean to keep.

### See Also

- [`wf:info/1,2`](api.md)
- [`?PRINT`](print.md)
- [Log handler](log.md)
