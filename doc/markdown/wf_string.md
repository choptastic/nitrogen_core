<!-- dash: ?WF_STRING | Macro | ###:Section -->

## `?WF_STRING` and `?IS_STRING` macros

Guard-safe tests for "is this a string, in the sense that Nitrogen means?".

A Nitrogen _string_ is a non-empty list whose first element is an integer - the
classic Erlang string - as opposed to an iolist, a binary, or a list of
elements. `?IS_STRING` is an alias for `?WF_STRING`.

### Usage

```erlang
-spec label(text()) -> text().
label(Text) when ?WF_STRING(Text) ->
    Text;
label(Text) ->
    wf:to_list(Text).
```

Because they expand to guard expressions they can be used in guard position:

```erlang
render(Value) when ?IS_STRING(Value) -> #span{text=Value};
render(Value) -> #span{text=wf:to_unicode_list(Value)}.
```

### Definition

```erlang
-define(WF_STRING(Term),
    (is_list(Term) andalso Term /= [] andalso is_integer(hd(Term)))).
-define(IS_STRING(Term), ?WF_STRING(Term)).
```

### What they do not cover

- Binaries (`<<"text">>`) are not strings by this test - use
  `is_binary/1`, or `wf:to_unicode_list/1` first.
- A charlist that starts with a nested list (`[[$a]]`) is not a string.
- The empty list is not a string.

### See Also

- [`?WF_BLANK`](wf_blank.md)
- [`wf:to_list/1`, `wf:to_binary/1`](api.md)
