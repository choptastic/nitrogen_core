<!-- dash: ?WF_BLANK | Macro | ###:Section -->

## `?WF_BLANK` macro

Guard-safe test for "nothing useful here": `undefined`, the empty string, or the
empty binary. It is the test Nitrogen itself uses when deciding whether an
attribute was supplied.

```erlang
-define(WF_BLANK(X), (X==undefined orelse X=="" orelse X==<<>>)).
```

### Usage

```erlang
height(Record) when ?WF_BLANK(Record#panel.height) ->
    "auto";
height(Record) ->
    wf:to_list(Record#panel.height).
```

It expands to an expression built from `==`, so it works in guards:

```erlang
render(Text) when ?WF_BLANK(Text) -> [];
render(Text) -> #p{text=Text}.
```

### What counts as blank

| value       | blank?                  |
| ----------- | ----------------------- |
| `undefined` | yes                     |
| `""`        | yes                     |
| `<<>>`      | yes                     |
| `[]`        | yes (it is `""`)        |
| `" "`       | no - a space is a value |
| `0`         | no                      |
| `false`     | no                      |
| `<<"x">>`   | no                      |

### Notes

- The comparison uses `==`, not `=:=`, so `0 == 0.0` style coercion applies to
  the values being compared; for these three cases that makes no difference.

### See Also

- [`?WF_STRING`](wf_string.md)
- [base element](element_base.md)
