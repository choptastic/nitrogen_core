<!-- dash: #function_el | Element | ###:Section -->

## Function Element - #function_el{}

Renders whatever an Erlang fun returns. It is the element form of "compute the
body at render time", for markup that depends on page state, a database lookup
or a helper module - without the page module having to know the shape ahead of
time.

### Usage

```erlang
#function_el{function=fun() -> #p{text="Rendered by a function"} end}
```

The fun may return anything a body accepts: an element, a list of elements, a
string, a binary, or a mix.

A list of funs is tried in order, and the first one that returns something
other than `undefined` is used. That is a neat way to express fallbacks:

```erlang
#function_el{
    function=[
        fun() -> quicktext:get(page_intro) end,   %% preferred source
        fun() -> #p{text="Welcome."} end          %% fallback
    ]
}
```

### Attributes

- `function` (fun/0 or `[fun/0]`) - a fun returning a body, or a list of such
  funs tried in order until one returns a value that is not `undefined`.
  Defaults to `fun() -> [] end` (renders nothing).
- the usual element base attributes (`id`, `class`, `style`, `anchor`, …); they
  apply to the wrapper, not to the returned body.

### Notes

- The fun runs on the server during rendering. A fun that raises takes the
  page down with it - guard the lookup and return `undefined` to fall through
  to the next fun in the list.
- Because the element is resolved at render time, it cannot be updated in
  place later with `wf:update/2` on the returned body's elements; give the
  body its own ids if it needs to be updated.
- `#template{}` uses this element internally to turn template callbacks into
  elements.

### See Also

- [Template](template.md)
- [base element](element_base.md)
