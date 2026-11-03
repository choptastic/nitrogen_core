<!-- dash: #wire | Action | ###:Section -->

## Wire Action - #wire{}

Wires a Nitrogen action onto a DOM event. `wf:wire/2`, `wf:wire/3`,
`wf:eager/2`, `wf:defer/2` and the `actions` attribute of an element all end up
here; `#wire{}` itself is mostly used when you want to build the wiring as
data.

### Usage

The everyday form:

```erlang
wf:wire(my_button, #click{postback=submit}).
```

Wiring to a specific DOM event:

```erlang
wf:wire(my_panel, #event{type=mouseover, actions=#add_class{class=hover}}).
```

Several actions on the same event:

```erlang
#panel{
    id=card,
    actions=#event{
        type=click,
        actions=[#toggle_class{class=[open]}, #set_value{value="clicked"}]
    }
}
```

Deferred wiring - runs after the rest of the postback's script:

```erlang
wf:defer(placeholder, #set_value{value="Loaded"}).
```

### Attributes

`#wire{}` has no attributes of its own beyond the base action attributes:

- `anchor` - the element the event is attached to (the "trigger").
- `trigger` - defaults to the anchor.
- `target` - the element the actions operate on; defaults to the anchor.
- `actions` - a single action or a list of actions to run.

### Priorities

Every action can be wired at one of three priorities - `eager`, `normal` (the
default) or `defer` - which decide the order the resulting JavaScript runs in
within a single response. `wf:eager/2` and `wf:defer/2` are the shorthand.

### Notes

- `#wire{}` is an internal action; prefer `wf:wire/2,3` or an element's
  `actions=#event{}` in page code.
- An action that does not set its own `anchor`, `trigger` or `target` inherits
  them from the wire that carries it, which is why
  `wf:wire(button, #click{})` is enough.

### See Also

- [`#event{}`](bind.md)
- [`#click{}`](click.md)
- [Actions](actions.md)
- [base action](action_base.md)
