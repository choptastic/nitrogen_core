<!-- dash: #buttonize | Action | ###:Section -->

## Buttonize Action - #buttonize{}

Makes any element *look* like a button: while the pointer is over it the
element gets a `hover` class, and while the mouse button is held down it gets a
`clicked` class. Nothing is posted to the server and no state changes - this is
purely the visual feedback a user expects from something clickable.

### Usage

On the element itself:

```erlang
#panel{
    id=my_tile,
    class=tile,
    body="Click me",
    actions=[#buttonize{}, #click{postback=picked}]
}
```

Or wired to an existing element after the fact:

```erlang
wf:wire(my_tile, #buttonize{}).
```

### How it works

The action renders four client-side events:

| event | effect |
| --- | --- |
| `mouseover` | `#add_class{class=hover}` |
| `mouseout` | `#remove_class{class=hover}` |
| `mousedown` | `#add_class{class=clicked}` |
| `mouseup` | `#remove_class{class=clicked}` |

### Attributes

`#buttonize{}` has no attributes of its own; it carries the base action
attributes (`anchor`, `trigger`, `target`, `actions`, `delay`).

### Styling

The two classes are fixed names, so the page (or the framework stylesheet)
decides what they look like:

```css
.tile.hover   { background: #eef2f8; }
.tile.clicked { background: #dde4ee; }
```

`#buttonize{}` adds the classes; it does not make the element respond to
clicks. Pair it with `#click{}`, a `postback`, or a `#link{}` for that.

### See Also

- [`#add_class{}`](add_class.md) / [`#remove_class{}`](remove_class.md)
- [Element wiring (`#wire{}`)](wire.md)
- [base action](action_base.md)
