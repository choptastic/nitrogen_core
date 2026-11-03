<!-- dash: #tiptap | Element | ###:Section -->

## Tiptap Editor Element - #tiptap{}

A rich text editor with a Markdown and an HTML mode, backed by
[Tiptap](https://tiptap.dev) (ProseMirror) and Tiptap's Markdown extension.

The element renders the editor's mount point, a toolbar, and a hidden field
that carries the document. The value is read back like any other form field:

```erlang
#tiptap{id=body, format=markdown, text="# Hello"},
```

then, in the postback:

```erlang
event(save) ->
    Markdown = wf:q(body),
    ...
```

`format` decides what the hidden field holds - `markdown` for CommonMark/GFM,
or `html` for the editor's rendered HTML. Whichever you choose, store that and
render it on the server; the editor's internal document model (Tiptap JSON) is
never sent.

### Usage

Markdown (the default):

```erlang
#tiptap{
    id=article_body,
    format=markdown,
    text="# Title\n\nSome **bold** text.\n\n- a list\n- of items",
    placeholder="Write the article...",
    height="18em"
}
```

HTML:

```erlang
#tiptap{
    id=article_body,
    format=html,
    text="<h1>Title</h1><p>Some <strong>bold</strong> text.</p>"
}
```

A smaller toolbar:

```erlang
#tiptap{id=notes, toolbar=minimal, height="6em"}
```

Seeding the editor from a postback, or clearing it:

```erlang
event(load) ->
    wf:set(article_body, "# Loaded from the database").

event(clear) ->
    wf:set(article_body, "").
```

`wf:set/2` on the hidden field is enough: the editor picks the value up when it
is (re)initialized, which happens automatically for any `#tiptap{}` that lands
on the page through `wf:update`, `wf:insert_bottom` and friends.

### Attributes

- `text` (text) - the initial document, written in `format`. Defaults to `""`.
- `format` (atom) - what the hidden field carries:
  - `markdown` (default) - CommonMark/GFM.
  - `html` - HTML.
- `placeholder` (text) - placeholder shown while the document is empty.
- `height` (text) - height of the editing surface. Defaults to `"12em"`.
- `editable` (boolean) - whether the document can be edited. Defaults to
  `true`; a read-only editor still shows the toolbar unless `toolbar=none`.
- `toolbar` (atom or list) - which buttons to render:
  - `default` - bold, italic, underline, strike, code, H2, H3, bulleted and
    numbered lists, block quote, code block, horizontal rule, link, undo, redo.
  - `minimal` - bold, italic, link.
  - `none` - no toolbar at all.
  - a list of command atoms, e.g. `[bold, italic, link, undo]`. The available
    commands are the ones in the default toolbar: `bold`, `italic`,
    `underline`, `strike`, `code`, `heading2`, `heading3`, `bullet_list`,
    `ordered_list`, `blockquote`, `code_block`, `horizontal_rule`, `link`,
    `undo`, `redo`.
- `class`, `style`, `title`, `role`, `aria`, `data_fields` - the usual element
  base attributes; they are applied to the panel wrapping the editor.
- `id` - the form field name. The hidden input that posts the document uses
  this id, so `wf:q(Id)` is how the page reads it.

### The value that gets posted

The editor is client-side, so the element does two things to make the value
behave like an ordinary field:

- every change is written into the hidden input as it happens, and
- the document is written into the hidden input again before any postback.

That means a postback triggered from anywhere on the page - a button, a
`#validate`, a dropdown's change event - always carries the current document,
not the one the page was rendered with.

### Styling

The element ships `tiptap.css`, which is deliberately plain: a bordered box, a
light toolbar, prose spacing in the editing surface. Everything is classed so a
site can restyle it:

- `.tiptap` - the panel around the whole editor (`tiptap--markdown` or
  `tiptap--html` is added by `format`).
- `.tiptap_toolbar` - the button bar.
- `.tiptap_button` - one toolbar button; `.tiptap_button_active` while its
  mark is active at the cursor.
- `.tiptap_surface` - the scrolling box.
- `.tiptap_content` - the ProseMirror content element.

### Notes

- The editor is bundled: `priv/www/tiptap.js` is built from `priv/tiptap/`
  (Tiptap, ProseMirror and the Markdown extension) and loaded with a plain
  `<script>`. Rebuild it with `priv/tiptap/build.sh` after changing the bundle
  inputs or bumping Tiptap; `node_modules` is not shipped.
- Markdown output is a serialization of the document, so it normalizes what it
  writes: list markers and emphasis markers may change spelling, and attributes
  with no Markdown equivalent (text alignment, colors) are dropped. HTML output
  keeps everything the schema renders. If the document must round-trip exactly,
  use `format=html`.
- The HTML is not sanitized by the element. Sanitize server-side before
  rendering or storing it if untrusted authors can write to it.
- Page code can drive an editor through the script API:
  `Nitrogen.$tiptap('article_body')` (the Tiptap editor instance),
  `Nitrogen.$tiptap_get('article_body', 'markdown')`, and
  `Nitrogen.$tiptap_set('article_body', '# New', 'markdown')`.

### See Also

- [Demo: Tiptap Editor](/demos/tiptap)
- [base element](./element_base.md)
- [Upload](./upload.md)
