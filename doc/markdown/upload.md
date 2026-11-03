<!-- dash: #upload | Element | ###:Section -->

## Upload Element - #upload{}

A file upload control: a file input (plus an optional upload button), with
optional drag-and-drop, multiple files and a progress bar.

The upload itself is a separate form posting to the server; when it finishes,
Nitrogen posts back into the page so the page module can handle the file. That
is why an upload takes two callbacks, `start_upload_event/1` and
`finish_upload_event/4`.

### Usage

```erlang
#upload{
    id=file_upload,
    delegate=?MODULE,
    tag=avatar,
    file_text="Choose an avatar",
    button_text="Upload"
}
```

and in the page:

```erlang
start_upload_event(avatar) ->
    wf:update(status, #p{text="Uploading..."}).

finish_upload_event(avatar, OriginalName, TempFile, _Node) ->
    %% TempFile is a path to the uploaded file; move it before the request ends.
    {ok, _} = file:copy(TempFile, "/srv/app/uploads/" ++ OriginalName),
    wf:update(status, #p{text="Uploaded " ++ OriginalName}).
```

Several files at once:

```erlang
#upload{
    id=photos,
    delegate=?MODULE,
    tag=photos,
    multiple=true,
    droppable=true,
    droppable_text="Drop photos here",
    overall_progress=true
}
```

### Attributes

- `delegate` (module) - the module whose `start_upload_event/1` and
  `finish_upload_event/4` are called. Defaults to the page module.
- `tag` (term) - passed to both callbacks, so one page can have several
  uploads.
- `show_button` (boolean) - show the upload button (default `true`).
- `file_text` (text) - text next to the file input (default `"Select file"`).
- `button_text` (text) - upload button label (default `"Upload"`).
- `button_class` (class) - classes for the button.
- `droppable` (boolean) - accept dropped files (default `false`).
- `droppable_text` (text) - text shown in the drop area.
- `multiple` (boolean) - allow selecting more than one file (default `false`).
- `overall_progress` (`boolean() | auto`) - show the combined progress bar.
  `auto` (the default) shows it when `multiple` is true.

### Callbacks

```erlang
start_upload_event(Tag) -> term().
finish_upload_event(Tag, OriginalName, TempFile, Node) -> term().
```

`TempFile` is a path on the server's filesystem, and `Node` names the node that
received it (uploads can land on any node). Copy or move the file inside
`finish_upload_event/4`; the temporary copy is not kept.

### Notes

- The upload is a separate multipart POST, parsed by SimpleBridge; the page
  sees the result through the follow-up postback, so the page keeps its state.
- Validation of file type or size is the page's job: check the extension and
  size in `finish_upload_event/4` before moving the file.

### See Also

- [Demo: File Uploading](/demos/upload)
- [RESTful Upload](restful_upload.md)
- [base element](element_base.md)
