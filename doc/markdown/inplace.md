<!-- dash: #inplace | Element | ###:Section -->



## General In-Place Element - #inplace {}

  The inplace element creates a view element that the user can edit in place.

  The user clicks on the view element, and it is replaced with an edit
  element, an OK button, and a Cancel button. 

  If the user clicks OK, a callback is issued to the delegate module
  so that it can save the new value.

### Usage

```erlang
   #inplace { id=textbox1, text="Some text.", view=#span{}, edit=#textbox{} }.

   #inplace { id=textbox2, text="", view=#image{}, edit=#textbox{} }.

   Dropdown = #dropdown{options=[#option{value="option1", text="Option 1"},
                                 #option{value="option2", text="Option 2"},
                                 #option{value="option3", text="Option 3"} ]},
   #inplace { id=textbox3, text="option2", view=Dropdown#dropdown{actions=#disable{}}, edit=Dropdown }.

```

### Attributes

   * `view` (Erlang term) - View element.

   * `edit` (Erlang term) - Edit element.

   * `text` (string) - Set the view element's contents.

 *  start_mode - (/Atom/, 'edit' or 'view') :: Set whether the textbox should start in edit mode or view mode.

   * `tag` (Erlang term) - See the delegate attribute for details.

   * `delegate` (Atom) - Name of the module to call inplace_event(Tag, Value).

   * `hover_text` (string) - Tooltip shown while hovering the view element.
     Defaults to `"Click to edit"`.

   * `replace_id` (term) - The token inside `view`/`edit` that is replaced with
     the element's generated id. Defaults to `'##'`.

   * `replace_value` (term) - The token inside `view`/`edit` that is replaced
     with the current value. Defaults to `'$$'`.

   `view` and `edit` accept an element, a list of elements, **or a fun of
   arity 2** `fun(ID, Value) -> body()`. The fun form is the escape hatch for a
   view or editor that needs the element's id or its current value in more than
   one place:

```erlang
#inplace{
    tag=name,
    text="Jesse",
    view=fun(Id, Val) -> #span{id=Id, text=Val} end,
    edit=fun(Id, Val) -> #textbox{id=Id, text=Val} end
}
```

### Callbacks

 *  inplace_event(Tag, Value) :: Called when the user presses the OK button.
	Tag is specified in the 'tag' attribute, above.  Value is the current value
	of the textbox. This callback function should process the value as
	necessary, and must return either the value itself, or a new value that will
	be sent back to the page and set as the value of the textbox.

### See Also

 *  [base element](./element_base.md)

 *  [inplace_textarea element](./inplace_textarea.md)

 *  [inplace_textbox element](./inplace_textbox.md)
