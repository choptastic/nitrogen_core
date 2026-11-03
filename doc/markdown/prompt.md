<!-- dash: #prompt | Action | ###:Section -->

## Prompt Action - `#prompt{}`

Asks the user for a value (or a handful of values) before continuing. It comes
in two shapes:

- `basic=true` - a plain JavaScript `window.prompt()`. One field, no styling,
  and script execution halts while it is on screen.
- the default - a [`#modal{}`](modal.md) containing a
  [`#quickform{}`](quickform.md). Any number of fields, styled by the site, and
  the modal handler's own look and feel.

Either way, when the user confirms, Nitrogen calls `prompt_event/2` on the page
(or on `delegate`) with the tag and the values.

### Basic usage

```erlang
wf:wire(ask_name, #prompt{
    text="What is your name?",
    default="Leeloo Dallas Multipass",
    tag=ask_name,
    basic=true
})
```

and in the page:

```erlang
prompt_event(ask_name, Values) ->
    %% basic prompts have one generated field id
    Name = hd(Values),
    wf:update(greeting, #p{text="Hello " ++ wf:to_list(Name)}),
    true.
```

With `basic=true` the only field is Nitrogen's own generated id, so for
anything you need to read by name use the modal form below.

### Modal usage (one field)

```erlang
wf:wire(ask_name, #prompt{
    title_text="Your name",
    text="Tell us your name to continue",
    fields=[{name, "Name"}],
    default=[{name, "Sarah Connor"}],
    ok_text="Continue",
    tag=ask_name
}).
```

```erlang
prompt_event(ask_name, Values) ->
    Name = proplists:get_value(name, Values),
    ...
    true.
```

### Modal usage (several fields)

```erlang
Fields = [
    {first_name, "First Name"},
    {last_name, "Last Name"},
    {email, "Email"}
],
Defaults = [{first_name, "Sonya"}, {last_name, "Blade"}, {email, ""}],

wf:wire(ask_user, #prompt{
    title_text="Your information",
    text="Tell us a little about yourself",
    fields=Fields,
    default=Defaults,
    ok_text="Continue",
    tag=ask_user
}).
```

`fields` is processed exactly like the `fields` attribute of
[`#quickform{}`](quickform.md), and `default` like its `data` attribute.

### The callback

```erlang
prompt_event(Tag, Values) -> true | false | {false, Reason}.
```

- `Tag` is the `tag` attribute.
- `Values` is a proplist of `{FieldId, Value}` for every field in the form
  (in the `basic` case, the single generated field).
- Return `true` to close the modal, `false` to leave it open with no message,
  or `{false, Reason}` to leave it open and show `Reason` in an alert - the
  usual way to say "that email is already taken" without losing the input.

Returning anything else leaves the modal open.

### Attributes

- `tag` (term) - identifies the prompt in `prompt_event/2`.
- `basic` (boolean) - use `window.prompt()` instead of a modal (default
  `false`).
- `fields` (list) - the fields to ask for, in `#quickform{}` form.
- `default` (string or list) - the default value(s); a string for `basic`, a
  proplist/quickform-style list for the modal form.
- `delegate` (module) - the module that receives `prompt_event/2`. Defaults to
  the page module.
- `vessel` (id) - restrict the postback to that container (see
  [Vessels](vessel.md)).
- `text` (text), `body` (elements) - the prompt's message.
- `title_text` (text), `title_body` (elements) - the modal's title.
- `ok_text` (text), `ok_body` (elements) - the confirm button. Defaults to
  `"OK"` when neither is given.
- `close_text` (text), `close_body` (elements) - the cancel button. Defaults to
  `"Cancel"`, to match `window.prompt()`.
- `buttons` (list) - extra or replacement buttons: `#button{}` elements, or
  `{Text, Tag}` / `{Text, Tag, Delegate}` shortcuts. When you supply your own
  buttons and no `tag`, no default OK button is created.
- `show_close_button` (boolean) - show the modal's close (default `true`).
- `options` (term) - passed to the modal handler.

### Notes

- The modal form is a `#modal{}` underneath, so `modal_handler` configuration
  applies to it.
- The prompt's values are checked only by what you do in `prompt_event/2`;
  there is no per-field validator support here. Return `{false, Reason}` when
  the input is not acceptable.
- Because a prompt is a postback of its own, `wf:q/1` inside
  `prompt_event/2` sees the prompt's fields, not the page form's.

### See Also

- [`#confirm{}`](confirm.md)
- [`#modal{}`](modal.md)
- [`#quickform{}`](quickform.md)
- [modal handler](modal_handler.md)
- [base action](action_base.md)
- [External: `window.prompt()`](https://developer.mozilla.org/en-US/docs/Web/API/Window/prompt)
