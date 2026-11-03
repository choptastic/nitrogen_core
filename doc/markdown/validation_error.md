<!-- dash: #validation_error | Action | ###:Section -->

## Validation Error Action - #validation_error{}

Displays a validation error next to a field from the **server**. Use it when
the check cannot be done in the browser - a uniqueness constraint, a permission
check, a value that depends on something only the server knows.

The message is shown through the same machinery the client-side validators
use (`Nitrogen.$validation_error/3`), so a server error looks exactly like a
client-side one and is cleared the same way.

### Usage

```erlang
event(save) ->
    Email = wf:to_list(wf:q(email)),
    case accounts:email_taken(Email) of
        true ->
            wf:wire(email, #validation_error{
                text="That email is already registered",
                attach_to=email
            });
        false ->
            save_account(Email)
    end.
```

An error attached to a *different* node than the one being validated:

```erlang
#validation_error{target=password, attach_to=password_hint, text="Too short"}
```

### Attributes

- `text` (text) - the message to show.
- `attach_to` (id) - the element the message is anchored next to. Optional;
  when it is blank the message attaches to `target`.
- `target` (id) - the field being validated (a base action attribute).

### Clearing errors

A server error is cleared like any other: `#clear_validation{}` on the field,
or the next successful postback for that field.

### See Also

- [Validators](validators.md)
- [`#clear_validation{}`](clear_validation.md)
- [`#validate{}`](validate.md)
- [base action](action_base.md)
