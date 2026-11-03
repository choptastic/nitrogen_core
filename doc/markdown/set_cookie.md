<!-- dash: #set_cookie | Action | ###:Section -->

## Set Cookie Action - #set_cookie{}

Sets a cookie in the browser as part of a response - useful for things the
client should remember without a server round trip (a dismissed notice, a
column layout).

### Usage

```erlang
#button{
    text="Use the compact view",
    actions=#set_cookie{cookie=layout, value=compact, minutes_to_live=525600}
}
```

With `wf:wire/2`:

```erlang
wf:wire(dismiss, #click{
    actions=#set_cookie{cookie=notice_dismissed, value=true, minutes_to_live=1440}
}).
```

### Attributes

- `cookie` (atom or text) - the cookie name.
- `value` (atom or text) - the cookie value.
- `path` (text) - default `"/"`.
- `minutes_to_live` (integer) - lifetime in minutes, default `20`.

### What is actually sent

The action becomes a JavaScript call
(`Nitrogen.$set_cookie(Cookie, Value, Path, Minutes)`), so **only `cookie`,
`value`, `path` and `minutes_to_live` reach the browser**. The record also has
`domain`, `secure`, `http_only` and `same_site` fields, but they are not
applied by this action.

For a cookie that needs `HttpOnly`, `Secure` or `SameSite`, set it on the
server instead - `wf:cookie/2,3,4` writes a `Set-Cookie` header and takes
those options:

```erlang
wf:cookie(session_hint, "abc", [{http_only, true}, {secure, true}, {same_site, strict}]).
```

### See Also

- [`wf:cookie/2,3,4`](api.md#wf_cookie)
- [Cookies and sessions](state.md)
- [base action](action_base.md)
