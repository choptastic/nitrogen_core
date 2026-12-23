% vim: sw=4 ts=4 et ft=erlang
% Nitrogen Web Framework for Erlang
% Copyright (c) 2008-2010 Rusty Klophaus
% See MIT-LICENSE for licensing information.

-module (element_button).
-include("wf.hrl").
-export([
    reflect/0,
    render_element/1
]).

-spec reflect() -> [atom()].
reflect() -> record_info(fields, button).

-spec render_element(#button{}) -> body().
render_element(Record) ->
    ID = Record#button.id,
    Anchor = Record#button.anchor,
    case Record#button.postback of
        undefined -> ignore;
        Postback ->
            wf:wire(Anchor, #event {
                type=click,
                validation_group=ID,
                postback=Postback,
                vessel=Record#button.vessel,
                handle_invalid=Record#button.handle_invalid,
                on_invalid=Record#button.on_invalid,
                delegate=Record#button.delegate
            })
    end,

	case Record#button.click of
		undefined -> ignore;
		ClickActions -> wf:wire(Anchor, #event { type=click, actions=ClickActions })
	end,

    action_event:maybe_wire_next(Anchor, Record#button.next),
    wire_enter_clicks(Anchor, Record#button.enter_clicks),

    Text = wf:html_encode(Record#button.text, Record#button.html_encode), 
    Image = format_image(Record#button.image),
    Icon = format_icon(Record#button.icon),
    Body = Record#button.body,
    BlankBody = ?WF_BLANK(Body) andalso ?WF_BLANK(Image) andalso ?WF_BLANK(Icon),

    %Body = case {Image,Record#button.body} of
    %    {[], []} -> [];
    %    {I, B} -> [I, B]
    %end,

    UniversalAttributes = [
        {id, Record#button.html_id},
        {class, ?ADD_ELEMENT_CLASS(button, Record#button.class)},
        {title, Record#button.title},
        {style, Record#button.style},
        {data_fields, Record#button.data_fields},
        {aria, Record#button.aria},
        ?WF_IF(Record#button.disabled, disabled)
    ],

    case BlankBody of
        true ->
            wf_tags:emit_tag(input, [
                {type, button},
                {value, Text}
                | UniversalAttributes
            ]);
        false ->
            wf_tags:emit_tag(button, [Icon, Image, Body, Text], UniversalAttributes)
    end.

wire_enter_clicks(Targetid, Triggerids) when is_list(Triggerids) ->
    [wire_enter_click(Targetid, Triggerid) || Triggerid <- Triggerids].

wire_enter_click(Targetid, Triggerid) ->
    wf:wire(Triggerid, #event{type=enterkey, actions=#click{target=Targetid}}).

format_icon(X) when ?WF_BLANK(X) ->
    "";
format_icon(X) when is_atom(X); is_list(X); is_binary(X) ->
    #icon{icon=X};
format_icon(X) when is_tuple(X) ->
    X.

format_image(undefined) -> [];
format_image([]) -> [];
format_image(Path) -> [#image{image=Path}," "].
