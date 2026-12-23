% vim: ts=4 sw=4 et ft=erlang
% Nitrogen Web Framework for Erlang
% See MIT-LICENSE for licensing information.

-module(element_tiptap).
-include("wf.hrl").
-export([
    reflect/0,
    render_element/1
]).

-spec reflect() -> [atom()].
reflect() -> record_info(fields, tiptap).

%% @doc
%% A WYSIWYG / Markdown editor backed by Tiptap.
%%
%%   #tiptap{id=body, format=markdown, text="# Title\n\nHello"}
%%   #tiptap{id=body, format=html, text="<h1>Title</h1><p>Hello</p>"}
%%
%% The editor is client-side; the *value* is carried by a hidden #hidden{}
%% element with the same id as the #tiptap{}, so the page reads it back with
%% wf:q(body) like any other field. `format` decides what that value is:
%% CommonMark/GFM markdown (the default) or HTML.
%%
%% The editor itself is /nitrogen/tiptap.js, a pre-built bundle of Tiptap,
%% ProseMirror and the Markdown extension (see priv/tiptap/). The element
%% renders the mount point, the toolbar buttons and the hidden field; the
%% script only attaches the editor and keeps the hidden field in sync.

-define(TIPTAP_JS, "/nitrogen/tiptap.js").
-define(TIPTAP_CSS, "/nitrogen/tiptap.css").

%% The toolbar, in order, for toolbar=default.
-define(DEFAULT_TOOLBAR, [
    bold, italic, underline, strike, code, heading2, heading3,
    bullet_list, ordered_list, blockquote, code_block, horizontal_rule,
    link, undo, redo
]).

-define(MINIMAL_TOOLBAR, [bold, italic, link]).

-spec render_element(#tiptap{}) -> body().
render_element(Record) ->
    Id = raw_id(Record#tiptap.id, wf:temp_id()),
    Format = case Record#tiptap.format of
        html -> html;
        _ -> markdown
    end,
    Text = wf:to_list(Record#tiptap.text),

    wf:wire(#script{
        dependency_js = ?TIPTAP_JS,
        script = "Nitrogen.$tiptap_init();"
    }),
    %% Tiptap keeps the document in memory; push it into the hidden field
    %% before any postback, the way element_upload and element_tinymce do.
    wf:wire(#before_postback{script = "Nitrogen.$tiptap_sync_all();"}),

    [
        stylesheet(),
        %% id, not html_id: Nitrogen serializes a form by element id, so this
        %% is what wf:q(Id) reads back after a postback.
        #hidden{id = Id, text = Text},
        #panel{
            id = Id ++ "_editor",
            class = [tiptap, tiptap_class(Format), Record#tiptap.class],
            style = [
                "height:", height(Record), ";",
                Record#tiptap.style
            ],
            title = Record#tiptap.title,
            role = Record#tiptap.role,
            aria = Record#tiptap.aria,
            %% Hyphenated names are quoted atoms, so they render as
            %% data-tiptap-id etc. (the script reads them by that name).
            data_fields = [
                {tiptap, true},
                {'tiptap-id', Id},
                {'tiptap-target', Id},
                {'tiptap-format', Format},
                {'tiptap-editable', Record#tiptap.editable},
                {'tiptap-placeholder', Record#tiptap.placeholder}
                | Record#tiptap.data_fields
            ],
            body = [
                toolbar(Record#tiptap.toolbar),
                surface(Record, Id)
            ]
        }
    ].

%% ---------------------------------------------------------------------------
%% Pieces
%% ---------------------------------------------------------------------------

surface(Record, Id) ->
    #panel{
        id = Id ++ "_surface",
        class = tiptap_surface,
        %style = ["height:", height(Record), ";"],
        data_fields = [{tiptap_surface, true}]
    }.

toolbar(none) ->
    [];
toolbar(minimal) ->
    [#panel{class = tiptap_toolbar, body = toolbar_buttons(?MINIMAL_TOOLBAR)}];
toolbar(default) ->
    [#panel{class = tiptap_toolbar, body = toolbar_buttons(?DEFAULT_TOOLBAR)}];
toolbar(Commands) when is_list(Commands) ->
    [#panel{class = tiptap_toolbar, body = toolbar_buttons(Commands)}];
toolbar(_Other) ->
    toolbar(default).

toolbar_buttons(Commands) ->
    [toolbar_button(C) || C <- Commands].

toolbar_button(link) ->
    #button{
        class = [tiptap_button, tiptap_button_link],
        text = "link",
        title = "Link",
        aria = [{label, "Link"}, {pressed, "false"}],
        data_fields = [{command, link}]
    };
toolbar_button(Command) ->
    #button{
        class = tiptap_button,
        text = command_text(Command),
        title = command_title(Command),
        aria = [{label, command_title(Command)}, {pressed, "false"}],
        data_fields = [{command, Command}]
    }.

command_text(bold) -> "B";
command_text(italic) -> "I";
command_text(underline) -> "U";
command_text(strike) -> "S";
command_text(code) -> "code";
command_text(heading2) -> "H2";
command_text(heading3) -> "H3";
command_text(bullet_list) -> "• list";
command_text(ordered_list) -> "1. list";
command_text(blockquote) -> "quote";
command_text(code_block) -> "```";
command_text(horizontal_rule) -> "—";
command_text(undo) -> "undo";
command_text(redo) -> "redo";
command_text(Other) -> wf:to_list(Other).

command_title(bold) -> "Bold";
command_title(italic) -> "Italic";
command_title(underline) -> "Underline";
command_title(strike) -> "Strikethrough";
command_title(code) -> "Inline code";
command_title(heading2) -> "Heading 2";
command_title(heading3) -> "Heading 3";
command_title(bullet_list) -> "Bulleted list";
command_title(ordered_list) -> "Numbered list";
command_title(blockquote) -> "Block quote";
command_title(code_block) -> "Code block";
command_title(horizontal_rule) -> "Horizontal rule";
command_title(undo) -> "Undo";
command_title(redo) -> "Redo";
command_title(Other) -> wf:to_list(Other).

%% ---------------------------------------------------------------------------
%% Helpers
%% ---------------------------------------------------------------------------

%% wf_render_elements normalizes an element's id to a ".wfid_..." selector
%% before render_element/1 runs; the hidden field and the script both need the
%% plain field name.
raw_id(undefined, Default) ->
    raw_id(Default, Default);
raw_id("", Default) ->
    raw_id(Default, Default);
raw_id(Id, _Default) ->
    case wf:to_list(Id) of
        ".wfid_" ++ S -> S;
        S -> S
    end.

tiptap_class(markdown) -> tiptap_markdown;
tiptap_class(html) -> tiptap_html.

height(Record) when ?WF_BLANK(Record#tiptap.height) ->
    "12em";
height(Record) ->
    wf:to_list(Record#tiptap.height).

%% No #link{} or #head{} element reaches the document head, so the stylesheet
%% rides along with the element that needs it (element_icon does the same).
stylesheet() ->
    <<"<link rel=\"stylesheet\" href=\"", ?TIPTAP_CSS, "\" />">>.
