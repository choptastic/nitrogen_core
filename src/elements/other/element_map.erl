% vim: sw=4 ts=4 et ft=erlang
% Nitrogen Web Framework for Erlang
% Copyright (c) 2025 Jesse Gumm
% See MIT-LICENSE for licensing information.

-module(element_map).
-include("wf.hrl").
-export([reflect/0, render_element/1, event/1]).

%% @doc
%% Usage:
%%
%%   Opts = [#map_location{coords={43.0, -88.0}, label_text="$1,495"}],
%%   #map{provider=open_street_maps, center={43.0, -88.0}, locations=Opts}
%%
%% The element renders an empty container and hands the configuration to
%% /nitrogen/map.js, which builds the map with the requested provider. The
%% element itself knows nothing about Leaflet, Google, Bing or MapKit.

-define(DEFAULT_PROVIDER, open_street_maps).
-define(DEFAULT_CENTER, {0.0, 0.0}).
-define(DEFAULT_ZOOM, 2).
-define(DEFAULT_HEIGHT, "420px").
-define(DEFAULT_TILES, "https://tile.openstreetmap.org/{z}/{x}/{y}.png").

%% Which setting holds the key for each provider that needs one.
-define(KEY_NAMES, [
    {google_maps, google_maps_api_key},
    {bing_maps, bing_maps_api_key},
    {apple_maps, apple_maps_api_key}
]).

-spec reflect() -> [atom()].
reflect() -> record_info(fields, map).

-spec render_element(#map{}) -> body().
render_element(Record) ->
    Id = case Record#map.id of
        undefined -> wf:temp_id();
        GivenId -> GivenId
    end,

    Provider = provider(Record#map.provider, ?DEFAULT_PROVIDER),
    Config = config(Record, Id, Provider),
    Json = wf:to_binary(wf:json_encode(Config)),

    %% One script tag for the whole page, no matter how many maps are on it.
    wf:wire(#script{
        dependency_js = "/nitrogen/map.js",
        script = "Nitrogen.$map_init();"
    }),

    #panel{
        id = Id,
        html_id = Record#map.html_id,
        class = [map, Record#map.class],
        style = [Record#map.style, "height:", height(Record), ";"],
        data_fields = [{map, true}, {map_config, wf:html_encode(Json)} |
                        Record#map.data_fields],
        aria = Record#map.aria,
        body = postback_anchors(Id, Record#map.tag, Record#map.locations)
    }.


%%% CONFIGURATION PASSED TO THE JAVASCRIPT %%%

config(Record, Id, Provider) ->
    {struct, [
        {<<"id">>, wf:to_binary(Id)},
        {<<"provider">>, wf:to_binary(Provider)},
        {<<"provider_url">>, wf:to_binary(provider_url(Provider, Record#map.provider_url))},
        {<<"api_key">>, wf:to_binary(api_key(Provider, Record#map.api_key))},
        {<<"center">>, point(Record#map.center)},
        %% A map whose center was left alone should frame its locations instead.
        {<<"center_given">>, center_given(Record#map.center)},
        {<<"zoom">>, Record#map.zoom},
        {<<"locations">>, [location_json(L, Provider, N)
                           || {N, L} <- listings(Record#map.locations)]}
    ]}.

location_json(Location, DefaultProvider, Index) ->
    Provider = provider(Location#map_location.provider, DefaultProvider),
    {struct, [
        {<<"index">>, Index},
        {<<"provider">>, wf:to_binary(Provider)},
        {<<"coords">>, point(Location#map_location.coords)},
        {<<"address">>, wf:to_binary(Location#map_location.address)},
        {<<"api_key">>, wf:to_binary(api_key(Provider, Location#map_location.api_key))},
        {<<"label">>, appearance(Location#map_location.label_text,
                                 Location#map_location.label_body)},
        {<<"hover">>, appearance(Location#map_location.hover_text,
                                 Location#map_location.hover_body)},
        {<<"full">>, appearance(Location#map_location.full_text,
                                Location#map_location.full_body)},
        {<<"has_postback">>, Location#map_location.postback =/= undefined}
    ]}.

%% Whether a location looks like anything at all, so the javascript can fall
%% back to a default pin instead of rendering an empty bubble.
appearance(Text, Body) ->
    {struct, [
        {<<"text">>, wf:to_binary(Text)},
        {<<"html">>, body_html(Body)}
    ]}.

body_html(Body) when ?WF_BLANK(Body) ->
    <<>>;
body_html(Body) ->
    case wf_render_elements:render_elements(Body) of
        {ok, IoList} -> wf:to_binary(IoList);
        IoList -> wf:to_binary(IoList)
    end.

point(undefined) ->
    null;
point({Lat, Lng}) when is_number(Lat), is_number(Lng) ->
    {struct, [{<<"lat">>, Lat}, {<<"lng">>, Lng}]};
point([Lat, Lng]) when is_number(Lat), is_number(Lng) ->
    point({Lat, Lng}).

%% {0,0} is the untouched default, not a request for the Gulf of Guinea.
center_given(undefined) -> false;
center_given({Lat, Lng}) -> not (Lat == 0 andalso Lng == 0);
center_given(_) -> true.

height(Record) when ?WF_BLANK(Record#map.height) ->
    ?DEFAULT_HEIGHT;
height(Record) ->
    wf:to_list(Record#map.height).


%%% PROVIDERS %%%

provider(Provider, _Default) when Provider =:= open_street_maps;
                                   Provider =:= google_maps;
                                   Provider =:= bing_maps;
                                   Provider =:= apple_maps ->
    Provider;
provider(_Provider, Default) ->
    Default.

%% open_street_maps expects a tile url (or a self-hosted tile server);
%% the others expect the url of their javascript sdk.
provider_url(open_street_maps, undefined) ->
    ?DEFAULT_TILES;
provider_url(_Provider, undefined) ->
    <<>>;
provider_url(_Provider, Url) ->
    Url.

%% A blank key is looked up in the secrets file first, then in the
%% application configuration, so keys never have to live in source.
api_key(open_street_maps, _Given) ->
    <<>>;
api_key(_Provider, Given) when not ?WF_BLANK(Given) ->
    Given;
api_key(Provider, _Given) ->
    Key = proplists:get_value(Provider, ?KEY_NAMES),
    case wf:lazy_coalesce([wf:secret(Key), wf:config(Key)]) of
        undefined -> <<>>;
        Value -> wf:to_binary(Value)
    end.


%%% POSTBACKS %%%

%% Markers are created by javascript, long after the page was rendered, so
%% each location that wants a postback gets a hidden, wired anchor that the
%% map clicks on the location's behalf.
postback_anchors(_Id, _Tag, []) ->
    [];
postback_anchors(Id, Tag, Locations) ->
    [anchor(Id, Tag, Index, Location)
     || {Index, Location} <- listings(Locations),
        Location#map_location.postback =/= undefined].

anchor(Id, Tag, Index, Location) ->
    #panel{
        id = wf:f("~s_anchor_~b", [Id, Index]),
        class = map_anchor,
        style = "display:none",
        body = [],
        data_fields = [{map_anchor, Index}],
        %% element_map:event/1 hands this to the page as map_event(Tag, Postback).
        actions = #event{
            type = click,
            delegate = ?MODULE,
            postback = {map_click, Tag, Location#map_location.postback},
            extra_param = wf:f("{\"map_location\":~b}", [Index])
        }
    }.

%% A marker was clicked: give the page map_event(Tag, Postback) as promised,
%% and ignore the click when the page has not defined one.
event({map_click, Tag, Postback}) ->
    Module = wf_context:page_module(),
    _ = code:ensure_loaded(Module),
    case erlang:function_exported(Module, map_event, 2) of
        true -> Module:map_event(Tag, Postback);
        false -> ok
    end;
event(_Other) ->
    ok.

%% 1-based, so a postback handler can tell which location was clicked.
listings(Locations) ->
    lists:zip(lists:seq(1, length(Locations)), Locations).
