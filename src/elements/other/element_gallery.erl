% vim: sw=4 ts=4 et ft=erlang
% Nitrogen Web Framework for Erlang
% See MIT-LICENSE for licensing information.

-module (element_gallery).
-include("wf.hrl").
-export([
    reflect/0,
    render_element/1
]).

%% @doc
%% A gallery: one big image, optional previous/next, and a strip of thumbnails.
%%
%%   #gallery{images = ["/a.jpg", {"/b.jpg", "/b_thumb.jpg"}]}
%%
%% images is a list of ImageURL or {ImageURL, ThumbURL}. list_overflow decides
%% what happens to the thumbnail strip when there are more thumbnails than room:
%% wrap, scroll or none (default scroll).
%%
%% class, big_class, thumb_class and thumb_list_wrapper_class are passed
%% straight through, so any styling framework stays in the page, not in here.
%%
%% The element owns gallery.css and gallery.js; the script only swaps the
%% selected image and opens Nitrogen's #lightbox{} on the big image.

-define(GALLERY_JS, "/nitrogen/gallery.js").
-define(GALLERY_CSS, "/nitrogen/gallery.css").

-spec reflect() -> [atom()].
reflect() -> record_info(fields, gallery).

-spec render_element(#gallery{}) -> body().
render_element(#gallery{images = Images0} = Record) ->
    case normalize_images(Images0) of
        [] ->
            [];
        Images ->
            wf:wire(#script{
                dependency_js = ?GALLERY_JS,
                script = "Nitrogen.$gallery_init();"
            }),
            [
                stylesheet(),
                #panel{
                    id = gallery_id(Record),
                    html_id = Record#gallery.html_id,
                    anchor = Record#gallery.anchor,
                    class = [gallery, Record#gallery.class],
                    style = Record#gallery.style,
                    title = Record#gallery.title,
                    data_fields = [{gallery, true} | Record#gallery.data_fields],
                    aria = Record#gallery.aria,
                    body = [
                        stage(Record, Images),
                        thumbs(Record, Images),
                        lightbox(Record, Images)
                    ]
                }
            ]
    end.

%% ---------------------------------------------------------------------------
%% Pieces
%% ---------------------------------------------------------------------------

stage(Record, [{First, _} | _] = Images) ->
    Big = #image{
        class = classes(gallery_image, Record#gallery.big_class),
        image = First,
        alt = thumbnail_alt(Record, 1),
        data_fields = [{'gallery-image', true}]
    },
    #panel{
        class = gallery_stage,
        body = [Big | nav_buttons(length(Images))]
    }.

nav_buttons(1) ->
    [];
nav_buttons(_Count) ->
    Prev = #button{
        class = [gallery_nav, gallery_nav_prev],
        text = "‹",
        aria = [{label, "Previous image"}],
        data_fields = [{'gallery-prev', true}]
    },
    Next = #button{
        class = [gallery_nav, gallery_nav_next],
        text = "›",
        aria = [{label, "Next image"}],
        data_fields = [{'gallery-next', true}]
    },
    [Prev, Next].

thumbs(Record, Images) ->
    Overflow = overflow_class(Record#gallery.list_overflow),
    WrapperClass = [gallery_thumbs, Overflow |
        extra_classes(Record#gallery.thumb_list_wrapper_class)],
    Items = thumb_items(Record, Images, 1),
    #panel{class = WrapperClass, body = Items}.

thumb_items(_Record, [], _N) ->
    [];
thumb_items(Record, [{Big, Thumb} | Rest], N) ->
    Active = case N of
        1 -> [gallery_thumb_active];
        _ -> []
    end,
    Image = #image{
        class = classes(gallery_thumb_image, Record#gallery.thumb_class),
        image = Thumb,
        alt = ""
    },
    ThumbButton = #button{
        class = [gallery_thumb | Active],
        data_fields = [{'gallery-thumb', true}, {src, Big}],
        aria = [{label, thumbnail_alt(Record, N)}],
        body = Image
    },
    [ThumbButton | thumb_items(Record, Rest, N + 1)].

lightbox(Record, [{First, _} | _]) ->
    Image = #image{
        class = gallery_lightbox_image,
        image = First,
        alt = thumbnail_alt(Record, 1),
        data_fields = [{'gallery-lightbox-image', true}]
    },
    Close = #button{
        class = gallery_lightbox_close,
        text = "Close",
        aria = [{label, "Close the enlarged image"}],
        data_fields = [{'gallery-close', true}]
    },
    Body = #panel{class = gallery_lightbox_body, body = [Image, Close]},
    #lightbox{
        class = gallery_lightbox,
        style = "display:none",
        aria = [{label, "Enlarged image"}],
        data_fields = [{'gallery-lightbox', true}],
        body = [Body]
    }.

%% ---------------------------------------------------------------------------
%% Helpers
%% ---------------------------------------------------------------------------

normalize_images(Images) when is_list(Images) ->
    [{big(Image), thumb(Image)} || Image <- Images, Image =/= ""];
normalize_images(_) ->
    [].

big({Image, _Thumb}) -> Image;
big(Image) -> Image.

thumb({_Image, Thumb}) -> Thumb;
thumb(Image) -> Image.

overflow_class(wrap) -> gallery_thumbs_wrap;
overflow_class(none) -> gallery_thumbs_none;
overflow_class(_) -> gallery_thumbs_scroll.

classes(Base, Extra) when Extra =:= ""; Extra =:= undefined; Extra =:= [] ->
    Base;
classes(Base, Extra) ->
    [Base, Extra].

extra_classes(Extra) when Extra =:= ""; Extra =:= undefined; Extra =:= [] ->
    [];
extra_classes(Extra) ->
    [Extra].

thumbnail_alt(Record, N) ->
    case Record#gallery.alt of
        "" -> wf:f("Image ~p", [N]);
        Alt when is_list(Alt) -> [Alt, " ", wf:to_list(N)];
        Alt -> [Alt, " ", wf:to_list(N)]
    end.

gallery_id(#gallery{id = Id}) when Id =/= undefined, Id =/= "" ->
    Id;
gallery_id(_Record) ->
    wf:temp_id().

%% No #link{} or #head{} element reaches the document head, so the stylesheet
%% rides along with the element that needs it (element_icon does the same).
stylesheet() ->
    <<"<link rel=\"stylesheet\" href=\"", ?GALLERY_CSS, "\" />">>.
