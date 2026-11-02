<!-- dash: #map | Element | ###:Section -->

## Map Element - #map{}

Renders a map through an external map provider and marks one or more
locations on it. Each location has three faces - how it looks normally, how
it looks under the pointer, and how it looks once it is opened - and can fire
a postback when it is clicked.

The element only renders an empty container. The configuration is handed to
`/nitrogen/map.js`, which loads the provider's own SDK and builds the map, so
none of the providers' javascript is part of a page that has no map on it.

### Usage

```erlang
Locations = [
    #map_location{
        coords = {43.0117, -88.2315},
        label_text = "$1,495",
        hover_text = "Waukesha Lofts",
        full_text = "456 W. Main St, Waukesha, WI 53186",
        postback = {open, 313}
    },
    #map_location{
        address = "123 E. Main St, Milwaukee, WI",
        label_text = "$1,150",
        hover_body = #panel{body=[#strong{text="Milwaukee"}, #br{}, "2 bd / 1 ba"]},
        full_text = "123 E. Main St"
    }
],
#map{
    tag = listings,
    provider = open_street_maps,
    center = {43.04, -88.0},
    zoom = 10,
    height = "420px",
    locations = Locations
}
```

### Attributes

- `provider` (atom) - `open_street_maps` (default), `google_maps`,
  `bing_maps` or `apple_maps`.
- `center` (`{Lat, Lng}`) - where the map starts. Left alone, the map frames
  its locations instead.
- `zoom` (number) - starting zoom. Defaults to `2` (the world).
- `height` (text) - the container's height. Defaults to `"420px"`; the width
  is always the container's width.
- `provider_url` (text) - overrides the provider's default URL. For
  `open_street_maps` this is the tile template (point it at a self-hosted
  tile server); for the others it is the URL of the provider's javascript
  SDK.
- `api_key` (text) - the provider's key. When blank, the element looks it up
  (see *Keys* below).
- `tag` (term) - passed back to the page as the first argument of
  `map_event/2`. Use it when a page has more than one map.
- `locations` (list) - a list of `#map_location{}` records.
- `class`, `style`, `html_id`, `data_fields`, `aria` - the usual base
  element attributes.

### #map_location{}

- `provider` (atom) - the provider used to geocode this location's address
  when the location has no coordinates. Defaults to the map's provider.
- `coords` (`{Lat, Lng}` or `undefined`) - the location's point. Used as is
  when given.
- `address` (text or binary) - geocoded when `coords` is `undefined`.
- `label_text` / `label_body` - how the location looks normally. `label_body`
  takes HTML or Nitrogen elements and wins over `label_text`. Plain text is
  rendered in the element's own neutral marker.
- `hover_text` / `hover_body` - the tooltip shown under the pointer.
- `full_text` / `full_body` - what opens when the location is clicked.
- `postback` (term) - sent to the page as `map_event(Tag, Postback)` when the
  location is clicked. Optional.
- `api_key` (text) - a key for this location's provider, when it differs from
  the map's.

### Postbacks

The element calls `map_event/2` on the page module:

```erlang
map_event(Tag, Postback) ->
    wf:update(detail, wf:f("You picked ~p from ~p", [Postback, Tag])).
```

`map_event/2` is optional. If the page module does not export it, clicks on
the map are simply ignored.

Because markers are created by javascript after the page has been rendered,
the element renders one hidden, wired anchor per location that has a
postback, and the map clicks that anchor on the marker's behalf.

### Providers

| Provider | `provider_url` default | Key |
| --- | --- | --- |
| `open_street_maps` | `https://tile.openstreetmap.org/{z}/{x}/{y}.png` | not needed |
| `google_maps` | `https://maps.googleapis.com/maps/api/js` | required |
| `bing_maps` | `https://www.bing.com/api/maps/mapcontrol` | required |
| `apple_maps` | `https://cdn.apple-mapkit.com/mk/5.x.x/mapkit.js` | required (a MapKit token) |

`open_street_maps` is drawn with Leaflet, loaded from
`https://unpkg.com/leaflet/1.9.4/`. The other three use the provider's own
SDK, so their marker, tooltip and popup rendering follows that SDK's
abilities - Bing and Google show text in their tooltips, so `hover_body` and
`full_body` are most useful with `open_street_maps` and `google_maps`.

### Keys

When `api_key` is blank, the element looks the key up before rendering:

```erlang
wf:lazy_coalesce([
    wf:secret(google_maps_api_key),
    wf:config(google_maps_api_key)
])
```

The setting name follows the provider: `google_maps_api_key`,
`bing_maps_api_key`, `apple_maps_api_key`. A key written in source is sent to
the browser, so keep it in the secrets file (`~/.nitrogen/<node>.secrets.config`
by default) or in the application configuration.

### Geocoding

A location with `coords` is placed as is. A location with only an `address`
is geocoded in the browser, using the location's provider: Nominatim for
`open_street_maps`, the provider's own geocoder for the rest. Geocoding is
asynchronous, so such markers appear a moment after the map itself.

Send `coords` when you already have them - it is faster, it does not depend
on a geocoding quota, and Nominatim asks that bulk use be avoided.

### Javascript

The element exposes the map it built, so page code can drive it:

```javascript
var map = Nitrogen.$map("explorer");   // the element's id, or the element
map.set_center(43.04, -88.0, 12);
map.fit([{lat: 43.0, lng: -88.0}]);
```

### See Also

- [base element](./element_base.md)
- [lightbox](./lightbox.md)
- [OpenStreetMap tile usage policy](https://operations.osmfoundation.org/policies/tiles/)
- [Google Maps JavaScript API](https://developers.google.com/maps/documentation/javascript)
- [Bing Maps V8](https://learn.microsoft.com/en-us/bingmaps/v8-web-control/)
- [Apple MapKit JS](https://developer.apple.com/documentation/mapkitjs)
