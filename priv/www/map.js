/*
 * #map{} - the map element's javascript.
 *
 * The element renders an empty container plus a configuration blob; every
 * provider specific detail lives here. Adding a provider means adding one
 * object to PROVIDERS with `load` (make the sdk available) and `create`
 * (build the map and return a small view object the element can drive).
 *
 * Nothing in this file belongs to a site: no colours, no class names beyond
 * the element's own `map_*` ones.
 */
(function () {
    "use strict";

    var LEAFLET_VERSION = "1.9.4";
    var LEAFLET_JS = "https://unpkg.com/leaflet@" + LEAFLET_VERSION + "/dist/leaflet.js";
    var LEAFLET_CSS = "https://unpkg.com/leaflet@" + LEAFLET_VERSION + "/dist/leaflet.css";
    var DEFAULT_TILES = "https://tile.openstreetmap.org/{z}/{x}/{y}.png";
    var NOMINATIM = "https://nominatim.openstreetmap.org/search";

    var script_cache = {};

    /* ---- small helpers -------------------------------------------------- */

    function has_text(value) {
        return value !== undefined && value !== null && String(value).length > 0;
    }

    function escape_html(value) {
        return String(value === undefined || value === null ? "" : value)
            .replace(/&/g, "&amp;")
            .replace(/</g, "&lt;")
            .replace(/>/g, "&gt;")
            .replace(/"/g, "&quot;")
            .replace(/'/g, "&#39;");
    }

    /* {text, html} - html wins when it is there. */
    function as_html(appearance) {
        if (!appearance) return "";
        if (has_text(appearance.html)) return appearance.html;
        if (has_text(appearance.text)) return escape_html(appearance.text);
        return "";
    }

    /* The marker itself: the page's own html when it gave any, otherwise the
     * element's neutral pill so plain text still reads on a busy map. */
    function marker_html(appearance) {
        if (!appearance) return '<span class="map_pin_dot"></span>';
        if (has_text(appearance.html)) return appearance.html;
        if (has_text(appearance.text)) return "<span>" + escape_html(appearance.text) + "</span>";
        return '<span class="map_pin_dot"></span>';
    }

    function as_text(appearance) {
        if (!appearance) return "";
        if (has_text(appearance.text)) return String(appearance.text);
        return String(appearance.html || "").replace(/<[^>]*>/g, "");
    }

    function load_script(url) {
        if (!url) return Promise.reject(new Error("map: no script url"));
        if (script_cache[url]) return script_cache[url];
        script_cache[url] = new Promise(function (resolve, reject) {
            var tag = document.createElement("script");
            tag.src = url;
            tag.async = true;
            tag.onload = function () { resolve(); };
            tag.onerror = function () { reject(new Error("map: could not load " + url)); };
            document.head.appendChild(tag);
        });
        return script_cache[url];
    }

    function load_style(url) {
        if (!url || document.querySelector('link[href="' + url + '"]')) return;
        var link = document.createElement("link");
        link.rel = "stylesheet";
        link.href = url;
        document.head.appendChild(link);
    }

    function with_key(base, params) {
        var glue = base.indexOf("?") >= 0 ? "&" : "?";
        var parts = [];
        Object.keys(params).forEach(function (key) {
            parts.push(encodeURIComponent(key) + "=" + encodeURIComponent(params[key]));
        });
        return base + glue + parts.join("&");
    }

    /* ---- geocoding ------------------------------------------------------ */

    function geocode(loc, cfg) {
        if (loc.coords) return Promise.resolve(loc.coords);
        if (!has_text(loc.address)) return Promise.resolve(null);

        var provider = loc.provider || cfg.provider;
        var key = loc.api_key || cfg.api_key;

        var base = provider === cfg.provider ? cfg.provider_url : "";

        if (provider === "google_maps") return geocode_google(loc.address, key, base);
        if (provider === "bing_maps") return geocode_bing(loc.address, key, base);
        if (provider === "apple_maps") return geocode_apple(loc.address, key, base);
        return geocode_nominatim(loc.address);
    }

    function geocode_nominatim(address) {
        var url = NOMINATIM + "?format=json&limit=1&q=" + encodeURIComponent(address);
        return fetch(url, { headers: { Accept: "application/json" } })
            .then(function (response) { return response.json(); })
            .then(function (rows) {
                if (!rows || !rows.length) return null;
                return { lat: parseFloat(rows[0].lat), lng: parseFloat(rows[0].lon) };
            })
            .catch(function () { return null; });
    }

    function geocode_google(address, key, base) {
        base = base || "https://maps.googleapis.com/maps/api/js";
        return load_script(with_key(base, { key: key })).then(function () {
            return new Promise(function (resolve) {
                new google.maps.Geocoder().geocode({ address: address }, function (results, status) {
                    if (status !== "OK" || !results || !results.length) return resolve(null);
                    var spot = results[0].geometry.location;
                    resolve({ lat: spot.lat(), lng: spot.lng() });
                });
            });
        }).catch(function () { return null; });
    }

    function geocode_bing(address, key, base) {
        base = base || "https://www.bing.com/api/maps/mapcontrol";
        return load_bing(base, key).then(function () {
            return new Promise(function (resolve) {
                var search = new Microsoft.Maps.Search.SearchManager(new Microsoft.Maps.Map(document.createElement("div")));
                search.geocode({ where: address, count: 1, callback: function (result) {
                    if (!result || !result.results || !result.results.length) return resolve(null);
                    var spot = result.results[0].location;
                    resolve({ lat: spot.latitude, lng: spot.longitude });
                }, errorCallback: function () { resolve(null); } });
            });
        }).catch(function () { return null; });
    }

    function geocode_apple(address, key, base) {
        base = base || "https://cdn.apple-mapkit.com/mk/5.x.x/mapkit.js";
        return load_apple(base, key).then(function () {
            return new Promise(function (resolve) {
                new mapkit.Geocoder().lookup(address, function (error, result) {
                    if (error || !result || !result.results || !result.results.length) return resolve(null);
                    var place = result.results[0].coordinate;
                    resolve({ lat: place.latitude, lng: place.longitude });
                });
            });
        }).catch(function () { return null; });
    }

    /* ---- providers ------------------------------------------------------ */

    var PROVIDERS = {

        open_street_maps: {
            load: function () {
                load_style(LEAFLET_CSS);
                return load_script(LEAFLET_JS);
            },
            create: function (stage, cfg) {
                var map = L.map(stage, {
                    center: [cfg.center.lat, cfg.center.lng],
                    zoom: cfg.zoom,
                    scrollWheelZoom: false
                });
                L.tileLayer(cfg.provider_url || DEFAULT_TILES, {
                    maxZoom: 19,
                    attribution: "&copy; OpenStreetMap contributors"
                }).addTo(map);

                return {
                    map: map,
                    refresh: function () { map.invalidateSize(); },
                    set_center: function (lat, lng, zoom) { map.setView([lat, lng], zoom || map.getZoom()); },
                    add_marker: function (loc, spot, onClick) {
                        var marker = L.marker([spot.lat, spot.lng], {
                            icon: L.divIcon({
                                className: "map_pin",
                                html: marker_html(loc.label),
                                iconSize: null
                            }),
                            keyboard: true,
                            title: as_text(loc.hover) || as_text(loc.label)
                        }).addTo(map);

                        if (has_text(as_html(loc.hover))) {
                            marker.bindTooltip(as_html(loc.hover), {
                                className: "map_tooltip",
                                direction: "top",
                                offset: [0, -8]
                            });
                        }
                        if (has_text(as_html(loc.full))) {
                            marker.bindPopup(as_html(loc.full), { className: "map_popup", maxWidth: 340 });
                        }
                        marker.on("click", onClick);
                        return marker;
                    },
                    fit: function (points) {
                        if (!points.length) return;
                        if (points.length === 1) return map.setView([points[0].lat, points[0].lng], cfg.zoom);
                        map.fitBounds(points.map(function (point) { return [point.lat, point.lng]; }), { padding: [24, 24] });
                    }
                };
            }
        },

        google_maps: {
            load: function (cfg) {
                var base = cfg.provider_url || "https://maps.googleapis.com/maps/api/js";
                return load_script(with_key(base, { key: cfg.api_key, libraries: "marker" }));
            },
            create: function (stage, cfg) {
                var map = new google.maps.Map(stage, {
                    center: { lat: cfg.center.lat, lng: cfg.center.lng },
                    zoom: cfg.zoom,
                    mapTypeControl: false,
                    streetViewControl: false
                });
                var bounds = new google.maps.LatLngBounds();

                return {
                    map: map,
                    refresh: function () { google.maps.event.trigger(map, "resize"); },
                    set_center: function (lat, lng, zoom) {
                        map.setCenter({ lat: lat, lng: lng });
                        if (zoom) map.setZoom(zoom);
                    },
                    add_marker: function (loc, spot, onClick) {
                        var marker = new google.maps.Marker({
                            position: spot,
                            map: map,
                            label: has_text(loc.label && loc.label.text) ? String(loc.label.text) : null,
                            title: as_text(loc.hover) || as_text(loc.label)
                        });
                        var hover = new google.maps.InfoWindow({
                            content: as_html(loc.hover),
                            disableAutoPan: true
                        });
                        var full = new google.maps.InfoWindow({
                            content: as_html(loc.full),
                            maxWidth: 340
                        });

                        if (has_text(as_html(loc.hover))) {
                            marker.addListener("mouseover", function () { hover.open({ map: map, anchor: marker }); });
                            marker.addListener("mouseout", function () { hover.close(); });
                        }
                        marker.addListener("click", function () {
                            hover.close();
                            if (has_text(as_html(loc.full))) full.open({ map: map, anchor: marker });
                            onClick();
                        });
                        bounds.extend(spot);
                        return marker;
                    },
                    fit: function (points) {
                        if (!points.length) return;
                        points.forEach(function (point) { bounds.extend(point); });
                        map.fitBounds(bounds);
                    }
                };
            }
        },

        bing_maps: {
            load: function (cfg) {
                var base = cfg.provider_url || "https://www.bing.com/api/maps/mapcontrol";
                return load_bing(base, cfg.api_key);
            },
            create: function (stage, cfg) {
                var map = new Microsoft.Maps.Map(stage, {
                    center: new Microsoft.Maps.Location(cfg.center.lat, cfg.center.lng),
                    zoom: cfg.zoom,
                    showMapTypeSelector: false
                });
                var bounds;

                return {
                    map: map,
                    refresh: function () {},
                    set_center: function (lat, lng, zoom) {
                        map.setView({ center: new Microsoft.Maps.Location(lat, lng), zoom: zoom || map.getZoom() });
                    },
                    add_marker: function (loc, spot, onClick) {
                        var point = new Microsoft.Maps.Location(spot.lat, spot.lng);
                        var pin = new Microsoft.Maps.Pushpin(point, {
                            title: as_text(loc.hover) || as_text(loc.label),
                            text: has_text(loc.label && loc.label.text) ? String(loc.label.text) : ""
                        });
                        map.entities.push(pin);

                        var info = new Microsoft.Maps.Infobox(point, {
                            visible: false,
                            htmlContent: '',
                            showPointer: true
                        });
                        info.setMap(map);

                        if (has_text(as_html(loc.hover))) {
                            Microsoft.Maps.Events.addHandler(pin, "mouseover", function () {
                                info.setOptions({ location: point, htmlContent: as_html(loc.hover), visible: true });
                            });
                            Microsoft.Maps.Events.addHandler(pin, "mouseout", function () {
                                info.setOptions({ visible: false });
                            });
                        }
                        Microsoft.Maps.Events.addHandler(pin, "click", function () {
                            if (has_text(as_html(loc.full))) {
                                info.setOptions({ location: point, htmlContent: as_html(loc.full), visible: true });
                            }
                            onClick();
                        });
                        return pin;
                    },
                    fit: function (points) {
                        if (!points.length) return;
                        bounds = Microsoft.Maps.LocationRect.fromLocations(points.map(function (point) {
                            return new Microsoft.Maps.Location(point.lat, point.lng);
                        }));
                        map.setView({ bounds: bounds });
                    }
                };
            }
        },

        apple_maps: {
            load: function (cfg) {
                var base = cfg.provider_url || "https://cdn.apple-mapkit.com/mk/5.x.x/mapkit.js";
                return load_apple(base, cfg.api_key);
            },
            create: function (stage, cfg) {
                mapkit.init({
                    authorizationCallback: function (done) { done(cfg.api_key); }
                });
                var map = new mapkit.Map(stage, {
                    center: new mapkit.Coordinate(cfg.center.lat, cfg.center.lng),
                    showsCompass: mapkit.FeatureVisibility.Hidden,
                    showsZoomControls: true
                });
                var annotations = [];

                return {
                    map: map,
                    refresh: function () {},
                    set_center: function (lat, lng, zoom) {
                        map.center = new mapkit.Coordinate(lat, lng);
                        if (zoom) map.cameraZoomRange = new mapkit.CameraZoomRange(zoom);
                    },
                    add_marker: function (loc, spot, onClick) {
                        var annotation = new mapkit.Annotation(
                            new mapkit.Coordinate(spot.lat, spot.lng),
                            function () { return null; },
                            {
                                title: as_text(loc.label) || as_text(loc.hover),
                                subtitle: as_text(loc.hover) || as_text(loc.full),
                                callout: has_text(as_html(loc.full))
                                    ? { calloutElement: callout_element(as_html(loc.full)) }
                                    : undefined
                            }
                        );
                        annotation.addEventListener("select", onClick);
                        map.addAnnotation(annotation);
                        annotations.push(annotation);
                        return annotation;
                    },
                    fit: function (points) {
                        if (!points.length) return;
                        if (points.length === 1) {
                            map.center = new mapkit.Coordinate(points[0].lat, points[0].lng);
                            return;
                        }
                        map.showItems(annotations);
                    }
                };
            }
        }
    };

    function callout_element(html) {
        var wrapper = document.createElement("div");
        wrapper.className = "map_callout";
        wrapper.innerHTML = html;
        return wrapper;
    }

    /* Bing loads through a global callback, MapKit through an init handshake;
     * both are wrapped so the rest of the code only sees promises. */
    var bing_waiting = [];

    function load_bing(base, key) {
        if (window.Microsoft && window.Microsoft.Maps) return Promise.resolve();
        if (bing_waiting.length) {
            return new Promise(function (resolve) { bing_waiting.push(resolve); });
        }
        return new Promise(function (resolve, reject) {
            bing_waiting.push(resolve);
            window.__map_bing_ready = function () {
                bing_waiting.forEach(function (fn) { fn(); });
                bing_waiting = [];
            };
            var url = with_key(base, {
                callback: "__map_bing_ready",
                key: key,
                modules: "Microsoft.Maps.Search"
            });
            var tag = document.createElement("script");
            tag.src = url;
            tag.async = true;
            tag.onerror = function () { reject(new Error("map: could not load bing maps")); };
            document.head.appendChild(tag);
        });
    }

    function load_apple(base, key) {
        if (window.mapkit) return Promise.resolve();
        return load_script(base).then(function () {
            return new Promise(function (resolve) {
                mapkit.init({ authorizationCallback: function (done) { done(key); } });
                resolve();
            });
        });
    }

    /* ---- the element ---------------------------------------------------- */

    function fire_postback(container, loc) {
        if (!loc.has_postback) return;
        var anchor = container.querySelector('[data-map_anchor="' + loc.index + '"]');
        if (anchor) anchor.click();
    }

    function boot(container) {
        if (container.getAttribute("data-map_ready")) return;
        container.setAttribute("data-map_ready", "true");

        var config;
        try {
            config = JSON.parse(container.getAttribute("data-map_config"));
        } catch (error) {
            container.textContent = "Map configuration could not be read.";
            return;
        }

        load_style("/nitrogen/map.css");

        var stage = document.createElement("div");
        stage.className = "map_stage";
        container.appendChild(stage);

        var provider = PROVIDERS[config.provider] || PROVIDERS.open_street_maps;
        var locations = config.locations || [];

        provider.load(config).then(function () {
            var view = provider.create(stage, config);
            container.__map_view = view;
            view.refresh();

            var placed = [];
            var pending = locations.map(function (loc) {
                return geocode(loc, config).then(function (spot) {
                    if (!spot) return null;
                    placed.push(spot);
                    return view.add_marker(loc, spot, function () { fire_postback(container, loc); });
                }).catch(function () { return null; });
            });

            Promise.all(pending).then(function () {
                view.refresh();
                if (!config.center_given) view.fit(placed);
            });
        }).catch(function (error) {
            stage.className = "map_stage map_error";
            stage.textContent = "The map could not be loaded.";
            if (window.console && console.error) console.error(error);
        });
    }

    Nitrogen.$map_init = function () {
        var containers = document.querySelectorAll("[data-map]");
        for (var i = 0; i < containers.length; i++) {
            boot(containers[i]);
        }
    };

    /* Lets page code drive a map it rendered:
     *   Nitrogen.$map("explorer_map").set_center(43, -88, 12) */
    Nitrogen.$map = function (id_or_element) {
        var element = typeof id_or_element === "string"
            ? (document.getElementById(id_or_element) ||
               document.querySelector(".wfid_" + id_or_element))
            : id_or_element;
        return element ? element.__map_view : undefined;
    };

    /* Maps rendered through a postback need a nudge once the DOM settles. */
    if (document.readyState === "loading") {
        document.addEventListener("DOMContentLoaded", function () { Nitrogen.$map_init(); });
    }
})();
