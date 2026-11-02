<!-- dash: #gallery | Element | ###:Section -->

## Gallery Element - #gallery{}

A gallery of images: one big image, optional previous/next arrows, and a strip
of thumbnails underneath. Clicking the big image opens it full size in
Nitrogen's own `#lightbox{}`.

The element carries no site prefixes and no framework rules. Whatever Bulma -
or anything else - needs is applied by the page through `class`, `big_class`,
`thumb_class` and `thumb_list_wrapper_class`.

### Usage

```erlang
#gallery{images = ["/images/kitchen.jpg", "/images/living.jpg", "/images/bed.jpg"]}
```

When the thumbnail is not the same file as the big image, pass a pair:

```erlang
#gallery{
    images = [
        {"/photos/kitchen-full.jpg", "/photos/kitchen-thumb.jpg"},
        {"/photos/living-full.jpg", "/photos/living-thumb.jpg"},
        "/photos/balcony-full.jpg"          %% same file for both
    ],
    list_overflow = scroll
}
```

Dressing it from the page:

```erlang
#gallery{
    class = "box",
    big_class = "is-4by3",
    thumb_class = "is-96x96",
    thumb_list_wrapper_class = "mt-3",
    images = Pictures,
    alt = "Waukesha Lofts"
}
```

### Attributes

- `images` (list) - the images. Each item is either an image URL, or a
  `{ImageURL, ThumbURL}` tuple when the thumbnail is a different file.
  An empty list renders nothing at all.
- `list_overflow` (atom) - what the thumbnail strip does when the thumbnails
  are wider than the gallery:
  - `scroll` (default) - one row, scrolling sideways.
  - `wrap` - thumbnails wrap onto as many rows as they need.
  - `none` - neither: the strip is left to the browser's own default.
- `alt` (text) - the alternative text for the big image and the accessible
  label of each thumbnail. The image's position is appended, so
  `alt = "Waukesha Lofts"` gives `"Waukesha Lofts 1"`, `"Waukesha Lofts 2"`,
  and so on. Left blank, it falls back to `"Image 1"`, `"Image 2"`, ...
- `class` (class) - the panel wrapping the whole gallery.
- `big_class` (class) - the big image.
- `thumb_class` (class) - each thumbnail image.
- `thumb_list_wrapper_class` (class) - the panel holding the thumbnail strip.
- `id`, `html_id`, `style`, `title`, `anchor`, `data_fields`, `aria` - the
  usual base element attributes.

### Behaviour

- The first image is the one on show.
- Arrows appear only when there is more than one image.
- Clicking a thumbnail shows that image; the active thumbnail gets the
  `gallery_thumb_active` class.
- Clicking the big image opens `#lightbox{}` with the same image. `Escape`,
  the close button, or a click on the backdrop closes it again.
- With the gallery focused, the left and right arrow keys move between
  images.

All of that is server-rendered markup; `gallery.js` only swaps the image that
is showing and opens/closes the lightbox. The gallery also re-binds itself
after a postback replaces it.

### Styling

`gallery.css` ships with the element and is loaded by the element itself, the
same way `#icon{}` brings its own stylesheet. It only provides the structure -
a 4:3 stage, a scrolling, wrapping or free strip, arrows, and a neutral
marker - so the page can colour and size things through the four class
attributes.

### See Also

- [base element](./element_base.md)
- [lightbox](./lightbox.md)
- [image](./image.md)
