<!-- dash: #google_chart | Element | ###:Section -->

## Google Chart Element - #google_chart{}

Draws a chart with Google's JavaScript charts API. The element renders a
container and hands the data and options to `google.charts`; the loader
(`https://www.gstatic.com/charts/loader.js`) is fetched by the element itself,
so a page using it needs network access to Google.

### Usage

```erlang
#google_chart{
    type=line,
    width=600,
    height=300,
    title="Sales",
    axes=[
        #chart_axis{position=left, labels=["0", "50", "100"]},
        #chart_axis{position=bottom, labels=["Jan", "Feb", "Mar", "Apr"]}
    ],
    data=[
        #chart_data{legend="2025", color="3366cc", values=[10, 40, 65, 80]},
        #chart_data{legend="2026", color="dc3912", values=[20, 55, 70, 95]}
    ]
}
```

### Attributes

- `type` (atom) - `line` (default), `bar`, `stacked_horizontal_bar`,
  `stacked_vertical_bar`, `pie`, `sparkline`.
- `title` (text) - chart title.
- `width`, `height` (integer) - canvas size in pixels (default 300x150).
- `color` (color) - base colour used when a data series has none.
- `background_color`, `chart_color` (color) - colours for the chart area and
  the plot area.
- `legend_location` (atom) - `top`, `left`, `bottom` (default), `right`.
- `font_size` (integer) - axis label size.
- `axes` (list of `#chart_axis{}`) - see below.
- `data` (list of `#chart_data{}`) - the series, in order.
- `options` (proplist) - passed straight into the Google Charts options object,
  so anything the JS API supports that is not modelled here can still be set.

`#chart_axis{}`:

- `position` - `top`, `left`, `bottom` or `right`.
- `labels` - list of label strings, one per grid line.
- `color`, `font_size`.

`#chart_data{}`:

- `legend` - the series name.
- `values` - the values, in the same order as the axis labels.
- `color` - series colour, e.g. `"3366cc"`.
- `line_width`, `line_length`, `blank_length` - line styling.
- `options` - per-series options, merged into the series' options object.

### Legacy attributes

The image-based Google Chart API this element was originally written for was
retired by Google. A few of its attributes have no equivalent in the
JavaScript API and are accepted but ignored: `bar_space`,
`bar_group_space`, `grid_x`, `grid_y`, and `min_value`/`max_value` on a
`#chart_data{}`. Use `options` for anything the current API supports.

### See Also

- [Demo: Google Charts](/demos/advancedcontrols2)
- [Sparkline](sparkline.md)
- [base element](element_base.md)
