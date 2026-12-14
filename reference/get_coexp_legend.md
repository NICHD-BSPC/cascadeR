# Function to generate coexpression plot legend

This interactive legend is shown in the sidebar to help visually select
coexpression blend threshold.

## Usage

``` r
get_coexp_legend(
  colors,
  dimnames,
  xline,
  yline,
  n = 100,
  neutral_color = "lightgray",
  margin = 0.03
)
```

## Arguments

- colors:

  3-color vector (geneA, geneB, both)

- dimnames:

  names to show on x & y axis

- xline:

  x-axis threshold

- yline:

  y-axis threshold

- n:

  number of bins

- neutral_color:

  color to use for negative cells

- margin:

  plot margin

## Value

plotly handle

## Examples

``` r
get_coexp_legend(
  colors = c("#ff0000", "#0000ff", "#ff00ff"),
  dimnames = c("GeneA", "GeneB"),
  xline = 0.25,
  yline = 0.75,
  n = 20,
  neutral_color = "#eeeeee"
)

{"x":{"visdat":{"2a6d32320604":["function () ","plotlyVisDat"]},"cur_data":"2a6d32320604","attrs":{"2a6d32320604":{"mode":"markers","alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"type":"scatter"}},"layout":{"margin":{"b":0.10000000000000001,"l":0.10000000000000001,"t":1,"r":0},"annotations":[{"x":5,"y":0.69999999999999996,"xref":"x","yref":"paper","showarrow":true,"xanchor":"center","yanchor":"center","text":"<b>threshold<\/b>","font":{"color":"black"}}],"xaxis":{"domain":[0,1],"automargin":true,"title":"GeneA","showline":false,"showgrid":false,"zeroline":false},"yaxis":{"domain":[0,1],"automargin":true,"title":"GeneB","showline":false,"showgrid":false,"zeroline":false},"shapes":[{"type":"rect","fillcolor":"#eeeeee","line":{"color":"#eeeeee"},"opacity":0.5,"x0":0,"x1":5,"y0":0,"y1":15,"xref":"x","yref":"y"},{"type":"rect","fillcolor":"#ff00ff","line":{"color":"#ff00ff"},"opacity":0.5,"x0":5,"x1":20,"y0":15,"y1":20,"xref":"x","yref":"y"},{"type":"rect","fillcolor":"#ff0000","line":{"color":"#ff0000"},"opacity":0.5,"x0":5,"x1":20,"y0":0,"y1":15,"xref":"x","yref":"y"},{"type":"rect","fillcolor":"#0000ff","line":{"color":"#0000ff"},"x0":0,"x1":5,"opacity":0.5,"y0":15,"y1":20,"xref":"x","yref":"y"},{"type":"line","y0":-0.10000000000000001,"y1":1.1000000000000001,"yref":"paper","x0":5,"x1":5,"line":{"color":"black","dash":"dot","width":0.75}},{"type":"line","y0":15,"y1":15,"xref":"paper","x0":-0.10000000000000001,"x1":1.1000000000000001,"line":{"color":"black","dash":"dot","width":0.75}}],"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false},"data":[{"mode":"markers","type":"scatter","marker":{"color":"rgba(31,119,180,1)","line":{"color":"rgba(31,119,180,1)"}},"error_y":{"color":"rgba(31,119,180,1)"},"error_x":{"color":"rgba(31,119,180,1)"},"line":{"color":"rgba(31,119,180,1)"},"xaxis":"x","yaxis":"y","frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}
```
