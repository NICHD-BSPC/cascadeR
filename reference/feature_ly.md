# Interactive feature plot

Interactive feature plot

## Usage

``` r
feature_ly(
  df,
  xcol,
  ycol,
  color,
  colors,
  crange = NULL,
  split = NULL,
  label_cols = NULL,
  row_view = "auto",
  showscale = TRUE,
  reversescale = FALSE,
  showticklabels = TRUE,
  marker_size = 2,
  margin = 0.03,
  alpha = 0.3,
  free_axes = FALSE,
  reorder = TRUE,
  width = NULL,
  height = NULL,
  title_mode = "color",
  source = "A"
)
```

## Arguments

- df:

  data.frame with expresion data & plot coordinates

- xcol:

  x-axis coordinates

- ycol:

  y-axis coordinates

- color:

  color column. should be numeric

- colors:

  plotly color scale. should be continuous

- crange:

  range of gene expression to show on plot

- split:

  column to split plots by

- label_cols:

  Additional metadata columns to use for labeling pts

- row_view:

  how should plots be laid out? can be 'single' or 'auto'

- showscale:

  show the color scale?

- reversescale:

  should we reverse the color scale?

- showticklabels:

  should tick labels be drawn?

- marker_size:

  marker size

- margin:

  plot margin

- alpha:

  marker opacity

- free_axes:

  should subplots have free axes?

- reorder:

  should be sort cells in ascending order of expression?

- width:

  width of plot in pixels

- height:

  height of plot in pixels

- title_mode:

  string specifying how axes should be titled. If 'color' (default), the
  y-axis is titled with the coloring variable; if 'xy', xcol and ycol
  are used as labels.

- source:

  name of source to return data from

## Value

plotly handle

## Examples

``` r
df <- data.frame(
  UMAP_1 = c(-1, 0, 1, 2),
  UMAP_2 = c(0, 1, 0, -1),
  GeneA = c(0, 2, 4, 8)
)

feature_ly(
  df,
  xcol = "UMAP_1",
  ycol = "UMAP_2",
  color = "GeneA",
  colors = "Viridis",
  crange = c(0, 8)
)

{"x":{"visdat":{"2a6db0e315c":["function () ","plotlyVisDat"]},"cur_data":"2a6db0e315c","attrs":{"2a6db0e315c":{"x":{},"y":{},"text":["<b>GeneA: 0<b>","<b>GeneA: 2<b>","<b>GeneA: 4<b>","<b>GeneA: 8<b>"],"mode":"markers","hoverinfo":"text","showlegend":false,"marker":{"size":2,"cmin":0,"cmax":8,"colorscale":"Viridis","reversescale":false,"color":{},"showscale":true},"alpha":0.29999999999999999,"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"type":"scattergl"}},"layout":{"margin":{"b":40,"l":60,"t":25,"r":10},"xaxis":{"domain":[0,1],"automargin":true,"range":[-1,2],"title":"","showline":true,"linewidth":1,"showticklabels":true,"showgrid":false,"zeroline":false},"yaxis":{"domain":[0,1],"automargin":true,"range":[-1,1],"title":"","showline":true,"linewidth":1,"showticklabels":true,"showgrid":false,"zeroline":false},"dragmode":"lasso","annotations":[{"x":-0.029999999999999999,"y":0.5,"xref":"paper","yref":"paper","xanchor":"left","yanchor":"center","textangle":-90,"showarrow":false,"font":{"size":17},"text":"<b> GeneA <b>"}],"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false},"data":[{"x":[-1,0,1,2],"y":[0,1,0,-1],"text":["<b>GeneA: 0<b>","<b>GeneA: 2<b>","<b>GeneA: 4<b>","<b>GeneA: 8<b>"],"mode":"markers","hoverinfo":["text","text","text","text"],"showlegend":false,"marker":{"color":[0,2,4,8],"size":2,"cmin":0,"cmax":8,"colorscale":"Viridis","reversescale":false,"showscale":true,"line":{"color":"rgba(31,119,180,1)"}},"type":"scattergl","error_y":{"color":"rgba(31,119,180,0.3)"},"error_x":{"color":"rgba(31,119,180,0.3)"},"line":{"color":"rgba(31,119,180,0.3)"},"xaxis":"x","yaxis":"y","frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}
```
