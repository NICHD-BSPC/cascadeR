# Interactive umap plot

Interactive umap plot

## Usage

``` r
umap_ly(
  df,
  xcol,
  ycol,
  color,
  colors,
  split = NULL,
  label_cols = NULL,
  showlegend = TRUE,
  showticklabels = TRUE,
  type = "scatter",
  highlight_click = TRUE,
  marker_size = 2,
  margin = 0.03,
  alpha = 0.3,
  free_axes = FALSE,
  width = NULL,
  height = NULL,
  source = "A"
)
```

## Arguments

- df:

  data.frame with plotting data

- xcol:

  x-axis coordinates

- ycol:

  y-axis coordinates

- color:

  column to color markers by

- colors:

  colors to use for markers

- split:

  metadata column to split by

- label_cols:

  Additional metadata columns to use for labeling pts

- showlegend:

  should legend be shown?

- showticklabels:

  should tick labels be drawn?

- type:

  type of plotly trace (default: 'scatter')

- highlight_click:

  should points be highlighted on clicking

- marker_size:

  size of markers

- margin:

  margin of plot (should be between 0 & 1)

- alpha:

  marker opacity

- free_axes:

  should subplots have free axes?

- width:

  width of plot in pixels. If NULL (default), plot is auto-sized.

- height:

  height of plot in pixels. if NULL (default), plot is auto-sized.

- source:

  name of source to return data from

## Value

plotly handle

## Examples

``` r
df <- data.frame(
  UMAP_1 = c(-1, 0, 1, 2),
  UMAP_2 = c(0, 1, 0, -1),
  cluster = factor(c("A", "A", "B", "B"))
)
colors <- c(A = "#4477aa", B = "#cc6677")

umap_ly(
  df,
  xcol = "UMAP_1",
  ycol = "UMAP_2",
  color = "cluster",
  colors = colors
)

{"x":{"visdat":{"24417d209a43":["function () ","plotlyVisDat"]},"cur_data":"24417d209a43","attrs":{"24417d209a43":{"x":{},"y":{},"meta":{},"text":["<b>cluster: A<b>","<b>cluster: A<b>","<b>cluster: B<b>","<b>cluster: B<b>"],"mode":"markers","hoverinfo":"text","showlegend":true,"marker":{"size":2},"color":{},"colors":["#4477aa","#cc6677"],"alpha":0.29999999999999999,"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"type":"scatter"}},"layout":{"margin":{"b":40,"l":60,"t":25,"r":10},"annotations":[{"x":0.5,"y":-0.059999999999999998,"xref":"paper","yref":"paper","xanchor":"center","yanchor":"bottom","showarrow":false,"font":{"size":17},"text":"UMAP_1"},{"x":-0.035999999999999997,"y":0.5,"xref":"paper","yref":"paper","xanchor":"left","yanchor":"center","textangle":-90,"showarrow":false,"font":{"size":17},"text":"UMAP_2"}],"xaxis":{"domain":[0,1],"automargin":true,"range":[-1,2],"title":"","tickfont":{"size":13},"showline":true,"showticklabels":true,"linewidth":1,"showgrid":false,"zeroline":false},"yaxis":{"domain":[0,1],"automargin":true,"range":[-1,1],"title":"","tickfont":{"size":13},"showline":true,"showticklabels":true,"linewidth":1,"showgrid":false,"zeroline":false},"dragmode":"lasso","legend":{"itemsizing":"constant"},"hovermode":"closest","showlegend":true},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false},"highlight":{"on":null,"off":"plotly_relayout","persistent":false,"dynamic":false,"color":null,"selectize":false,"defaultValues":null,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0,"ctGroups":["SharedDataac96cb3e"]},"data":[{"x":[-1,0],"y":[0,1],"meta":["A","A"],"text":["<b>cluster: A<b>","<b>cluster: A<b>"],"mode":"markers","hoverinfo":["text","text"],"showlegend":true,"marker":{"color":"rgba(68,119,170,0.3)","size":2,"line":{"color":"rgba(68,119,170,1)"}},"type":"scatter","key":["A"],"set":"SharedDataac96cb3e","name":"A","textfont":{"color":"rgba(68,119,170,0.3)"},"error_y":{"color":"rgba(68,119,170,0.3)"},"error_x":{"color":"rgba(68,119,170,0.3)"},"line":{"color":"rgba(68,119,170,0.3)"},"xaxis":"x","yaxis":"y","_isSimpleKey":true,"_isNestedKey":false,"frame":null},{"x":[1,2],"y":[0,-1],"meta":["B","B"],"text":["<b>cluster: B<b>","<b>cluster: B<b>"],"mode":"markers","hoverinfo":["text","text"],"showlegend":true,"marker":{"color":"rgba(204,102,119,0.3)","size":2,"line":{"color":"rgba(204,102,119,1)"}},"type":"scatter","key":["B"],"set":"SharedDataac96cb3e","name":"B","textfont":{"color":"rgba(204,102,119,0.3)"},"error_y":{"color":"rgba(204,102,119,0.3)"},"error_x":{"color":"rgba(204,102,119,0.3)"},"line":{"color":"rgba(204,102,119,0.3)"},"xaxis":"x","yaxis":"y","_isSimpleKey":true,"_isNestedKey":false,"frame":null}],"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}
```
