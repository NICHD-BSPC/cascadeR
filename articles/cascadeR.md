# cascadeR

Abstract

`cascadeR` is a modular Shiny app for interactive cross-platform
exploration of single-cell and spatial transcriptomics data. Designed
for computational and experimental biologists, it supports preprocessed
datasets in `Seurat`, `SingleCellExperiment` and `AnnData` objects from
R and Python workflows. Users can visualize cell populations and gene
expression in embeddings and spatial views, compare clustering
resolutions using trees and overlays, and explore cluster-marker,
conserved-marker and differential-expression tables. A gene scratchpad
tracks genes of interest across visualization modules, while metadata
filters, expression filters and interactive cell selections enable
focused investigation of cell populations. Plots, selected cells and
filtered tables can be exported for reporting and downstream analysis.
An integrated project browser organizes multiple datasets and analyses
for local use or server-based sharing with collaborators (package
version: 0.99.2).

### Introduction

`cascadeR` is an R package for exploring and sharing single-cell and
spatial transcriptomics results designed to help computational and
experimental biologists collaboratively investigate their data.

`cascadeR` works with preprocessed datasets organized into projects and
analyses, bringing clustering-resolution comparisons and marker-table
exploration together in one interface. You can use it after a
Bioconductor analysis to inspect `SingleCellExperiment` objects and
precomputed results, such as
*[DESeq2](https://bioconductor.org/packages/3.24/DESeq2)* pseudobulk
differential-expression tables, then export selected cells or filtered
tables for further analysis in R. `cascadeR` also supports `Seurat` and
`AnnData` inputs to let you explore results from both R and Python
ecosystems in the same app.

A distinctive strength of `cascadeR` is its integrated support for
comparing analysis results and following up on biological findings.
Dedicated clustering-resolution trees and embedding overlays help you
examine how cell groups change across resolutions. Marker tables bring
cluster, conserved-marker and differential-expression results together,
with filters for resolution, assay and group. You can choose candidate
genes from these tables and keep track of them with a shared gene
scratchpad for use across expression and spatial plots, and combine cell
selections with metadata and expression filters to investigate
populations of interest. Finally, `cascadeR` includes a project browser
to help organize a range of existing analyses without generating a
separate app for each project.

In this vignette, we prepare small example datasets, organize it for
`cascadeR`, and explore the main features.

### Install cascadeR

Install cascadeR from Bioconductor using
[`BiocManager::install`](https://bioconductor.github.io/BiocManager/reference/install.html).

``` r

# first check to see if BiocManager is available
if(!requireNamespace('BiocManager', quietly=TRUE)){
  install.packages('BiocManager')
}

BiocManager::install('cascadeR')
```

### Get example data

Now we load a small dataset with 80 cells and 230 features. It contains
two dimension reductions: *pca* and *tsne*.

``` r

library(Seurat)
#> Loading required package: SeuratObject
#> Loading required package: sp
#> 'SeuratObject' was built under R 4.6.0 but the current version is
#> 4.6.2; it is recomended that you reinstall 'SeuratObject' as the ABI
#> for R may have changed
#> 
#> Attaching package: 'SeuratObject'
#> The following objects are masked from 'package:base':
#> 
#>     intersect, t
#> v6.0 adds significant improvements in speed and efficiency, particularly for large datasets.
#> For more information, see https://satijalab.org/seurat/articles/announcements.

data("pbmc_small", package="SeuratObject")

pbmc_small
#> An object of class Seurat 
#> 230 features across 80 samples within 1 assay 
#> Active assay: RNA (230 features, 20 variable features)
#>  3 layers present: counts, data, scale.data
#>  2 dimensional reductions calculated: pca, tsne
```

### Inspect the metadata

Next, let’s take a look at the metadata of this object.

``` r

head(pbmc_small)
#>                   orig.ident nCount_RNA nFeature_RNA RNA_snn_res.0.8
#> ATGCCAGAACGACT SeuratProject         70           47               0
#> CATGGCCTGTGCAT SeuratProject         85           52               0
#> GAACCTGATGAACC SeuratProject         87           50               1
#> TGACTGGATTCTCA SeuratProject        127           56               0
#> AGTCAGACTGCACA SeuratProject        173           53               0
#> TCTGATACACGTGT SeuratProject         70           48               0
#> TGGTATCTAAACAG SeuratProject         64           36               0
#> GCAGCTCTGTTTCT SeuratProject         72           45               0
#> GATATAACACGCAT SeuratProject         52           36               0
#> AATGTTGACAGTCA SeuratProject        100           41               0
#>                letter.idents groups RNA_snn_res.1
#> ATGCCAGAACGACT             A     g2             0
#> CATGGCCTGTGCAT             A     g1             0
#> GAACCTGATGAACC             B     g2             0
#> TGACTGGATTCTCA             A     g2             0
#> AGTCAGACTGCACA             A     g2             0
#> TCTGATACACGTGT             A     g1             0
#> TGGTATCTAAACAG             A     g1             0
#> GCAGCTCTGTTTCT             A     g1             0
#> GATATAACACGCAT             A     g1             0
#> AATGTTGACAGTCA             A     g1             0
```

There are two columns with standard quality control metrics:

- *nCount_RNA*
- *nFeature_RNA*

In addition, there are two columns with cell clusters calculated at two
resolutions. Higher resolutions correspond to more/smaller cell
clusters.

- *RNA_snn_res.0.8*: resolution = 0.8, 2 clusters
- *RNA_snn_res.1*: resolution = 1, 3 clusters

We visualize the resolution = `1.0` clustering using
[`Seurat::DimPlot`](https://satijalab.org/seurat/reference/DimPlot.html):

``` r

Seurat::DimPlot(pbmc_small, group.by='RNA_snn_res.1')
```

![](cascadeR_files/figure-html/dimplot-1.png)

### Marker detection

Next, we calculate gene markers to characterize individual clusters for
one of the resolutions using the
[`Seurat::FindAllMarkers`](https://satijalab.org/seurat/reference/FindAllMarkers.html)
function. Setting
[`Idents()`](https://satijalab.github.io/seurat-object/reference/Idents.html)
here to `RNA_snn_res.0.8` sets the cell groups to clusters at resolution
= `0.8`.

``` r

Idents(pbmc_small) <- pbmc_small$RNA_snn_res.0.8
df <- FindAllMarkers(pbmc_small)
#> Calculating cluster 0
#> For a (much!) faster implementation of the Wilcoxon Rank Sum Test,
#> (default method for FindMarkers) please install the presto package
#> --------------------------------------------
#> install.packages('devtools')
#> devtools::install_github('immunogenomics/presto')
#> --------------------------------------------
#> After installation of presto, Seurat will automatically use the more 
#> efficient implementation (no further action necessary).
#> This message will be shown once per session
#> Calculating cluster 1
```

Now we have marker genes for each of the clusters at this resolution.

``` r

head(df)
#>               p_val avg_log2FC pct.1 pct.2    p_val_adj cluster   gene
#> S100A8 6.102871e-14  -6.525729 0.075 0.926 1.403660e-11       0 S100A8
#> TYMP   4.087494e-13  -3.512621 0.151 0.963 9.401236e-11       0   TYMP
#> S100A9 1.093387e-11  -5.546585 0.151 0.852 2.514790e-09       0 S100A9
#> LYZ    7.726663e-11  -3.033164 0.453 1.000 1.777132e-08       0    LYZ
#> IFITM3 1.120932e-10  -3.285522 0.075 0.815 2.578143e-08       0 IFITM3
#> CST3   2.732858e-10  -2.469198 0.321 0.963 6.285574e-08       0   CST3
```

We often like to compare different resolutions, so let’s do the same for
resolution = `1.0`.

``` r

Idents(pbmc_small) <- pbmc_small$RNA_snn_res.1
df2 <- FindAllMarkers(pbmc_small)
#> Calculating cluster 0
#> Calculating cluster 1
#> Calculating cluster 2
```

You can combine multiple such marker gene tables for use with `cascadeR`
to compare, e.g. different resolutions, “assays” or arbitrary “groups”.
To do this, we concatenate our two marker gene sets and add a
“resolution” column.

``` r

df$resolution <- '0.8'
df2$resolution <- '1.0'

marker_df <- rbind(df, df2)
```

### Save results

Next, we save our results in a temporary directory.

``` r

example_dir <- tempfile('cascader-')
dir.create(example_dir)
obj_path <- file.path(example_dir, 'seurat_pbmc_small.Rds')
marker_path <- file.path(example_dir, 'allmarkers_combined.tsv')

saveRDS(pbmc_small, obj_path, compress=FALSE)
write.table(marker_df, marker_path, sep='\t', row.names=FALSE, quote=FALSE)
```

We will also save a `SingleCellExperiment` version of the same object.

``` r

sce <- Seurat::as.SingleCellExperiment(pbmc_small)
sce_obj_path <- file.path(example_dir, 'sce_pbmc_small.Rds')
saveRDS(sce, sce_obj_path, compress=FALSE)
```

For the `AnnData` example, we use a prebuilt `.h5ad` version of
`pbmc_small` included with `cascadeR`. It contains normalized expression
in `X`, raw counts in the `counts` layer, cell and gene metadata,
variable-gene flags, and the PCA and t-SNE embeddings. Using the bundled
file avoids setting up Python while building this vignette. The
generation script is included in `scripts/generate_pbmc_small_h5ad.R` in
the installed package.

``` r

anndata_obj_path <- system.file(
  'extdata', 'anndata_pbmc_small.h5ad', package='cascadeR', mustWork=TRUE
)
```

### First Run

Load the `cascadeR` package.

``` r

library(cascadeR)
```

After completing Data Organization below, run the app. The launch
examples set `CASCADE_ACCESS_YAML` for this R session so the app saves
its access settings in the temporary workspace.

``` r

Sys.setenv(CASCADE_ACCESS_YAML=example_dir)
run_cascade()
```

To run on a fixed port, e.g. when using remote servers with SSH port
forwarding, specify `port` within a list of options.

``` r

Sys.setenv(CASCADE_ACCESS_YAML=example_dir)
run_cascade(options=list(port=12345, launch.browser=FALSE))
```

Then access cascadeR by opening the URL: `http://127.0.0.1:12345`

### Data Organization

Next, we organize the data in a directory structure that `cascadeR` can
easily navigate, in a `data` folder inside the temporary workspace. You
can think of this as your “CascadeR projects” space and it should look
something like this:

``` bash
data/
  └─ my-project
     ├─ pbmc_small
     │  ├─ seurat_pbmc_small.Rds
     │  └─ allmarkers.tsv
     ├─ pbmc_small_sce
     │  ├─ sce_pbmc_small.Rds
     │  └─ allmarkers.tsv
     └─ pbmc_small_anndata
        ├─ anndata_pbmc_small.h5ad
        └─ allmarkers.tsv
```

Two things to note:

- *Projects* are subfolders in the data area, while *analyses* are
  subfolders within projects. For instance, in the above example,
  `my-project` is the project name and `pbmc_small` is the analysis
  name. This 2-level hierarchy allows us to have multiple analyses
  using, e.g different analysis parameters, within a single project.

- `cascadeR` uses file extensions, e.g. `.Rds` or `.h5ad`, to figure out
  what data to read. You can have two kinds of files in an *analysis*
  folder:

  - Pre-processed single-cell/spatial object

    - `.Rds` (*[Seurat](https://CRAN.R-project.org/package=Seurat)* or
      *[SingleCellExperiment](https://bioconductor.org/packages/3.24/SingleCellExperiment)*)
    - `.h5ad` (*[anndata](https://CRAN.R-project.org/package=anndata)*)

  - Marker tables: Three types of marker tables are supported (`.tsv` or
    `.csv`):

    - Marker genes for a cluster (compared to everything else).

      - Output from Seurat’s `FindMarkers` or `FindAllMarkers` or
        scanpy’s `sc.tl.rank_genes_groups` are supported.
      - Filenames must contain the string *allmarkers*.

    - Conserved marker genes across samples.

      - Output from Seurat’s `FindConservedMarkers`.
      - Filenames must contain the string *consmarkers*.

    - Differential expression analysis, from comparing cell clusters or
      from pseudo-bulk analysis.

      - Output from Seurat’s `FindMarkers` or pseudo-bulk analysis from
        *[DESeq2](https://bioconductor.org/packages/3.24/DESeq2)* are
        supported.
      - Filenames must contain the string *demarkers*.

    - Marker gene tables supports special columns, “resolution”,
      “assay”, “group” to combine multiple sets of results for joint
      viewing. If any of these columns are present, corresponding
      filters will be shown to allow filtering to show specific results
      subsets.

    - If multiple marker gene tables of a particular type are found in
      the same *analysis* folder, they are concatenated together with
      the file name encoded in the “group” column.

To make things simple, we provide a helper function
`add_cascade_analysis` to set up projects in the cascadeR data folder.
So, first we create a data directory for `cascadeR`.

``` r

data_dir <- file.path(example_dir, 'data')
dir.create(data_dir)
```

Next, we run `add_cascade_analysis` with the RDS file and marker table
path specified. By default, this function prints out the commands to be
run - to actually run them, we use `execute = TRUE`.

``` r

add_cascade_analysis(
  obj_path=obj_path,
  data_dir=data_dir,
  project='my-project',
  analysis='pbmc_small',
  cluster_markers=marker_path,
  execute=TRUE,
  overwrite=TRUE
)
#> 
#> - Data directory:"/tmp/RtmpyXPlS0/cascader-277333778c11/data" already exists
#> 
#> - Project directory:"/tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project" does not exist. Creating it
#> 
#> mkdir -p /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project
#> - Analysis directory "/tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small" does not exist, creating it
#> 
#> mkdir -p /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small
#> Setting up project:
#> ln -s /tmp/RtmpyXPlS0/cascader-277333778c11/seurat_pbmc_small.Rds /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small/seurat_pbmc_small.Rds
#> ln -s /tmp/RtmpyXPlS0/cascader-277333778c11/allmarkers_combined.tsv /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small/allmarkers.tsv
#> 
#> All done! Remember to add "/tmp/RtmpyXPlS0/cascader-277333778c11/data" to Cascade data areas to view new analysis
```

Do the same thing with the `SingleCellExperiment` dataset. Since it
contains the same cells and expression values, we reuse the marker table
calculated above.

``` r

add_cascade_analysis(
  obj_path=sce_obj_path,
  data_dir=data_dir,
  project='my-project',
  analysis='pbmc_small_sce',
  cluster_markers=marker_path,
  execute=TRUE,
  overwrite=TRUE
)
#> 
#> - Data directory:"/tmp/RtmpyXPlS0/cascader-277333778c11/data" already exists
#> 
#> - Project directory:"/tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project" already exists
#> - Analysis directory "/tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small_sce" does not exist, creating it
#> 
#> mkdir -p /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small_sce
#> Setting up project:
#> ln -s /tmp/RtmpyXPlS0/cascader-277333778c11/sce_pbmc_small.Rds /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small_sce/sce_pbmc_small.Rds
#> ln -s /tmp/RtmpyXPlS0/cascader-277333778c11/allmarkers_combined.tsv /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small_sce/allmarkers.tsv
#> 
#> All done! Remember to add "/tmp/RtmpyXPlS0/cascader-277333778c11/data" to Cascade data areas to view new analysis
```

Finally, add the `AnnData` dataset.

``` r

add_cascade_analysis(
  obj_path=anndata_obj_path,
  data_dir=data_dir,
  project='my-project',
  analysis='pbmc_small_anndata',
  cluster_markers=marker_path,
  execute=TRUE,
  overwrite=TRUE
)
#> 
#> - Data directory:"/tmp/RtmpyXPlS0/cascader-277333778c11/data" already exists
#> 
#> - Project directory:"/tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project" already exists
#> - Analysis directory "/tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small_anndata" does not exist, creating it
#> 
#> mkdir -p /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small_anndata
#> Setting up project:
#> ln -s /home/runner/work/_temp/Library/cascadeR/extdata/anndata_pbmc_small.h5ad /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small_anndata/anndata_pbmc_small.h5ad
#> ln -s /tmp/RtmpyXPlS0/cascader-277333778c11/allmarkers_combined.tsv /tmp/RtmpyXPlS0/cascader-277333778c11/data/my-project/pbmc_small_anndata/allmarkers.tsv
#> 
#> All done! Remember to add "/tmp/RtmpyXPlS0/cascader-277333778c11/data" to Cascade data areas to view new analysis
```

### Initial setup

The first time you run cascadeR, you will be asked to specify where your
data is located with a modal dialog. Enter the path stored in
`data_dir`, then click ‘OK’.

![](images/01_first_run.png)

Now cascadeR will automatically refresh and you will see
`data/my-project` in the “Available Projects” menu, and in a project
table. Clicking on the project name in the project table will open up a
second analysis table listing `pbmc_small`, `pbmc_small_sce` and
`pbmc_small_anndata` as available datasets. These will also be listed in
the “Available Datasets” menu. Click on the analysis table or choose
from the “Available Datasets” dropdown menu to select the
`SingleCellExperiment` dataset. Then click ‘Go’ to load the data.

![](images/02_pre_load.png)

Now cascadeR will load the data and switch to the “Summary” tab.

### General layout

The interface of CascadeR consists of a clean tabbed layout to organize
various modules, a main central panel for content, a sidebar containing
various settings and ‘Gene scratchpad’ buttons and a “Take a tour”
button at the top for a quick visual introduction.

![](images/03_layout.png)

### Feature overview

Now you can explore the dataset further using cell embeddings,
e.g. tSNE.

![](images/04_tsne.png)

Visualize marker gene expression using dotplots,

![](images/05_dotplot.png)

and feature plots

![](images/06_featureplot.png)

and investigate gene candidates using “Cell Markers” module.

![](images/07_marker_tables.png)

CascadeR provides many more features to allow extensive exploration of
single-cell datasets.

- Cell-embeddings, spatial views or marker plots support lasso selection
  to select cells of interest. These selections can be used to create
  custom filters for the data or downloaded for further analysis.
- Marker tables can be directly clicked to select genes which can then
  be added to the gene scratchpad and tracked across the whole app.
- Custom filters can be created for cells based on metadata, gene
  expression or cell selection and saved throughout a session.
- All plots can be saved to PDF and marker tables downloaded to TSVs.
- Support for on-disk `.h5ad` data and configurable downsampling
  controls enables local exploration of large datasets.

For multi-user environments, CascadeR also supports authentication using
*[shinymanager](https://CRAN.R-project.org/package=shinymanager)*. First
create local credentials:

``` r

# Create user database
credentials <- data.frame(
  user = c('shinymanager'),
  password = c('12345'),
  admin = c(TRUE),
  stringsAsFactors = FALSE
)

# Initialize the database
credentials_path <- file.path(example_dir, 'credentials.sqlite')
shinymanager::create_db(
  credentials_data = credentials,
  sqlite_path = credentials_path,
  passphrase = 'admin_passphrase'
)
```

Then, supply these credentials when running the app:

``` r

# Run with authentication and separate access settings
auth_dir <- file.path(example_dir, 'access-auth')
dir.create(auth_dir, showWarnings=FALSE)
Sys.setenv(CASCADE_ACCESS_YAML=auth_dir)
run_cascade(credentials=credentials_path, passphrase='admin_passphrase')
```

### Summary

In summary, `cascadeR` provides a modular, interactive Shiny environment
for post-analysis exploration of single-cell and spatial transcriptomics
datasets. Rather than focusing on a single plot type, `cascadeR`
provides a project-oriented browser for pre-processed `Seurat`,
`SingleCellExperiment` and `AnnData` datasets, with support for common
dimensional reductions, spatial coordinates, metadata summaries,
clustering-resolution comparisons, marker tables, and gene-expression
visualizations.

`cascadeR` adds to the Bioconductor single-cell ecosystem providing a
sophisticated interactive tool that makes it easier to ask complex
questions of processed single-cell/spatial transcriptomics data and
accelerate the process of scientific discovery for biologists and
computational scientists alike. Other tools with comparable
functionality include
[CELLxGENE](https://github.com/chanzuckerberg/cellxgene) that provides
advanced population exploration and annotation capabilities,
[ShinyCell](https://github.com/SGDDNB/ShinyCell) that allows shareable
app generation and *[iSEE](https://bioconductor.org/packages/3.24/iSEE)*
that offers a configurable panel framework. However, `cascadeR`’s
combination of thoughtful features, cross-platform interoperability,
marker table browsing, cell selection & filtering and in-built user and
project management makes it a great choice as a sharing platform in a
collaborative environment.

Future development will focus on improving scalability and
interoperability, including support for HDF5-backed
`SingleCellExperiment` objects, integration with
*[igvShiny](https://bioconductor.org/packages/3.24/igvShiny)* to support
linked multiome data exploration, migration of AnnData interchange
workflows to `r BiocStyle::Biocpkg('anndataR')`, and additional
performance improvements for large datasets. Planned usability
improvements include local configuration files for customizing app
defaults and a bookmarking feature to save analysis state.

## sessionInfo

``` r

sessionInfo()
#> R version 4.6.2 (2026-10-29)
#> Platform: x86_64-pc-linux-gnu
#> Running under: Ubuntu 26.04.1 LTS
#> 
#> Matrix products: default
#> BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3 
#> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.32.so;  LAPACK version 3.12.0
#> 
#> locale:
#>  [1] LC_CTYPE=C.UTF-8       LC_NUMERIC=C           LC_TIME=C.UTF-8       
#>  [4] LC_COLLATE=C.UTF-8     LC_MONETARY=C.UTF-8    LC_MESSAGES=C.UTF-8   
#>  [7] LC_PAPER=C.UTF-8       LC_NAME=C              LC_ADDRESS=C          
#> [10] LC_TELEPHONE=C         LC_MEASUREMENT=C.UTF-8 LC_IDENTIFICATION=C   
#> 
#> time zone: UTC
#> tzcode source: system (glibc)
#> 
#> attached base packages:
#> [1] stats     graphics  grDevices utils     datasets  methods   base     
#> 
#> other attached packages:
#> [1] cascadeR_0.99.2    Seurat_6.0.1       SeuratObject_5.4.0 sp_2.2-4          
#> [5] BiocStyle_2.40.0  
#> 
#> loaded via a namespace (and not attached):
#>   [1] RcppAnnoy_0.0.23            shinythemes_1.2.0          
#>   [3] later_1.4.8                 tibble_3.3.1               
#>   [5] R.oo_1.27.1                 polyclip_1.10-7            
#>   [7] fastDummies_1.7.6           shinymanager_1.2.0         
#>   [9] lifecycle_1.0.5             rprojroot_2.1.1            
#>  [11] globals_0.20.0              lattice_0.23-1             
#>  [13] MASS_7.3-66                 magrittr_2.0.5             
#>  [15] plotly_4.12.1               sass_0.5.0                 
#>  [17] rmarkdown_2.32              jquerylib_0.1.4            
#>  [19] yaml_2.3.12                 shinyBS_0.65.0             
#>  [21] httpuv_1.6.17               otel_0.3.0                 
#>  [23] sctransform_0.4.3           askpass_1.2.1              
#>  [25] spam_2.11-4                 reticulate_1.47.0          
#>  [27] cowplot_1.2.0               pbapply_1.7-5              
#>  [29] DBI_1.4.0                   RColorBrewer_1.1-3         
#>  [31] abind_1.4-8                 Rtsne_0.17                 
#>  [33] GenomicRanges_1.64.0        purrr_1.2.2                
#>  [35] R.utils_2.13.0              ggraph_2.2.2               
#>  [37] BiocGenerics_0.58.1         tweenr_2.0.3               
#>  [39] IRanges_2.46.0              S4Vectors_0.50.3           
#>  [41] ggrepel_0.9.8               irlba_2.4.1                
#>  [43] listenv_1.1.0               RSpectra_0.16-2            
#>  [45] parallelly_1.50.0           pkgdown_2.2.1              
#>  [47] codetools_0.2-20            DelayedArray_0.38.2        
#>  [49] DT_0.34.0                   ggforce_0.6.0              
#>  [51] tidyselect_1.2.1            farver_2.1.2               
#>  [53] viridis_0.6.5               shinyWidgets_0.9.1         
#>  [55] matrixStats_1.5.0           stats4_4.6.2               
#>  [57] Seqinfo_1.2.0               jsonlite_2.0.0             
#>  [59] tidygraph_1.3.1             progressr_1.1.0            
#>  [61] ggridges_0.5.7              systemfonts_1.3.6          
#>  [63] tools_4.6.2                 ragg_1.6.0                 
#>  [65] ica_1.0-3                   Rcpp_1.1.2                 
#>  [67] glue_1.8.1                  gridExtra_2.3.1            
#>  [69] SparseArray_1.12.3          xfun_0.63                  
#>  [71] MatrixGenerics_1.24.0       dplyr_1.2.1                
#>  [73] withr_3.0.3                 BiocManager_1.30.27        
#>  [75] fastmap_1.2.0               clustree_0.5.1             
#>  [77] openssl_3.0.0               shinyjs_2.1.1              
#>  [79] digest_0.6.39               R6_2.6.1                   
#>  [81] mime_0.13                   textshaping_1.1.0          
#>  [83] colorspace_2.1-4            scattermore_1.2            
#>  [85] anndata_0.8.0               RSQLite_3.54.1             
#>  [87] R.methodsS3_1.8.2           UpSetR_1.4.1               
#>  [89] tidyr_1.3.2                 generics_0.1.4             
#>  [91] pls_2.9-0                   data.table_1.18.6.1        
#>  [93] graphlayouts_1.3.0          httr_1.4.9                 
#>  [95] htmlwidgets_1.6.4           S4Arrays_1.12.1            
#>  [97] uwot_0.2.5                  pkgconfig_2.0.3            
#>  [99] gtable_0.3.6                blob_1.3.0                 
#> [101] S7_1.0.1                    SingleCellExperiment_1.34.0
#> [103] XVector_0.52.0              htmltools_0.5.9            
#> [105] dotCall64_1.2               bookdown_0.48              
#> [107] rintrojs_0.3.4              scales_1.4.0               
#> [109] Biobase_2.72.0              png_0.1-9                  
#> [111] knitr_1.52                  tzdb_0.5.0                 
#> [113] reshape2_1.4.5              nlme_3.1-171               
#> [115] cachem_1.1.0                stringr_1.6.0              
#> [117] KernSmooth_2.23-27          parallel_4.6.2             
#> [119] shinycssloaders_1.1.0       desc_1.4.3                 
#> [121] pillar_1.11.1               grid_4.6.2                 
#> [123] vctrs_0.7.4                 RANN_2.6.3                 
#> [125] promises_1.5.0              billboarder_0.5.2          
#> [127] xtable_1.8-8                cluster_2.1.8.3            
#> [129] evaluate_1.0.5              readr_2.2.0                
#> [131] cli_3.6.6                   compiler_4.6.2             
#> [133] rlang_1.3.0                 sortable_0.6.0             
#> [135] future.apply_1.21.0         labeling_0.4.3             
#> [137] plyr_1.8.9                  fs_2.1.0                   
#> [139] stringi_1.8.9               viridisLite_0.4.3          
#> [141] assertthat_0.2.1            Matrix_1.7-6               
#> [143] RcppHNSW_0.7.0              scrypt_0.1.6               
#> [145] hms_1.1.4                   patchwork_1.3.2            
#> [147] bit64_4.8.6                 future_1.83.0              
#> [149] ggplot2_4.0.5               learnr_0.11.6              
#> [151] shiny_1.16.0                SummarizedExperiment_1.42.0
#> [153] igraph_2.3.4                memoise_2.0.1              
#> [155] bslib_0.12.0                bit_4.6.0                  
#> [157] ape_5.8-1
```
