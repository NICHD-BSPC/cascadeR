# Generate the AnnData example bundled with cascadeR.
# Run from the package source root with cascadeR and its dependencies installed:
#   Rscript --vanilla inst/scripts/generate_pbmc_small_h5ad.R
# Optionally supply a different output path as the first argument.
# The first run may create cascadeR's managed Python environment.

library(SeuratObject)

# set output path
output_path <-  file.path('inst', 'extdata', 'anndata_pbmc_small.h5ad')
dir.create(dirname(output_path), recursive=TRUE, showWarnings=FALSE)
output_path <- file.path(normalizePath(dirname(output_path)), basename(output_path))

# get 'pbmc_small' dataset
data('pbmc_small', package='SeuratObject')

# extract gene metadata
gene_metadata <- pbmc_small[['RNA']][[]]
gene_metadata$highly_variable <- rownames(gene_metadata) %in%
  VariableFeatures(pbmc_small[['RNA']])

# Pass only R objects into the worker; create and write AnnData inside it.
basilisk::basiliskRun(
  env=cascadeR:::cascade_env,
  shared=FALSE,
  fork=FALSE,
  fun=function(path, X, obs, var, obsm, counts){
    # AnnData uses cells x genes. X holds normalized expression for plotting.
    # The R anndata constructor forwards dtype, removed in Python anndata 0.13.
    # So we call Python directly and set the matrix dtype before construction.
    python_anndata <- reticulate::import('anndata', convert=FALSE)
    python_X <- reticulate::r_to_py(X)$astype('float32')
    adata <- python_anndata$AnnData(
      X=python_X,
      obs=reticulate::r_to_py(obs),
      var=reticulate::r_to_py(var),
      obsm=reticulate::r_to_py(obsm),
      layers=reticulate::r_to_py(list(counts=counts))
    )
    adata$write_h5ad(path, compression='gzip')

    invisible(NULL)
  },
  path=output_path,
  X=Matrix::t(LayerData(pbmc_small, assay='RNA', layer='data')),
  obs=pbmc_small[[]],
  var=gene_metadata,
  obsm=list(
    X_pca=Embeddings(pbmc_small, reduction='pca'),
    X_tsne=Embeddings(pbmc_small, reduction='tsne')
  ),
  counts=Matrix::t(LayerData(pbmc_small, assay='RNA', layer='counts'))
)

message('Wrote: ', output_path)
