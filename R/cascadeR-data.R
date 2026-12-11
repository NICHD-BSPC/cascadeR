#' Small PBMC dataset in AnnData format
#'
#' An AnnData version of [SeuratObject::pbmc_small], containing 80 peripheral
#' blood mononuclear cells (PBMCs) and 230 genes. This file is used to demonstrate
#' AnnData input in the cascadeR vignette.
#'
#' @format
#' An AnnData file in HDF5 format (`.h5ad`), installed at
#' `extdata/anndata_pbmc_small.h5ad`, with the following components:
#' \describe{
#'   \item{`X`}{Sparse normalized RNA expression, with 80 cells in rows and
#'     230 genes in columns, stored as 32-bit floating-point values.}
#'   \item{`obs`}{Cell metadata, indexed by cell names, including `orig.ident`,
#'     `nCount_RNA`, `nFeature_RNA`, `RNA_snn_res.0.8`, `RNA_snn_res.1`,
#'     `letter.idents`, and `groups`.}
#'   \item{`var`}{Gene metadata, indexed by gene names, including the original
#'     variable-feature statistics and a logical `highly_variable` flag.}
#'   \item{`obsm["X_pca"]`}{PCA embeddings for the 80 cells, with 19 components.}
#'   \item{`obsm["X_tsne"]`}{Two-dimensional t-SNE embeddings for the 80 cells.}
#'   \item{`layers["counts"]`}{Sparse raw RNA counts, with the same cell and gene
#'     ordering as `X`.}
#' }
#'
#' @details
#' Use `system.file()` to locate the file, as shown in the examples. It can be
#' registered with [add_cascade_analysis()] and opened in cascadeR.
#'
#' The file is generated from the RNA assay of `pbmc_small` using
#' `scripts/generate_pbmc_small_h5ad.R`, included in the installed package.
#' The script transposes the expression matrices to AnnData's cells-by-genes
#' orientation, preserves the metadata and embeddings, and writes the file
#' with gzip compression using cascadeR's basilisk-managed Python environment.
#'
#' @source [SeuratObject::pbmc_small], distributed with the SeuratObject package.
#' @seealso [add_cascade_analysis()]
#' @examples
#' h5ad_path <- system.file(
#'   "extdata", "anndata_pbmc_small.h5ad", package = "cascadeR", mustWork = TRUE
#' )
#' file.exists(h5ad_path)
#'
#' @name anndata_pbmc_small
#' @aliases anndata_pbmc_small.h5ad
#' @docType data
#' @keywords datasets
NULL
