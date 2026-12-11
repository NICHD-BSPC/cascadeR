# test gene expression data extraction for supported object types
for (obj_type in c("seurat", "SingleCellExperiment", "anndata")) {
  test_that(paste("get_marker_plot_data selects expression and embeddings for", obj_type), {
    # use the pbmc_small dataset as in the vignette
    utils::data("pbmc_small", package = "SeuratObject", envir = environment())

    # first we build the internal app object using respective objects
    # then set up args for the function call
    if (obj_type == "seurat") {
      app_object <- function() {
        list(obj_type = "seurat", rds = pbmc_small, metadata = pbmc_small[[]])
      }
      args <- function() list(assay = "RNA", slot = "data", dimred = "tsne")
      embedding_columns <- colnames(SeuratObject::Embeddings(pbmc_small, "tsne"))
    } else if (obj_type == "SingleCellExperiment") {
      obj <- Seurat::as.SingleCellExperiment(pbmc_small)
      app_object <- function() {
        list(obj_type = "SingleCellExperiment", rds = obj,
             metadata = as.data.frame(SummarizedExperiment::colData(obj)))
      }
      args <- function() {
        list(assay = SingleCellExperiment::mainExpName(obj), slot = "logcounts",
             dimred = "TSNE")
      }
      embedding_columns <- colnames(SingleCellExperiment::reducedDim(obj, "TSNE"))
    } else {
      # Locate an existing environment without calling obtainEnvironmentPath(),
      # which can install Python dependencies as a side effect.
      if (basilisk::useSystemDir()) {
        env_path <- system.file("basilisk", "cascade_env", package = "cascadeR")
      } else {
        env_path <- file.path(
          basilisk::getExternalDir(), "cascadeR",
          as.character(utils::packageVersion("cascadeR")), "cascade_env"
        )
      }

      # skip if env not found - to avoid time-consuming env build during tests
      python <- basilisk::getPythonBinary(env_path)
      skip_if(!nzchar(env_path) || !file.exists(python),
              "cascadeR's basilisk environment is not installed")

      # Passing the existing path prevents basilisk from creating an environment.
      proc <- basilisk::basiliskStart(env_path, shared = FALSE, fork = FALSE)
      on.exit(basilisk::basiliskStop(proc), add = TRUE)
      path <- system.file(
        "extdata", "anndata_pbmc_small.h5ad", package = "cascadeR", mustWork = TRUE
      )
      obj <- basilisk::basiliskRun(
        proc,
        function(store, path) {
          store$adata <- anndata::read_h5ad(path, backed = "r")
          list(obs = store$adata$obs, var = store$adata$var,
               obsm = store$adata$obsm)
        },
        path = path,
        persist = TRUE
      )

      # Mirror the app's metadata-only state and persistent backed file handle.
      app_object <- function() {
        list(obj_type = "anndata", rds = obj, metadata = obj$obs,
             anndata_proc = proc)
      }
      args <- function() list(assay = NULL, slot = NULL, dimred = "X_tsne")
      embedding_columns <- c("tsne1", "tsne2")
    }

    # extract expression from Seurat object
    expression <- SeuratObject::LayerData(pbmc_small, assay = "RNA", layer = "data")
    cells <- colnames(pbmc_small)[c(1, 4, 17, 35, 60, 80)]
    genes <- rownames(pbmc_small)[c(10, 3, 1)]

    # Filtering retains the original cell order; gene columns follow the request.
    result <- get_marker_plot_data(
      genes, app_object, filtered = rev(cells), args = args, reduction = TRUE
    )
    expect_identical(result$rn, cells)
    expect_identical(tail(names(result), length(genes)), genes)
    expect_equal(
      unname(as.matrix(result[, genes])),
      unname(t(as.matrix(expression[genes, cells]))),
      tolerance = 1e-6
    )
    expect_equal(
      unname(as.matrix(result[, embedding_columns])),
      unname(SeuratObject::Embeddings(pbmc_small, "tsne")[cells, ])
    )
    expect_equal(as.character(result$RNA_snn_res.1),
                 as.character(pbmc_small[[]][cells, "RNA_snn_res.1"]))

    # A single cell/gene must still produce one correctly labelled data-frame row.
    single <- get_marker_plot_data(
      genes[1], app_object, filtered = cells[1], args = args
    )
    expect_identical(single$rn, cells[1])
    expect_identical(tail(names(single), 1), genes[1])
    expect_equal(single[[genes[1]]], as.numeric(expression[genes[1], cells[1]]),
                 tolerance = 1e-6)
  })
}
