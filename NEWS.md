# cascadeR

## v0.99.3

Add Bioconductor workflow to vignette.

## v0.99.2

Address bioconductor review comments/suggestions:

- migrate to `basilisk` from `reticulate::use_virtualenv`.
- use `tempfile()/tempdir()` for vignette instead of user
  home directory.
- add tests for Seurat/SingleCellExperiment/AnnData objects
  & package example `.h5ad` in `inst/extdata`.

## v0.99.1

minor updates to fix Bioconductor check NOTEs.

## v0.99.0

- cascadeR submitted to bioconductor for review
