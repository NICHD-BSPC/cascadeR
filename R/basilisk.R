cascade_env <- basilisk::BasiliskEnvironment(
  envname="cascade_env",
  pkgname=packageName(),
  packages=c(
    "python==3.14.7",
    "anndata==0.13.3.post0",
    "plotly==7.0.0",
    "kaleido==1.3.0",
    "numpy==2.5.3"
  )
)
