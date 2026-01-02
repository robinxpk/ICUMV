# install packages from below and restart VSCode (I guess)
# If not working, check:
# https://github.com/REditorSupport/vscode-R/wiki/Plot-viewer

libs = c(
    "remotes", # Install R packages from github
    "survival",
    "tidyverse",
    "ggplot2",
    "multicore", # used by mboost package for multicore cv
    "doParallel", # Used to fit models in parallel
    "doRNG",      # Used to fit models in parallel
    "ggrepel", # Used in plots to avoid overlapping text labels
    "testthat", # For unit testing
    "DIZtools", # To evaluate NA == NA to TRUE
    "mboost",
    "gratia", # For fitted smooth terms
    "discSurv", # For discrete survival (i.e. residual caclulation)
    "GGally",
    "withr", # To securely open files and write content (used for logging)
    "knitr", # To write prettified log messages
    "assertthat", # For asserting statements that are vital
    "languageserver", # Required for R extension
    "msm",
    "RhpcBLASctl",
    "pammtools", # For Piecewise exponential models
    "viridis", # Color maps
    "maps"
)
install.packages(libs)

# need to be installed via GitHub as via install.packages clashes with installed R version
remotes::install_github("mlr-org/mlr3proba@*release")
remotes::install_github("mlr-org/mlr3extralearners@*release")

# For plots:
remotes::install_github("nx10/httpgd")
# NOTE: If httpgd is not working (again), use browser plotting (i.e. https://www.rdocumentation.org/packages/httpgd/versions/1.2.0)
    # 1) Run: httpgd::hgd() 
    # 2) Copy Pasta / Click link to display plots in browser
