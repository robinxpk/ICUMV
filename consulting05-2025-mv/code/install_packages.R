# View Plots:
# install packages from below and restart VSCode (I guess)
# If not working, check:
# https://github.com/REditorSupport/vscode-R/wiki/Plot-viewer

libs = c(
    "remotes", # Install R packages from github
    "pammtools", # For Piecewise exponential models
    "survival",
    "etm",
    "mvna",
    "tidyverse",
    "ggplot2",
    "assertthat", # For asserting statements that are vital
    "languageserver" # Required for R extension
)
install.packages(libs)

# For plots:
remotes::install_github("nx10/httpgd")