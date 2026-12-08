args <- commandArgs(trailingOnly = TRUE)
runnertemp <- args[[1]]
ghworkspace <- args[[2]]

cov <- covr::package_coverage(
  quiet = FALSE,
  clean = FALSE,
  install_path = file.path(runnertemp, "package")
)
print(cov)
write.table(
  covr::percent_coverage(cov),
  file = file.path(ghworkspace, "local_cov.Rout"),
  row.names = FALSE,
  col.names = FALSE
)
