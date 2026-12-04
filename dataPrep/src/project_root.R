# Accept the project parent, the repo or dataPrep as the current directory.
roots <- c(getwd(), dirname(getwd()), dirname(dirname(getwd())))
found <- roots[dir.exists(file.path(roots, "prairie/dataPrep")) &
               dir.exists(file.path(roots, "prairie_saved/data"))]
if (!length(found)) {
  for (paths in c("~/lab_paths.R","C:/lab_paths.R")) {
    if (file.exists(paths)) { source(paths); found <- local.path; break }
  }
}
if (!length(found)) stop("Run from the folder containing prairie and prairie_saved")
local.path <- normalizePath(found[1])
