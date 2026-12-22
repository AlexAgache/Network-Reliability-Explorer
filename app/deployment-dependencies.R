# The Explorer detects optional network packages by name at run time.
# Static dependency discovery needs these packages listed explicitly.
regularized_network_packages <- function() {
  c(qgraph = requireNamespace("qgraph", quietly = TRUE),
    glasso = requireNamespace("glasso", quietly = TRUE))
}
