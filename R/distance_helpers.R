# Compute pairwise distances within a single matrix; returns a distance vector.
universal_distance = function(x, dist_fun, unit, ndim, ...){
  validate_dist_fun(dist_fun)
  if (dist_fun %in% philentropy::getDistMethods()){
    return(philentropy::distance(x, method = dist_fun, test.na = FALSE,
                                 unit = unit, as.dist.obj = TRUE,
                                 mute.message = TRUE, ...))
  } else if (dist_fun == "dtw") {
    require_dtwclust()
    return(dtw_dist(x, ndim = ndim, ...))
  } else if (requireNamespace("proxy", quietly = TRUE) && dist_fun %in% names(summary(proxy::pr_DB)$names)) {
    return(as.vector(proxy::dist(x, method = dist_fun,
                                 auto_convert_data_frames = FALSE, ...)))
  }
  stop_unsupported_dist_fun(dist_fun)
}
# Compute DTW distances for a matrix; returns a distance vector.
dtw_dist = function(x, ndim, ...){
  x_list = split.data.frame(x, seq_len(nrow(x)))
  x_list = lapply(x_list, function(x, ndim) matrix(as.vector(x), ncol = ndim), ndim = ndim)
  proxy::dist(x_list, method = "dtw_basic", ...)
}

# Compute distances between rows of two matrices; returns a distance matrix.
universal_dist_many_many = function(x, y, dist_fun, unit, ndim, ...){
  validate_dist_fun(dist_fun)
  if (dist_fun %in% philentropy::getDistMethods()){
    return(philentropy::dist_many_many(x, y,
                                       method = dist_fun,
                                       testNA = FALSE, unit = unit, ...))
  } else if (dist_fun == "dtw") {
    require_dtwclust()
    return(dtw_dist_many_many(x, y, ndim = ndim, ...))
  } else if (requireNamespace("proxy", quietly = TRUE) && dist_fun %in% names(summary(proxy::pr_DB)$names)) {
    return(proxy_dist_many_many(x, y, method = dist_fun, ...))
  }
  stop_unsupported_dist_fun(dist_fun)
}

validate_dist_fun = function(dist_fun) {
  if (!is.character(dist_fun) || length(dist_fun) != 1 ||
      is.na(dist_fun) || !nzchar(dist_fun)) {
    stop("`dist_fun` must be a single, non-empty character string.",
         call. = FALSE)
  }
}

require_dtwclust = function() {
  if (!requireNamespace("dtwclust", quietly = TRUE)) {
    stop("`dist_fun = \"dtw\"` requires the optional package `dtwclust`.",
         call. = FALSE)
  }
}

stop_unsupported_dist_fun = function(dist_fun) {
  stop(
    sprintf(
      paste0(
        "Unsupported `dist_fun`: \"%s\". Use a method from ",
        "`philentropy::getDistMethods()`, a registered `proxy` method, ",
        "or \"dtw\"."
      ),
      dist_fun
    ),
    call. = FALSE
  )
}

# Compute proxy distances between rows of two matrices; returns a distance matrix.
proxy_dist_many_many = function(x, y, method, ...){
  nrows_x = nrow(x)
  nrows_y = nrow(y)
  dist_mat = matrix(nrow = nrows_x, ncol = nrows_y)
  for (i in 1:nrows_x){
    for (j in 1:nrows_y){
      mat = rbind(x[i, ], y[j, ])
      dist_mat[i, j] =  as.vector(proxy::dist(mat, method = method,
                                          auto_convert_data_frames = FALSE, ...))
    }
  }
  return(dist_mat)
}
# Compute DTW distances between rows of two matrices; returns a distance matrix.
dtw_dist_many_many = function(x, y, ndim, ...){
  nrows_x = nrow(x)
  nrows_y = nrow(y)
  dist_mat = matrix(nrow = nrows_x, ncol = nrows_y)
  for (i in 1:nrows_x){
    for (j in 1:nrows_y){
      dist_mat[i, j] = dtw_multidim(x[i, ], y[j, ], ndim, ...)
    }
  }
  return(dist_mat)
}

# Compute DTW distance between two multi-dimensional vectors; returns a scalar.
dtw_multidim = function(x, y, ndim, ...){
  mat1 = matrix(unlist(x), ncol = ndim)
  mat2 = matrix(unlist(y), ncol = ndim)
  dtwclust::dtw_basic(mat1, mat2, error.check = FALSE, ...)
}

# Build a region-value accessor using cached or on-demand extraction; returns a function(i) -> matrix.
get_region_values = function(v, raster, optimize_for) {
  if (optimize_for == "speed") {
    n_regions = length(v)
    vals_list = vector(mode = "list", length = n_regions)
    for (i in seq_len(n_regions)) {
      vals_list[[i]] = terra::extract(raster, v[i], ID = FALSE, raw = TRUE)
    }
    function(i) vals_list[[i]]
  } else {
    function(i) terra::extract(raster, v[i], ID = FALSE, raw = TRUE)
  }
}

# Sample rows from a region's value matrix; returns a (possibly sampled) matrix.
sample_region_values = function(vals, sample_size, min_size = 0, replace = FALSE) {
  if (sample_size < 1) {
    size = max(sample_size * nrow(vals), min_size)
    vals = vals[sample(nrow(vals), size = size, replace = replace), , drop = FALSE]
  } else if (sample_size > 1) {
    vals = vals[sample(nrow(vals), size = min(c(nrow(vals), sample_size))), , drop = FALSE]
  }
  vals
}
