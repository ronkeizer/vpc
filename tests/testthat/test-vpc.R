test_that("vpc for continuous data works", {
  tmp <- simple_data
  obj <- vpc(sim = tmp$sim, obs = tmp$obs, vpcdb=TRUE)

  expect_true(
    all(c("obs", "sim", "aggr_obs", "vpc_dat", "stratify", "bins") %in% names(obj)),
    info="vpc returned proper object"
  )

# print(round(sum(obj$vpc_dat$q50.med),2))
# print(round(sum(obj$vpc_dat$q50.low),2))
# print(round(sum(obj$vpc_dat$q5.med),2))
# print(round(sum(obj$vpc_dat$q95.med),2))
# print(round(sum(obj$vpc_dat$bin_mid),2))
# print(round(sum(obj$aggr_obs$obs50),2))
  expect_equal(
    sum(obj$vpc_dat$q50.med),
    636.98,
    tolerance=1e-5,
    info="vpc parsed data correctly"
  )
  expect_equal(
    sum(obj$vpc_dat$q50.med),
    636.98,
    tolerance=1e-5,
    info="vpc parsed data correctly"
  )
  expect_equal(
    sum(obj$vpc_dat$q50.low),
    556.89,
    tolerance=1e-5,
    info="vpc parsed data correctly"
  )
  expect_equal(
    sum(obj$vpc_dat$q5.med),
    297.14,
    tolerance=1e-5,
    info="vpc parsed data correctly"
  )
  expect_equal(
    sum(obj$vpc_dat$q95.med),
    1324.86,
    tolerance=1e-5,
    info="vpc parsed data correctly"
  )
  expect_equal(
    sum(obj$vpc_dat$bin_mid),
    40.75,
    tolerance=1e-5,
    info="vpc parsed data correctly"
  )
  expect_equal(
    sum(obj$aggr_obs$obs50),
    621.77,
    tolerance=1e-5,
    info="vpc parsed data correctly"
  )
  expect_s3_class(
    plot_vpc(obj), "ggplot"
    # vpc plot succeeded
  )

  ## without obs:
  obj2 <- vpc(sim = tmp$sim, vpcdb=TRUE)
  expect_s3_class(
    plot_vpc(obj2), "ggplot"
    # "vpc plot succeeded"
  )
})

test_that("vpc for continuous data with pred-correction and censored data works", {
  tmp <- simple_data
  tmp$sim <- tmp$sim %>%
    dplyr::mutate(DV = IPRED)
  obj1 <- vpc(sim = tmp$sim, obs = tmp$obs, vpcdb=TRUE)
  obj2 <- vpc(sim = tmp$sim, obs = tmp$obs, lloq = 1.1, vpcdb=TRUE)
  expect_equal(as.numeric(tail(obj2$aggr_obs,1)), c(1, 11, NA_real_, 13.375, 67.56, 12, 10, 12.5875))
})

test_that("missing DV is dropped with a warning and never treated as censored (#80)", {
  obs <- simple_data$obs[simple_data$obs$MDV == 0, ]
  sim <- simple_data$sim[simple_data$sim$MDV == 0, ]
  obs_na <- obs
  obs_na$DV[1:5] <- NA
  # without lloq: previously an error from quantile_cens()
  expect_warning(
    db <- vpc(sim = sim, obs = obs_na, vpcdb = TRUE),
    "5 record\\(s\\) with a missing \\(NA\\) dependent variable removed from observed data"
  )
  expect_equal(nrow(db$obs), nrow(obs) - 5)
  db_ref <- vpc(sim = sim, obs = obs[-(1:5), ], vpcdb = TRUE)
  expect_equal(db$aggr_obs, db_ref$aggr_obs)

  # with lloq: NA is not counted as censored, same result as dropping the rows
  expect_warning(
    db <- vpc(sim = sim, obs = obs_na, lloq = 20, vpcdb = TRUE),
    "removed from observed data"
  )
  db_ref <- vpc(sim = sim, obs = obs[-(1:5), ], lloq = 20, vpcdb = TRUE)
  expect_equal(db$aggr_obs, db_ref$aggr_obs)

  # missing simulated DV
  sim_na <- sim
  sim_na$DV[1:3] <- NA
  expect_warning(
    vpc(sim = sim_na, obs = obs, vpcdb = TRUE),
    "3 record\\(s\\) with a missing \\(NA\\) dependent variable removed from simulated data"
  )
})

test_that("censored values are returned as NA with direction in `cens` and not plotted (#80)", {
  obs <- simple_data$obs[simple_data$obs$MDV == 0, ]
  sim <- simple_data$sim[simple_data$sim$MDV == 0, ]
  db <- vpc(sim = sim, obs = obs, lloq = 20, vpcdb = TRUE)
  # censored dv is NA (compatible with vpc <= 1.2.4), direction is in `cens`
  expect_false(any(is.infinite(db$obs$dv)))
  expect_equal(is.na(db$obs$dv), obs$DV < 20)
  expect_equal(db$cens$obs %in% "lloq", obs$DV < 20)
  expect_equal(length(db$cens$obs), nrow(db$obs))
  expect_equal(length(db$cens$sim), nrow(db$sim))
  expect_equal(cens_dv(db, "obs") == -Inf, obs$DV < 20)
  db_u <- vpc(sim = sim, obs = obs, uloq = 100, vpcdb = TRUE)
  expect_equal(db_u$cens$obs %in% "uloq", obs$DV > 100)
  expect_equal(cens_dv(db_u, "obs") == Inf, obs$DV > 100)
  # without censoring, `cens` is all NA
  db_none <- vpc(sim = sim, obs = obs, vpcdb = TRUE)
  expect_true(all(is.na(db_none$cens$obs)))
  # censored observations are not drawn
  lyr <- geom_obs_dv_continuous(db, show = TRUE, vpc_theme = new_vpc_theme())
  expect_equal(nrow(lyr$data), sum(obs$DV >= 20))
  expect_true(all(is.finite(lyr$data$dv)))
  db_show <- vpc(sim = sim, obs = obs, lloq = 20, show = list(obs_dv = TRUE), vpcdb = TRUE)
  expect_silent(ggplot2::ggplot_build(plot_vpc(db_show)))
  # log_y floor does not overwrite censored values
  db_log <- vpc(sim = sim, obs = obs, lloq = 20, log_y = TRUE, log_y_min = 25, vpcdb = TRUE)
  expect_equal(db_log$cens$obs %in% "lloq", obs$DV < 20)
  expect_true(all(db_log$obs$dv[!is.na(db_log$obs$dv)] >= 25))
  expect_s3_class(plot_vpc(db_log), "ggplot")
  # pcVPC: censoring direction is kept although lloq is cleared
  db_pc <- suppressWarnings(vpc(sim = sim, obs = obs, lloq = 20, pred_corr = TRUE, vpcdb = TRUE))
  expect_equal(db_pc$cens$obs %in% "lloq", obs$DV < 20)
  expect_equal(db_pc$cens$sim %in% "lloq", sim$DV < 20)
  # vpc_cens
  db_cens <- vpc_cens(sim = sim, obs = obs, lloq = 20, vpcdb = TRUE)
  expect_equal(db_cens$cens$obs %in% "lloq", obs$DV < 20)
  expect_equal(is.na(db_cens$obs$dv), obs$DV < 20)
})

test_that("vpcdb `cens` only flags values censored at a given limit", {
  obs <- simple_data$obs[simple_data$obs$MDV == 0, ]
  sim <- simple_data$sim[simple_data$sim$MDV == 0, ]
  # integer DV is kept as is without censoring
  obs_int <- obs
  obs_int$DV <- as.integer(round(obs_int$DV))
  db_int <- vpc(sim = sim, obs = obs_int, vpcdb = TRUE)
  expect_type(db_int$obs$dv, "integer")
  expect_true(all(is.na(db_int$cens$obs)))
  # Inf in the internal data always means censored: failed prediction-
  # corrections (PRED equal to the lower bound: division by zero) are excluded
  pred <- sim$PRED[sim$REP == 1]  # PRED is taken from the first replicate
  lb <- pred[pred > 0 & obs$DV > 20][1]
  warns <- character(0)
  db_pc <- withCallingHandlers(
    vpc(sim = sim, obs = obs, lloq = 20, pred_corr = TRUE,
        pred_corr_lower_bnd = lb, vpcdb = TRUE),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("Prediction-correction produced", warns)))
  bad <- pred == lb & obs$DV >= 20
  expect_true(any(bad))
  expect_equal(nrow(db_pc$obs), nrow(obs) - sum(bad))
  expect_false(any(is.infinite(db_pc$obs$dv)))
  expect_false(any(db_pc$cens$obs %in% "uloq"))
  expect_equal(db_pc$cens$obs %in% "lloq", obs$DV[!bad] < 20)
  # vpc_cens() keeps simulated values (fraction below lloq is calculated
  # from them), so they are not flagged
  db_cens <- vpc_cens(sim = sim, obs = obs, lloq = 20, vpcdb = TRUE)
  expect_true(all(is.na(db_cens$cens$sim)))
  expect_equal(db_cens$sim$dv, sim$DV)
  # vpc() without correction keeps simulated values for the prediction intervals
  db <- vpc(sim = sim, obs = obs, lloq = 20, vpcdb = TRUE)
  expect_true(all(is.na(db$cens$sim)))
  expect_false(anyNA(db$sim$dv))
  # ... also when they are infinite (e.g. log(0))
  sim_inf <- sim
  sim_inf$DV[1] <- -Inf
  db_inf <- vpc(sim = sim_inf, obs = obs, lloq = 20, vpcdb = TRUE)
  expect_true(all(is.na(db_inf$cens$sim)))
  expect_equal(db_inf$sim$dv[1], -Inf)
  db_cens_inf <- vpc_cens(sim = sim_inf, obs = obs, lloq = 20, vpcdb = TRUE)
  expect_true(all(is.na(db_cens_inf$cens$sim)))
  expect_equal(db_cens_inf$sim$dv, sim_inf$DV)
  # values equal to an infinite limit are not censored
  obs_inf <- obs
  obs_inf$DV[1] <- -Inf
  db_linf <- vpc_cens(sim = sim, obs = obs_inf, lloq = -Inf, vpcdb = TRUE)
  expect_true(all(is.na(db_linf$cens$obs)))
  expect_equal(db_linf$obs$dv[1], -Inf)
  # observed data only
  db_obs <- vpc(obs = obs, lloq = 20, vpcdb = TRUE)
  expect_equal(db_obs$cens$obs %in% "lloq", obs$DV < 20)
  expect_null(db_obs$cens$sim)
})

test_that("observed points of a categorical VPC are drawn", {
  obs <- simple_data$obs[simple_data$obs$MDV == 0, ]
  sim <- simple_data$sim[simple_data$sim$MDV == 0, ]
  obs$DV_CAT <- cut(obs$DV, c(-Inf, 25, 75, Inf), labels = FALSE)
  sim$DV_CAT <- cut(sim$DV, c(-Inf, 25, 75, Inf), labels = FALSE)
  db <- vpc_cat(sim = sim, obs = obs, obs_cols = list(dv = "DV_CAT"),
                sim_cols = list(dv = "DV_CAT"), vpcdb = TRUE)
  lyr <- geom_obs_dv_continuous(db, show = TRUE, vpc_theme = new_vpc_theme())
  expect_equal(nrow(lyr$data), sum(!is.na(db$obs$dv)))
  expect_gt(nrow(lyr$data), 0)
})

test_that("plot_vpc() does not keep `cens`, which grows with the simulated data", {
  obs <- simple_data$obs[simple_data$obs$MDV == 0, ]
  sim <- simple_data$sim[simple_data$sim$MDV == 0, ]
  plot_size <- function(n_sim) {
    db <- vpc(sim = sim[sim$REP <= n_sim, ], obs = obs, lloq = 20, vpcdb = TRUE)
    # as done downstream (nlmixr2plot): keep only what plot_vpc() draws
    db$sim <- utils::head(db$sim, 0L)
    db$obs <- utils::head(db$obs, 0L)
    length(serialize(plot_vpc(db), NULL))
  }
  expect_lte(plot_size(100) - plot_size(10), 1024)
})

test_that("observed upper percentile is drawn when lower percentile is censored (#122)", {
  db <- vpc(simple_data$sim, simple_data$obs, lloq = 1, vpcdb = TRUE)
  aggr <- as.data.frame(db$aggr_obs)
  last <- nrow(aggr)
  expect_true(is.na(aggr$obs5[last]))
  expect_false(is.na(aggr$obs95[last]))

  pl <- vpc(simple_data$sim, simple_data$obs, lloq = 1)
  built <- expect_no_warning(ggplot2::ggplot_build(pl))
  # find the observed percentile line layers by their y values
  line_data <- built$data[vapply(pl$layers, function(l) inherits(l$geom, "GeomLine"), logical(1))]
  ys <- lapply(line_data, function(d) d$y)
  upper <- Filter(function(y) length(y) == last && isTRUE(all.equal(y, aggr$obs95)), ys)
  expect_length(upper, 1)
  lower <- Filter(function(y) length(y) == last && isTRUE(all.equal(y[-last], aggr$obs5[-last])), ys)
  expect_length(lower, 1)
})
