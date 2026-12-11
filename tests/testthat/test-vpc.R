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

test_that("censored values are returned as NA in the vpcdb and not plotted (#80)", {
  obs <- simple_data$obs[simple_data$obs$MDV == 0, ]
  sim <- simple_data$sim[simple_data$sim$MDV == 0, ]
  db <- vpc(sim = sim, obs = obs, lloq = 20, vpcdb = TRUE)
  expect_false(any(is.infinite(db$obs$dv)))
  expect_equal(is.na(db$obs$dv), obs$DV < 20)
  # without correction, simulated values are kept (prediction intervals)
  expect_equal(db$sim$dv, sim$DV)
  db_u <- vpc(sim = sim, obs = obs, uloq = 100, vpcdb = TRUE)
  expect_equal(is.na(db_u$obs$dv), obs$DV > 100)
  # censored observations are not drawn (internal -Inf, or NA in the vpcdb)
  db_plot <- vpc(sim = sim, obs = obs, lloq = 20, show = list(obs_dv = TRUE), vpcdb = TRUE)
  for (d in list(db, db_plot)) {
    lyr <- geom_obs_dv_continuous(d, show = TRUE, vpc_theme = new_vpc_theme())
    expect_equal(nrow(lyr$data), sum(obs$DV >= 20))
    expect_true(all(is.finite(lyr$data$dv)))
  }
  expect_silent(ggplot2::ggplot_build(plot_vpc(db_plot)))
  expect_silent(ggplot2::ggplot_build(
    vpc(sim = sim, obs = obs, lloq = 20, show = list(obs_dv = TRUE))
  ))
  # log_y floor does not overwrite censored values
  db_log <- vpc(sim = sim, obs = obs, lloq = 20, log_y = TRUE, log_y_min = 25, vpcdb = TRUE)
  expect_equal(is.na(db_log$obs$dv), obs$DV < 20)
  expect_true(all(db_log$obs$dv[!is.na(db_log$obs$dv)] >= 25))
  expect_s3_class(plot_vpc(db_log), "ggplot")
  # pcVPC: obs and sim are censored, although lloq is cleared
  db_pc <- suppressWarnings(vpc(sim = sim, obs = obs, lloq = 20, pred_corr = TRUE, vpcdb = TRUE))
  expect_equal(is.na(db_pc$obs$dv), obs$DV < 20)
  expect_equal(is.na(db_pc$sim$dv), sim$DV < 20)
  # vpc_cens: observed values are censored, simulated values are kept
  db_cens <- vpc_cens(sim = sim, obs = obs, lloq = 20, vpcdb = TRUE)
  expect_equal(is.na(db_cens$obs$dv), obs$DV < 20)
  expect_equal(db_cens$sim$dv, sim$DV)
  # integer DV is unchanged without censoring
  obs_int <- obs
  obs_int$DV <- as.integer(round(obs_int$DV))
  expect_type(vpc(sim = sim, obs = obs_int, vpcdb = TRUE)$obs$dv, "integer")
  # observed data only
  db_obs <- vpc(obs = obs, lloq = 20, vpcdb = TRUE)
  expect_equal(is.na(db_obs$obs$dv), obs$DV < 20)
  # simulated data only: `obs` element is kept (as NULL)
  sim2 <- sim[sim$REP <= 2, ]
  expect_true("obs" %in% names(vpc(sim = sim2, lloq = 20, vpcdb = TRUE)))
  expect_true("obs" %in% names(vpc_cens(sim = sim2, lloq = 20, vpcdb = TRUE)))
  # a value equal to an infinite limit is not censored
  obs_inf <- obs
  obs_inf$DV[1] <- -Inf
  db_linf <- vpc_cens(sim = sim, obs = obs_inf, lloq = -Inf, vpcdb = TRUE)
  expect_equal(db_linf$obs$dv[1], -Inf)
  # a missing limit does not give an error
  expect_equal(vpc(sim = sim, obs = obs, lloq = NA_real_, vpcdb = TRUE)$obs$dv, obs$DV)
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
