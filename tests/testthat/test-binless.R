get_os <- function(){
  sysinf <- Sys.info()
  if (!is.null(sysinf)){
    os <- sysinf['sysname']
    if (os == 'Darwin')
      os <- "osx"
  } else { ## mystery machine
    os <- .Platform$OS.type
    if (grepl("^darwin", R.version$os))
      os <- "osx"
    if (grepl("linux-gnu", R.version$os))
      os <- "linux"
  }
  tolower(os)
}

test_that("cont vpc binless vpcstats are correct", {
  skip_on_cran()

  obs_data <- tidyvpc::obs_data
  sim_data <- tidyvpc::sim_data

  ## Subest MDV = 0
  obs_data <- obs_data[MDV == 0]
  sim_data <- sim_data[MDV == 0]

  vpc <- observed(obs_data, x = TIME, y = DV )
  vpc <- simulated(vpc, sim_data, y = DV)
  vpc <- binless(vpc)
  vpc <- suppressWarnings(vpcstats(vpc))


  os <- get_os()

  if(os == "windows"){
    location <-system.file("extdata/Binless","stats.csv",package="tidyvpc")
  } else {
    location <-system.file("extdata/Binless","stats_l.csv",package="tidyvpc")
  }

  stats <- fread(location, colClasses = c(qname = "factor"))

  #str(stats)

  #str(vpc$stats)
  #Check for equality, dispatches to data.table::all.equal method
  expect_equal(
    vpc$stats,
    stats,
    tolerance = 0.003
  )
})

test_that("cont vpc binless stratification vpcstats are correct", {
  skip_on_cran()

  obs_data <- tidyvpc::obs_data
  sim_data <- tidyvpc::sim_data

  ## Subest MDV = 0
  obs_data <- obs_data[MDV == 0]
  sim_data <- sim_data[MDV == 0]

  vpc <- observed(obs_data, x = TIME, y = DV )
  vpc <- simulated(vpc, sim_data, y = DV)
  vpc <- stratify(vpc, ~ GENDER + STUDY)
  vpc <- binless(vpc)
  vpc <- suppressWarnings(vpcstats(vpc))

  os <- get_os()

  if(os == "windows"){
    location <-system.file("extdata/Binless","strat_stats.csv",package="tidyvpc")
  } else {
    location <-system.file("extdata/Binless","strat_stats_l.csv",package="tidyvpc")
  }

  stats <- fread(location, colClasses = c(qname = "factor"))

  #Check for equality, dispatches to data.table::all.equal method
  expect_equal(
    vpc$stats,
    stats,
    tolerance = 0.001
  )
})

test_that("cont vpc predcorrect binless vpcstats are correct", {
  skip_on_cran()

  obs_data <- obs_data[MDV == 0]
  sim_data <- sim_data[MDV == 0 ]
  sim_data <- sim_data[REP %% 2 == 1]
  obs_data$PRED <- sim_data[REP == 1, PRED]
  vpc <- observed(obs_data, x=TIME, y=DV)
  vpc <- simulated(vpc, sim_data, y=DV)
  vpc <- predcorrect(vpc, pred = PRED)
  vpc <- binless(vpc)
  vpc <- suppressWarnings(vpcstats(vpc))

  os <- get_os()

  if(os == "windows"){
    location <-system.file("extdata/Binless","predcor_stats.csv",package="tidyvpc")
  } else {
    location <-system.file("extdata/Binless","predcor_stats_l.csv",package="tidyvpc")
  }

  stats <- fread(location, colClasses = c(qname = "factor"))

  expect_equal(vpc$stats, 
               stats, 
               tolerance = 0.003)
})

test_that("cont vpc binless censoring vpcstats are correct", {
  skip_on_cran()
  obs_data <- obs_data[MDV == 0]
  sim_data <- sim_data[MDV == 0]

  obs_data$LLOQ <- 50

  vpc <- observed(obs_data, x = TIME, y = DV )
  vpc <- simulated(vpc, sim_data, y = DV)
  vpc <- censoring(vpc, blq=(DV < LLOQ), lloq=LLOQ)
  vpc <- binless(vpc)
  vpc <- suppressWarnings(vpcstats(vpc))
  expect_true(any(is.na(vpc$stats$y)))

  obs_data$LLOQ <- ifelse(obs_data$GENDER == "M", 50, 25)

  vpc <- observed(obs_data, x = TIME, y = DV )
  vpc <- simulated(vpc, sim_data, y = DV)
  vpc <- censoring(vpc, blq=(DV < LLOQ), lloq=LLOQ)
  vpc <- stratify(vpc, ~ GENDER)
  vpc <- binless(vpc)

  vpc <- suppressWarnings(vpcstats(vpc))
  expect_true(any(is.na(vpc$stats$y)) && !is.null(vpc$stats$GENDER))
})

test_that("binless censoring vpcstats keeps the row order of the input data", {
  skip_on_cran()
  obs_data <- obs_data[MDV == 0]
  sim_data <- sim_data[MDV == 0 & REP <= 20]

  vpc <- observed(obs_data, x = TIME, y = DV)
  vpc <- simulated(vpc, sim_data, y = DV)
  vpc <- censoring(vpc, blq = (DV < 25), lloq = 25)
  obs_x <- copy(vpc$obs$x)
  sim_x <- copy(vpc$sim$x)

  binless_vpc <- suppressWarnings(vpcstats(binless(vpc)))
  expect_identical(vpc$obs$x, obs_x)
  expect_identical(vpc$sim$x, sim_x)

  binned <- vpcstats(binning(vpc, bin = NTIME))
  fresh <- vpcstats(binning(censoring(simulated(observed(obs_data, x = TIME, y = DV), sim_data, y = DV), blq = (DV < 25), lloq = 25), bin = NTIME))
  expect_equal(binned$stats, fresh$stats)
})

test_that("binless stratified censoring uses the lloq of each stratum", {
  skip_on_cran()
  obs_data <- obs_data[MDV == 0]
  obs_data$LLOQ <- ifelse(obs_data$STUDY == "Study A", 50, 25)
  sim_data <- sim_data[MDV == 0 & REP <= 10]
  sim_study <- rep(obs_data$STUDY, 10)

  vpc <- observed(obs_data, x = TIME, y = DV)
  vpc <- simulated(vpc, sim_data, y = DV)
  vpc <- censoring(vpc, blq = (DV < LLOQ), lloq = LLOQ)
  vpc <- stratify(vpc, ~ STUDY)
  vpc <- suppressWarnings(vpcstats(binless(vpc)))

  for (study in c("Study A", "Study B")) {
    alone <- observed(obs_data[STUDY == study], x = TIME, y = DV)
    alone <- simulated(alone, sim_data[sim_study == study], y = DV)
    alone <- censoring(alone, blq = (DV < LLOQ), lloq = LLOQ)
    alone <- suppressWarnings(vpcstats(binless(alone)))
    expect_equal(vpc$pctblq[STUDY == study, .(x, y, lo, md, hi)], alone$pctblq[, .(x, y, lo, md, hi)], ignore_attr = TRUE)
  }
})

test_that("cat vpc binless vpcstats are correct", {
  skip_on_cran()
  obs_cat_data <- tidyvpc::obs_cat_data
  sim_cat_data <- tidyvpc::sim_cat_data

  vpc <- observed(obs_cat_data, x = agemonths, y = zlencat )
  vpc <- simulated(vpc, sim_cat_data, y = DV)
  vpc <- binless(vpc)
  vpc <- suppressWarnings(vpcstats(vpc, vpc.type = "categorical"))

  os <- get_os()

  if(os == "windows"){
    location <-system.file("extdata/Binless","cat_stats.csv",package="tidyvpc")
  } else {
    location <-system.file("extdata/Binless","cat_stats_l.csv",package="tidyvpc")
  }

  stats <- fread(location, colClasses = c(pname = "factor"))
  setkeyv(stats, c("x"))

  # Check for equality, dispatches to data.table::all.equal method.
  # If this fails on Linux with "Different number of rows" (duplicate key at
  # x=12, pname=prob1 under OpenBLAS: 175 vs 174 unique keys), collapse
  # observed stats in vpcstats categorical binless with
  # unique(pobs, by = c(names(strat), "x", "pname")) before joining simulated
  # quantiles. Do not unique() on all columns; GAM fitted y at the same x can
  # differ by ULP so those rows do not collapse.
  expect_equal(vpc$stats, stats)
})

test_that("cat vpc binless stratification vpcstats are correct", {
  skip_on_cran()
  obs_cat_data <- tidyvpc::obs_cat_data
  sim_cat_data <- tidyvpc::sim_cat_data

  vpc <- observed(obs_cat_data, x = agemonths, y = zlencat )
  vpc <- simulated(vpc, sim_cat_data, y = DV)
  vpc <- stratify(vpc, ~ Country_ID_code)
  vpc <- binless(vpc)
  vpc <- suppressWarnings(vpcstats(vpc, vpc.type = "categorical"))

  os <- get_os()

  if(os == "windows"){
    location <-system.file("extdata/Binless","cat_strat_stats.csv",package="tidyvpc")
  } else {
    location <-system.file("extdata/Binless","cat_strat_stats_l.csv",package="tidyvpc")
  }

  stats <- fread(location, colClasses = c(pname = "factor"))
  setkeyv(stats, c(names(vpc$strat), "x"))


  #Check for equality, dispatches to data.table::all.equal method
  expect_equal(vpc$stats, stats)
})


test_that("binless.tidyvpcobj returns correct errors and warnings", {
  obs_data <- obs_data[MDV == 0]
  sim_data <- sim_data[MDV == 0]
  obs_data$PRED <- sim_data[REP == 1, PRED]
  vpc <- observed(obs_data, x=TIME, y=DV)
  vpc <- simulated(vpc, sim_data, y=DV)

  # setting optmize = FALSE without specifying lambda or sp
  expect_error(binless(vpc, optimize = FALSE),
               regexp = "Set optimize = TRUE if no lambda or sp arguments specified",
               fixed = TRUE)
  
  #loess.ypc argument is deprecated
  expect_warning(binless(vpc, loess.ypc = TRUE),
                 regexp = "The loess.ypc argument is deprecated and will be ignored. Usage of `binless()` with `predcorrect()` will now perform LOESS prediction corrected VPC by default.",
                 fixed = TRUE)
  
})

test_that("binless.tidyvpcobj uses supplied lambda and span if optimize = FALSE", {
  # continuous VPC
  skip_on_cran()
  obs_data <- obs_data[MDV == 0]
  sim_data <- sim_data[MDV == 0]
  obs_data$PRED <- sim_data[REP == 1, PRED]
  vpc <- observed(obs_data, x=TIME, y=DV)
  vpc <- simulated(vpc, sim_data, y=DV)
  vpc <- stratify(vpc, ~ GENDER)
  
  user_lambda <- data.frame(GENDER_F = c(2,4,2), GENDER_M = c(1.9,3,2.25))
  
  vpc <- binless(vpc, lambda = user_lambda, span = c(0.5, 0.8))
  vpc <- predcorrect(vpc, pred = PRED)
  
  expect_true(vpc$vpc.method$loess.ypc)
  expect_equal(vpc$vpc.method$lambda, user_lambda)
  expect_equal(vpc$vpc.method$span, c(0.5, 0.8))
  
  vpc <- suppressWarnings(vpcstats(vpc))
  expect_s3_class(vpc, "tidyvpcobj")
})


