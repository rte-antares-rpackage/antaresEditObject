

context("Function editCluster")


sapply(studies, function(study) {
  
  setup_study(study, sourcedir)
  opts <- antaresRead::setSimulationPath(studyPath, "input")
  
  
  test_that("Edit nominal capacity", {
    editCluster(area = "a", cluster_name = "peak", nominalcapacity = 10600, add_prefix = FALSE)
    res <- antaresRead::readClusterDesc()[area == "a" & cluster == "peak", nominalcapacity]
    expect_equal(res, 10600)
  })
  
  test_that("Edit time series", {
    editCluster(area = "a", cluster_name = "peak",
                time_series = rep(8, 8760), add_prefix = FALSE)
    res <- fread(file.path(opts$inputPath, "thermal", "series", "a", "peak", "series.txt"))
    expect_equal(res$V1, rep(8, 8760))
  })
  
  test_that("Edit pre-process data", {
    m <- matrix(5, nrow = 365, ncol = 6)
    editCluster(area = "a", cluster_name = "peak",
                prepro_data = m, add_prefix = FALSE)
    res <- fread(file.path(opts$inputPath, "thermal", "prepro", "a", "peak", "data.txt"))
    m_res <- as.matrix(res)
    dimnames(m_res) <- NULL
    expect_equal(m_res, m)
  })
  
  test_that("Edit pre-process modulation", {
    m <- matrix(1, nrow = 8760, ncol = 4)
    editCluster(area = "a", cluster_name = "peak",
                prepro_modulation = m, add_prefix = FALSE)
    res <- fread(file.path(opts$inputPath, "thermal", "prepro", "a", "peak", "modulation.txt"))
    m_res <- as.matrix(res)
    dimnames(m_res) <- NULL
    expect_equal(m_res, m)
  })
  
  
  
  # remove temporary study
  unlink(x = file.path(pathstd, "test_case"), recursive = TRUE)
  
})



# v860 ----
test_that("Edit cluster with pollutants params (new feature v8.6)",{
  
  opts_test <-createStudy(path = tempdir(), 
              study_name = "edit-cluster", 
              antares_version = "8.6.0")
  area_test="gr"
  opts_test <- createArea(name = area_test,opts = opts_test)

  bad_pollutants_param <- "not_a_list"
  testthat::expect_error(createCluster(
    area = area_test,
    cluster_name = "mycluster_pollutant",
    group = "Other",
    unitcount = as.integer(1),
    nominalcapacity = 100,
    list_pollutants = bad_pollutants_param,
    opts = opts_test), regexp = "'list_pollutants' must be a 'list'")
  
  pollutants_params <- list(
    "nh3"= 0.25, "nox"= 0.45, "pm2_5"= 0.25, 
    "pm5"= 0.25, "pm10"= 0.25, "nmvoc"= 0.25, "so2"= 0.25,
    "op1"= 0.25, "op2"= 0.25, "op3"= 0.25, 
    "op4"= 0.25, "op5"= 0.25, "co2"= NULL
  )
  
  opts_test<- createCluster(
    area = area_test, 
    cluster_name = "mycluster_pollutant",
    group = "Other",
    unitcount = 1,
    nominalcapacity = 8000,
    `min-down-time` = 0,
    `marginal-cost` = 0.010000,
    `market-bid-cost` = 0.010000, 
    list_pollutants = pollutants_params,
    time_series = matrix(rep(c(0, 8000), each = 24*364), ncol = 2),
    prepro_modulation = matrix(rep(c(1, 1, 1, 0), each = 24*365), ncol = 4),
    opts = opts_test
  )
  
  res_cluster <- antaresRead::readClusterDesc(opts = opts_test)
  
  # NULL as to effect to delete parameters
  opts_test <- editCluster(area = area_test, 
              cluster_name = levels(res_cluster$cluster)[1], 
              list_pollutants = list(
                "nh3"= 0.07, 
                "nox"= 0.07, 
                "pm2_5"= 0.07, 
                "pm5"= NULL), 
              add_prefix = FALSE,
              opts = opts_test)
  
  res_cluster <- antaresRead::readClusterDesc(opts = opts_test)
  
  res_cluster <- res_cluster[cluster %in% levels(res_cluster$cluster)[1]]
  
  vect_params <- as.vector(res_cluster[, c("nh3", 
                  "nox", 
                  "pm2_5")])
  
  # check values edited
  testthat::expect_true(all(c("nh3"= 0.07, 
                          "nox"= 0.07, 
                          "pm2_5"= 0.07) %in%
                          vect_params))
  
  # remove temporary study
  unlink(x = opts_test$studyPath, recursive = TRUE)
})

test_that("editCluster preserves section names when cluster_name is a factor", {
  opts_test <- suppressWarnings(
    createStudy(path = tempdir(), study_name = "edit-cluster-factor", antares_version = "8.6.0")
  )
  on.exit(unlink(x = opts_test$studyPath, recursive = TRUE), add = TRUE)

  area_test <- "at"
  opts_test <- createArea(name = area_test, opts = opts_test)
  cluster_names <- paste0("at_ccgt present ", 1:6)
  for (cl in cluster_names) {
    opts_test <- createCluster(
      area = area_test,
      cluster_name = cl,
      group = "gas",
      unitcount = 5,
      nominalcapacity = 100,
      add_prefix = FALSE,
      opts = opts_test
    )
  }

  desc <- antaresRead::readClusterDesc(opts = opts_test)
  expect_true(is.factor(desc$cluster))

  for (i in seq_len(nrow(desc))) {
    opts_test <- editCluster(
      area = desc$area[i],
      cluster_name = desc$cluster[i],
      `market-bid-cost` = 42,
      add_prefix = FALSE,
      opts = opts_test
    )
  }

  ini_path <- file.path(opts_test$inputPath, "thermal", "clusters", area_test, "list.ini")
  ini_data <- antaresRead::readIniFile(ini_path)
  expect_identical(names(ini_data), cluster_names)
  expect_true(all(vapply(ini_data, function(x) identical(x[["market-bid-cost"]], 42), logical(1))))
})

test_that("editCluster works with mapply and factor cluster names", {
  opts_test <- suppressWarnings(
    createStudy(path = tempdir(), study_name = "edit-cluster-mapply", antares_version = "8.6.0")
  )
  on.exit(unlink(x = opts_test$studyPath, recursive = TRUE), add = TRUE)

  area_test <- "at"
  opts_test <- createArea(name = area_test, opts = opts_test)
  cluster_names <- paste0("at_ccgt present ", 1:6)
  for (cl in cluster_names) {
    opts_test <- createCluster(
      area = area_test,
      cluster_name = cl,
      group = "gas",
      unitcount = 5,
      nominalcapacity = 100,
      add_prefix = FALSE,
      opts = opts_test
    )
  }

  desc <- antaresRead::readClusterDesc(opts = opts_test)
  mapply(
    FUN = editCluster,
    area = desc$area,
    cluster_name = desc$cluster,
    `market-bid-cost` = seq_len(nrow(desc)),
    MoreArgs = list(add_prefix = FALSE, opts = opts_test),
    SIMPLIFY = FALSE
  )

  ini_path <- file.path(opts_test$inputPath, "thermal", "clusters", area_test, "list.ini")
  ini_data <- antaresRead::readIniFile(ini_path)
  expect_identical(names(ini_data), cluster_names)
  expect_identical(
    unname(vapply(ini_data, function(x) x[["market-bid-cost"]], numeric(1))),
    as.numeric(seq_len(length(cluster_names)))
  )
})
