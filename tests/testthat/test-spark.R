################################################################################
# Unit tests for Spark auxiliary functions.
# Primary files: R/spark.R

################################################################################
testthat::test_that("env_flag", {
  testthat::skip_if_not_installed("withr")
  withr::local_envvar(c(BEETHOVEN_TEST_FLAG = NA_character_))

  # ----------------------------------------------------------------------------
  # Use the default when the variable is unset or empty.
  testthat::expect_false(beethoven:::env_flag("BEETHOVEN_TEST_FLAG"))
  testthat::expect_true(beethoven:::env_flag("BEETHOVEN_TEST_FLAG", TRUE))
  withr::with_envvar(c(BEETHOVEN_TEST_FLAG = ""), {
    testthat::expect_true(beethoven:::env_flag("BEETHOVEN_TEST_FLAG", TRUE))
  })

  # ----------------------------------------------------------------------------
  # Recognize each supported spelling, ignoring case.
  for (value in c("1", "TRUE", "Yes", "y")) {
    withr::with_envvar(c(BEETHOVEN_TEST_FLAG = value), {
      testthat::expect_true(beethoven:::env_flag("BEETHOVEN_TEST_FLAG"))
    })
  }
  for (value in c("0", "FALSE", "No", "n")) {
    withr::with_envvar(c(BEETHOVEN_TEST_FLAG = value), {
      testthat::expect_false(beethoven:::env_flag("BEETHOVEN_TEST_FLAG", TRUE))
    })
  }

  # ----------------------------------------------------------------------------
  # Reject an unrecognized nonempty value.
  withr::with_envvar(c(BEETHOVEN_TEST_FLAG = "maybe"), {
    testthat::expect_error(
      beethoven:::env_flag("BEETHOVEN_TEST_FLAG"),
      "BEETHOVEN_TEST_FLAG must be true or false.",
      fixed = TRUE
    )
  })
})

################################################################################
testthat::test_that("sql_identifier", {
  # ----------------------------------------------------------------------------
  # Quote vectors of names, including spaces, reserved words, and backticks.
  testthat::expect_identical(
    beethoven:::sql_identifier(c("site_id", "air temperature", "select")),
    c("`site_id`", "`air temperature`", "`select`")
  )
  testthat::expect_identical(
    beethoven:::sql_identifier(c("a`b`c", "")),
    c("`a``b``c`", "``")
  )
})

################################################################################
testthat::test_that("sql_string", {
  # ----------------------------------------------------------------------------
  # Quote vectors of literals and double every embedded single quote.
  testthat::expect_identical(
    beethoven:::sql_string(c("site A", "O'Brien's", "")),
    c("'site A'", "'O''Brien''s'", "''")
  )

  # ----------------------------------------------------------------------------
  # Preserve backslashes; SQL parser settings determine their interpretation.
  testthat::expect_identical(
    beethoven:::sql_string("a\\b"),
    "'a\\b'"
  )
})

################################################################################
testthat::test_that("env_integer", {
  testthat::skip_if_not_installed("withr")
  withr::local_envvar(c(BEETHOVEN_TEST_INTEGER = NA_character_))

  # ----------------------------------------------------------------------------
  # Convert the default to integer when the variable is unset or empty.
  testthat::expect_identical(
    beethoven:::env_integer("BEETHOVEN_TEST_INTEGER", 4),
    4L
  )
  withr::with_envvar(c(BEETHOVEN_TEST_INTEGER = ""), {
    testthat::expect_identical(
      beethoven:::env_integer("BEETHOVEN_TEST_INTEGER", 4),
      4L
    )
  })

  # ----------------------------------------------------------------------------
  # Read valid integers and allow zero when the minimum is zero.
  withr::with_envvar(c(BEETHOVEN_TEST_INTEGER = "8"), {
    testthat::expect_identical(
      beethoven:::env_integer("BEETHOVEN_TEST_INTEGER", 4),
      8L
    )
  })
  withr::with_envvar(c(BEETHOVEN_TEST_INTEGER = "0"), {
    testthat::expect_identical(
      beethoven:::env_integer("BEETHOVEN_TEST_INTEGER", 4, minimum = 0L),
      0L
    )
  })

  # ----------------------------------------------------------------------------
  # Reject values below the minimum, failed conversions, and integer overflow.
  for (value in c("0", "-1", "invalid", "2147483648")) {
    withr::with_envvar(c(BEETHOVEN_TEST_INTEGER = value), {
      testthat::expect_error(
        beethoven:::env_integer("BEETHOVEN_TEST_INTEGER", 4),
        "BEETHOVEN_TEST_INTEGER must be an integer greater than or equal to 1",
        fixed = TRUE
      )
    })
  }
})

################################################################################
testthat::test_that("spark_environment", {
  testthat::skip_if_not_installed("withr")

  # ----------------------------------------------------------------------------
  # Isolate the tests from the current Spark environment.
  variables <- c(
    "SPARK_CORES_MAX",
    "SPARK_EXECUTOR_CORES",
    "SPARK_EXECUTOR_MEMORY",
    "SPARK_SHUFFLE_PARTITIONS",
    "XGB_NUM_ROUND",
    "XGB_SEED",
    "XGB_MAX_ROWS",
    "XGB_MAX_FEATURES",
    "XGB_DATABASE",
    "XGBOOST_MAVEN_PACKAGE",
    "XGB_RESULTS_PATH",
    "XGB_NUM_WORKERS",
    "XGB_NTHREAD",
    "XGB_WAREHOUSE_DIR"
  )
  withr::local_envvar(stats::setNames(
    rep(NA_character_, length(variables)),
    variables
  ))
  workspace <- file.path(tempdir(), "beethoven-spark-test")

  # ----------------------------------------------------------------------------
  # Return documented defaults invisibly, with paths rooted in the workspace.
  result <- withVisible(beethoven:::spark_environment(workspace))
  testthat::expect_false(result$visible)
  testthat::expect_identical(
    result$value,
    list(
      chr_workdir = workspace,
      int_maxcores = 64L,
      int_executorcores = 2L,
      int_executormem = "2g",
      int_partitions = 32L,
      int_nround = 50L,
      int_seed = 20260904L,
      int_maxrows = 0L,
      int_maxfeatures = 0L,
      chr_database = "sedonadb",
      chr_xgboost_package = "ml.dmlc:xgboost4j-spark_2.13:3.4.0",
      chr_resultspath = file.path(workspace, "xgboost-results.rds"),
      int_nworkers = 32L,
      int_nthreads = 2L,
      chr_warehouse = file.path(workspace, "spark-warehouse")
    )
  )
  testthat::expect_identical(
    beethoven:::spark_environment(workspace, database = "custom")$chr_database,
    "custom"
  )

  # ----------------------------------------------------------------------------
  # Derive worker and thread counts, rounding down incomplete executors.
  withr::with_envvar(c(SPARK_CORES_MAX = "10", SPARK_EXECUTOR_CORES = "3"), {
    settings <- beethoven:::spark_environment(workspace)
    testthat::expect_identical(settings$int_nworkers, 3L)
    testthat::expect_identical(settings$int_nthreads, 3L)
  })

  # ----------------------------------------------------------------------------
  # Honor explicit environment overrides, including zero as a valid seed.
  withr::with_envvar(
    c(
      SPARK_CORES_MAX = "8",
      SPARK_EXECUTOR_CORES = "4",
      SPARK_EXECUTOR_MEMORY = "4g",
      SPARK_SHUFFLE_PARTITIONS = "16",
      XGB_NUM_ROUND = "100",
      XGB_SEED = "0",
      XGB_MAX_ROWS = "500",
      XGB_MAX_FEATURES = "20",
      XGB_DATABASE = "override",
      XGBOOST_MAVEN_PACKAGE = "example:package:1.0",
      XGB_RESULTS_PATH = file.path(workspace, "custom-results.rds"),
      XGB_NUM_WORKERS = "2",
      XGB_NTHREAD = "2",
      XGB_WAREHOUSE_DIR = file.path(workspace, "custom-warehouse")
    ),
    {
      testthat::expect_identical(
        beethoven:::spark_environment(workspace, database = "custom"),
        list(
          chr_workdir = workspace,
          int_maxcores = 8L,
          int_executorcores = 4L,
          int_executormem = "4g",
          int_partitions = 16L,
          int_nround = 100L,
          int_seed = 0L,
          int_maxrows = 500L,
          int_maxfeatures = 20L,
          chr_database = "override",
          chr_xgboost_package = "example:package:1.0",
          chr_resultspath = file.path(workspace, "custom-results.rds"),
          int_nworkers = 2L,
          int_nthreads = 2L,
          chr_warehouse = file.path(workspace, "custom-warehouse")
        )
      )
    }
  )

  # ----------------------------------------------------------------------------
  # Reject resource settings that exceed executor or total core limits.
  withr::with_envvar(c(SPARK_CORES_MAX = "4", SPARK_EXECUTOR_CORES = "8"), {
    testthat::expect_error(
      beethoven:::spark_environment(workspace),
      "SPARK_EXECUTOR_CORES cannot exceed SPARK_CORES_MAX.",
      fixed = TRUE
    )
  })
  withr::with_envvar(c(XGB_NTHREAD = "3"), {
    testthat::expect_error(
      beethoven:::spark_environment(workspace),
      "XGB_NTHREAD cannot exceed SPARK_EXECUTOR_CORES.",
      fixed = TRUE
    )
  })
  withr::with_envvar(c(SPARK_CORES_MAX = "4", XGB_NUM_WORKERS = "3"), {
    testthat::expect_error(
      beethoven:::spark_environment(workspace),
      paste0(
        "XGB_NUM_WORKERS=3 exceeds the configured capacity of 2 ",
        "simultaneous tasks"
      ),
      fixed = TRUE
    )
  })

  # ----------------------------------------------------------------------------
  # Unused cores within an executor cannot host another barrier task.
  withr::with_envvar(
    c(
      SPARK_CORES_MAX = "64",
      SPARK_EXECUTOR_CORES = "4",
      XGB_NUM_WORKERS = "21",
      XGB_NTHREAD = "3"
    ),
    {
      testthat::expect_error(
        beethoven:::spark_environment(workspace),
        paste0(
          "XGB_NUM_WORKERS=21 exceeds the configured capacity of 16 ",
          "simultaneous tasks (16 executors, 1 tasks per executor)."
        ),
        fixed = TRUE
      )
      withr::with_envvar(c(XGB_NUM_WORKERS = "16"), {
        testthat::expect_identical(
          beethoven:::spark_environment(workspace)$int_nworkers,
          16L
        )
      })
      # Multiple tasks per executor are valid when their threads fit.
      withr::with_envvar(c(XGB_NUM_WORKERS = "32", XGB_NTHREAD = "2"), {
        testthat::expect_identical(
          beethoven:::spark_environment(workspace)$int_nworkers,
          32L
        )
      })
    }
  )

  # ----------------------------------------------------------------------------
  # Round down both the executor count and the task count per executor.
  withr::with_envvar(
    c(
      SPARK_CORES_MAX = "10",
      SPARK_EXECUTOR_CORES = "3",
      XGB_NUM_WORKERS = "4",
      XGB_NTHREAD = "2"
    ),
    {
      testthat::expect_error(
        beethoven:::spark_environment(workspace),
        paste0(
          "XGB_NUM_WORKERS=4 exceeds the configured capacity of 3 ",
          "simultaneous tasks"
        ),
        fixed = TRUE
      )
    }
  )
})

################################################################################
testthat::test_that("Spark functions configure and own their connections", {
  testthat::skip_if_not_installed("sparklyr")
  testthat::skip_if_not_installed("withr")
  testthat::skip_if_not_installed("testthat", minimum_version = "3.2.0")

  # ----------------------------------------------------------------------------
  # Exercise connection setup without launching Spark or reading input files.
  withr::local_envvar(c(
    SPARK_CORES_MAX = "16",
    SPARK_EXECUTOR_CORES = "4",
    XGB_NUM_WORKERS = "8",
    XGB_NTHREAD = "2"
  ))
  existing <- list(id = "caller")
  connections <- list()
  disconnected <- list()
  fail_connect <- FALSE
  testthat::local_mocked_bindings(
    spark_config = function(...) list(),
    spark_connection_find = function(master, ...) {
      testthat::expect_identical(master, "spark://test-master:7077")
      existing
    },
    spark_connect = function(master, spark_home, config, app_name, ...) {
      if (fail_connect) {
        stop("test connection failure")
      }
      sc <- list(id = length(connections) + 1L)
      connections[[length(connections) + 1L]] <<- list(
        sc = sc,
        config = config,
        app_name = app_name
      )
      sc
    },
    spark_disconnect = function(sc, ...) {
      disconnected[[length(disconnected) + 1L]] <<- sc
      invisible(NULL)
    },
    spark_read_parquet = function(...) stop("test input failure"),
    .package = "sparklyr"
  )
  common <- list(
    master = "spark://test-master:7077",
    home = "/unused/spark",
    workspace = tempdir(),
    input = "/unused/input.parquet",
    pred = "/unused/pred"
  )
  cases <- list(
    fit = list(
      fun = beethoven::fit_xgb_spark,
      args = c(
        common,
        list(
          model = "/unused/models",
          rset = list(list()),
          xvar = "feature",
          yvar = "response",
          dvar = c("site_id", "time", "lon", "lat")
        )
      )
    ),
    predict = list(
      fun = beethoven:::predict_xgb_spark,
      args = c(common, list(models = list(index = data.frame(rset = 1L))))
    )
  )

  # ----------------------------------------------------------------------------
  # Reject a caller-owned connection without opening or disconnecting one.
  for (case in cases) {
    testthat::expect_error(
      do.call(case$fun, case$args),
      "An active Spark connection already exists for this master.",
      fixed = TRUE
    )
  }
  testthat::expect_length(connections, 0L)
  testthat::expect_length(disconnected, 0L)

  # ----------------------------------------------------------------------------
  # Use fresh application names and release owned connections after errors.
  existing <- NULL
  for (name in names(cases)) {
    case <- cases[[name]]
    for (attempt in seq_len(2L)) {
      testthat::expect_error(
        do.call(case$fun, case$args),
        "test input failure",
        fixed = TRUE
      )
      connection <- connections[[length(connections)]]
      config <- connection$config
      testthat::expect_identical(config[["spark.task.cpus"]], "2")
      testthat::expect_identical(config[["spark.executor.cores"]], "4")
      testthat::expect_identical(
        config[["spark.executorEnv.OMP_NUM_THREADS"]],
        "2"
      )
      testthat::expect_identical(
        config[["spark.executorEnv.OMP_THREAD_LIMIT"]],
        "4"
      )
      testthat::expect_identical(
        config[["spark.executorEnv.OMP_DYNAMIC"]],
        "FALSE"
      )
      if (name == "fit") {
        testthat::expect_identical(
          config[["spark.scheduler.barrier.maxConcurrentTasksCheck.interval"]],
          "5s"
        )
        testthat::expect_identical(
          config[[
            "spark.scheduler.barrier.maxConcurrentTasksCheck.maxFailures"
          ]],
          "24"
        )
      }
      testthat::expect_identical(
        disconnected[[length(disconnected)]],
        connection$sc
      )
    }
  }
  app_names <- vapply(connections, `[[`, character(1), "app_name")
  testthat::expect_length(connections, 4L)
  testthat::expect_length(disconnected, 4L)
  testthat::expect_identical(anyDuplicated(app_names), 0L)
  testthat::expect_true(all(startsWith(app_names, "beethoven-")))

  # ----------------------------------------------------------------------------
  # A failed connection attempt must not disconnect an unrelated connection.
  fail_connect <- TRUE
  for (case in cases) {
    testthat::expect_error(
      do.call(case$fun, case$args),
      "test connection failure",
      fixed = TRUE
    )
  }
  testthat::expect_length(disconnected, 4L)
})

################################################################################
testthat::test_that("evaluate", {
  testthat::skip_if_not_installed("sparklyr")
  testthat::skip_if_not_installed("testthat", minimum_version = "3.2.0")

  # ----------------------------------------------------------------------------
  # Stub Spark metric results to test the wrapper without starting Spark.
  values <- c(
    rootMeanSquaredError = 2,
    meanSquaredError = 4,
    r2 = 0.75,
    meanAbsoluteError = 1.5,
    explainedVariance = 6
  )
  columns <- list()
  testthat::local_mocked_bindings(
    invoke_new = function(...) "evaluator",
    spark_dataframe = function(x) x,
    invoke = function(jobj, method, ...) {
      # Evaluate nested calls before recording this setter.
      force(jobj)
      if (method %in% c("setLabelCol", "setPredictionCol")) {
        columns[[method]] <<- list(...)[[1]]
        return(jobj)
      }
      if (method == "getMetrics") {
        testthat::expect_identical(list(...), list("predictions"))
        return("metrics")
      }
      values[[method]]
    },
    .package = "sparklyr"
  )

  # ----------------------------------------------------------------------------
  # Preserve resample/fold identifiers and return the four default metrics.
  result <- beethoven:::evaluate("connection", "001", "02", "predictions")
  testthat::expect_identical(
    result,
    data.frame(
      rset = rep("001", 4),
      fold = rep("02", 4),
      metric = c("rmse", "mse", "r2", "mae"),
      value = c(2, 4, 0.75, 1.5)
    )
  )
  testthat::expect_identical(
    columns,
    list(setLabelCol = "label", setPredictionCol = "prediction")
  )

  # ----------------------------------------------------------------------------
  # Honor the requested subset/order and support explained variance.
  result <- beethoven:::evaluate(
    "connection",
    "003",
    "01",
    "predictions",
    metric = c("var", "mae", "rmse")
  )
  testthat::expect_identical(
    result,
    data.frame(
      rset = rep("003", 3),
      fold = rep("01", 3),
      metric = c("var", "mae", "rmse"),
      value = c(6, 1.5, 2)
    )
  )

  # ----------------------------------------------------------------------------
  # Reject unsupported or missing metric names.
  testthat::expect_error(beethoven:::evaluate(
    "connection",
    "001",
    "02",
    "predictions",
    metric = c("rmse", "accuracy")
  ))
  testthat::expect_error(beethoven:::evaluate(
    "connection",
    "001",
    "02",
    "predictions",
    metric = NA_character_
  ))
})

################################################################################
testthat::test_that("unpersist", {
  testthat::skip_if_not_installed("sparklyr")
  testthat::skip_if_not_installed("testthat", minimum_version = "3.2.0")

  # ----------------------------------------------------------------------------
  # Record cache-release calls without starting Spark.
  calls <- list()
  testthat::local_mocked_bindings(
    spark_dataframe = function(x) paste0("dataframe_", x),
    invoke = function(jobj, method, blocking) {
      calls[[length(calls) + 1L]] <<- list(jobj, method, blocking)
      invisible(NULL)
    },
    .package = "sparklyr"
  )

  # ----------------------------------------------------------------------------
  # Release each table with blocking enabled and return NULL invisibly.
  result <- withVisible(beethoven:::unpersist(list("first", "second")))
  testthat::expect_identical(result, list(value = NULL, visible = FALSE))
  testthat::expect_identical(
    calls,
    list(
      list("dataframe_first", "unpersist", TRUE),
      list("dataframe_second", "unpersist", TRUE)
    )
  )

  # ----------------------------------------------------------------------------
  # An empty table list requires no Spark calls.
  calls <- list()
  result <- withVisible(beethoven:::unpersist(list()))
  testthat::expect_identical(result, list(value = NULL, visible = FALSE))
  testthat::expect_identical(calls, list())
})
