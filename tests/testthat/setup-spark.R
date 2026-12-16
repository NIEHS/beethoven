# Apply test settings only after testthat initializes its teardown environment.
# Supply connection settings without sharing connections owned by fit/predict.
chr_test_master <- Sys.getenv("BEETHOVEN_TEST_SPARK_MASTER", "local[2]")
chr_test_home <- Sys.getenv("SPARK_HOME", "")
if (!nzchar(chr_test_home)) {
  chr_test_home <- sparklyr::spark_home_dir(
    version = "4.2.0",
    hadoop_version = "3"
  )
}
stopifnot(length(chr_test_home) == 1L, dir.exists(chr_test_home))
chr_test_cache <- path.expand(Sys.getenv(
  "BEETHOVEN_TEST_SPARK_CACHE",
  "~/.cache/beethoven-spark"
))
chr_test_xgboost_jars <- Sys.getenv(
  "BEETHOVEN_TEST_XGBOOST_JARS",
  file.path(
    chr_test_cache,
    "ivy",
    "jars",
    "ml.dmlc_xgboost4j-spark_2.13-3.4.0.jar"
  )
)
withr::local_envvar(
  c(
    SPARK_CORES_MAX = "2",
    SPARK_EXECUTOR_CORES = "1",
    SPARK_EXECUTOR_MEMORY = "1g",
    SPARK_SHUFFLE_PARTITIONS = "4",
    XGB_NUM_WORKERS = "2",
    XGB_NTHREAD = "1",
    XGB_MAX_ROWS = "0",
    XGBOOST_JARS = NA_character_
  ),
  .local_envir = testthat::teardown_env()
)
withr::local_options(
  list(
    sparklyr.shell.conf = paste0(
      "spark.jars.ivy=",
      file.path(chr_test_cache, "ivy")
    ),
    sparklyr.connect.cores.local = 2L,
    spark.sql.shuffle.partitions.local = 4L
  ),
  .local_envir = testthat::teardown_env()
)
