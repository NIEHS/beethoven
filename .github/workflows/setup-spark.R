# Run after R dependencies and Java are installed. GITHUB_ENV carries the
# resolved paths into the separate package-check and coverage R processes.
options(timeout = 600)
version <- "4.2.0"
home <- sparklyr::spark_home_dir(version = version, hadoop_version = "3")
if (is.null(home) || !dir.exists(home)) {
  sparklyr::spark_install(version = version, hadoop_version = "3")
  home <- sparklyr::spark_home_dir(version = version, hadoop_version = "3")
}
stopifnot(length(home) == 1L, dir.exists(home))
cache <- Sys.getenv("BEETHOVEN_TEST_SPARK_CACHE", "~/.cache/beethoven-spark")
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
cache <- normalizePath(cache, mustWork = TRUE)
runner_temp <- Sys.getenv("RUNNER_TEMP", tempdir())
package <- "ml.dmlc:xgboost4j-spark_2.13:3.4.0"
Sys.setenv(
  SPARK_LOCAL_IP = "127.0.0.1",
  SPARKLYR_LOG_FILE = file.path(runner_temp, "spark-setup.log")
)
config <- sparklyr::spark_config()
config[["sparklyr.connect.cores.local"]] <- 2L
config[["spark.sql.shuffle.partitions.local"]] <- 4L
config[["sparklyr.shell.driver-memory"]] <- "2g"
config[["sparklyr.shell.conf"]] <- paste0("spark.jars.ivy=", file.path(cache, "ivy"))
config[["sparklyr.shell.packages"]] <- package
sc <- sparklyr::spark_connect(
  master = "local[2]", spark_home = home, config = config
)
invisible(tryCatch(
  sparklyr::invoke_new(sc, "ml.dmlc.xgboost4j.scala.spark.XGBoostRegressor"),
  finally = sparklyr::spark_disconnect(sc)
))
jar <- normalizePath(file.path(
  cache, "ivy", "jars", "ml.dmlc_xgboost4j-spark_2.13-3.4.0.jar"
), mustWork = TRUE)
environment <- c(
  paste0("SPARK_HOME=", normalizePath(home, mustWork = TRUE)),
  "BEETHOVEN_TEST_SPARK_MASTER=local[2]",
  paste0("BEETHOVEN_TEST_SPARK_CACHE=", cache),
  paste0("BEETHOVEN_TEST_XGBOOST_JARS=", jar),
  paste0("XGBOOST_MAVEN_PACKAGE=", package),
  "XGBOOST_JARS=",
  "SPARK_LOCAL_IP=127.0.0.1",
  paste0("SPARKLYR_LOG_FILE=", file.path(runner_temp, "spark-tests.log")),
  "TZ=UTC"
)
writeLines(environment)
cat(environment, sep = "\n", file = Sys.getenv("GITHUB_ENV"), append = TRUE)
