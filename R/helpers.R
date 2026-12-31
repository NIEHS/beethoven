################################################################################
# Helper functions for checking SLURM jobs and nodes.
# nocov start

#' Interactive pipeline and Slurm helpers
#'
#' Inspect cluster resources and jobs, submit or preview the pipeline, and
#' render its DAG. Pipeline commands expect the repository working directory
#' and the corresponding command-line tools on `PATH`.
#'
#' @param job_id Slurm job identifier passed to `sacct`.
#' @param kb Numeric memory values in kibibytes.
#' @param node Slurm node name passed to `scontrol show node`.
#' @param job Slurm job identifier to cancel, or `"full"` to cancel all jobs
#'   owned by the current user. Must not be `NULL`.
#' @param file Path to the submission, dry-run, or DAG shell script.
#' @param pattern Currently unused. `clean()` removes all files directly
#'   under `slurm/` and unlocks the Snakemake working directory.
#'
#' @details
#' `job()` prints accounting statistics; `node()` describes a node;
#' `queue()` lists the current user's jobs; `scancel()` cancels jobs.
#' `geo()` starts interactive `top` through `srun` on the `geo` partition,
#' and `gpu()` runs `nvidia-smi`.
#'
#' `beethoven()` submits the launcher using `sbatch`; `dry()` runs the
#' dry-run script; `dag()` renders the workflow graph. `progress()` prints
#' the Slurm error logs. `clean()` removes those logs and unlocks Snakemake.
#' `kb_to_gb()` divides memory values by `1024^2` to return gibibytes.
#'
#' @return `kb_to_gb()` returns a numeric vector. `progress()` returns
#'   invisible `NULL`. The other helpers return the command exit status
#'   invisibly and display command output in the console.
#' @name pipeline_helpers
NULL

#' @rdname pipeline_helpers
#' @export
job <- function(job_id) {
  system(
    paste0("sacct -j ", job_id, " --format=JobID,Elapsed,TotalCPU,MaxRSS")
  )
}

#' @rdname pipeline_helpers
#' @export
kb_to_gb <- function(kb) kb / (1024^2)

#' @rdname pipeline_helpers
#' @export
geo <- function() system("srun --partition=geo --cpus-per-task=1 --pty top")

#' @rdname pipeline_helpers
#' @export
node <- function(node = "gn040815") system(paste0("scontrol show node ", node))

#' @rdname pipeline_helpers
#' @export
queue <- function() system("squeue -u $USER")

#' @rdname pipeline_helpers
#' @export
scancel <- function(job = NULL) {
  stopifnot(!is.null(job))
  if (job == "full") {
    system("scancel -u $USER")
  } else {
    system(paste0("scancel ", job))
  }
}

#' @rdname pipeline_helpers
#' @export
beethoven <- function(file = "run.sh") system(paste0("sbatch ", file))

#' @rdname pipeline_helpers
#' @export
progress <- function() {
  message(
    paste0(
      readLines(
        grep(
          "\\.err$",
          list.files("slurm", full.names = TRUE),
          value = TRUE
        )
      ),
      collapse = "\n"
    )
  )
}

#' @rdname pipeline_helpers
#' @export
dry <- function(file = "inst/devel/dry.sh") system(paste0("sh ", file))

#' @rdname pipeline_helpers
#' @export
dag <- function(file = "inst/devel/snakevision.sh") {
  system(paste0("bash ", file))
}

#' @rdname pipeline_helpers
#' @export
clean <- function(pattern = NULL) {
  system(paste0("rm slurm/*\nsnakemake --unlock"))
}

#' @rdname pipeline_helpers
#' @export
gpu <- function() system("nvidia-smi")

# nocov end
################################################################################
