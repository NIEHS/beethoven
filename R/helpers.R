################################################################################
# Helper functions for checking SLURM jobs and nodes.
# nocov start

job <- function(job_id) {
  system(
    paste0("sacct -j ", job_id, " --format=JobID,Elapsed,TotalCPU,MaxRSS")
  )
}

kb_to_gb <- function(kb) kb / (1024^2)

geo <- function() system("srun --partition=geo --cpus-per-task=1 --pty top")

node <- function(node = "gn040815") system(paste0("scontrol show node ", node))

queue <- function() system("squeue -u $USER")

scancel <- function(job = NULL) {
  stopifnot(!is.null(job))
  if (job == "full") {
    system("scancel -u $USER")
  } else {
    system(paste0("scancel ", job))
  }
}

beethoven <- function(file = "run.sh") system(paste0("sbatch ", file))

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

dry <- function(file = "inst/devel/dry.sh") system(paste0("sh ", file))

dag <- function(file = "inst/devel/snakevision.sh") {
  system(paste0("bash ", file))
}

clean <- function(pattern = NULL) {
  system(paste0("rm slurm/*\nsnakemake --unlock"))
}

gpu <- function() system("nvidia-smi")

# nocov end
################################################################################
