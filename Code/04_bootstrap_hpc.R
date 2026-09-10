#!/usr/bin/env Rscript

# Block bootstrap of the driver effects, as a Slurm array job.
#
# Section 5 of Code/03_RF.qmd runs up to 400 replicates locally: boot_R =
# 100 for each of the 4 block lengths (7, 30, 45, and 60). Each replicate
# now runs a nested (double) CV on its own resample, exactly as Section 2
# of Code/03_RF.qmd does on the original data: an outer loop of
# boot_outer_v folds tests the model, and an inner loop of boot_inner_v
# folds tunes it inside each outer fold. So a replicate is tuned,
# trained, and tested before SHAP and ALE explain it. Both loops score
# the same fixed, space-filling tune_grid_df -- see "RF Recipe and Spec"
# in Code/03_RF.qmd for why this grid is never a Bayesian search. This
# script moves that job to a cluster.
#
# Measured 2026-08-08, at outer_v = inner_v = 3 and 1 thread: 1 replicate
# at block length 60 took 341 s (about 5.7 minutes), against boot_R = 100
# rows and 8 predictors. That is close to the pre-rewrite figure of about
# 5 minutes, because the nested tuning cost (about 3 times the old flat
# search) mostly displaces slack that the SHAP and ALE steps already
# held, not adds to the total on top of them. 400 replicates in serial
# on 1 core would cost about 38 core hours. The cluster path in
# Code/04_bootstrap.slurm asks for 5000 replicates of each of the 4
# block lengths, 20000 fits total -- see "Scale" below. Re-run "Time One
# Replicate" in Code/03_RF.qmd, and re-time 1 replicate on the cluster
# itself, before trusting boot_reps_per_task or --time in
# Code/04_bootstrap.slurm against a number this script measured on a
# laptop.
#
# The design is one array task for a slice of replicates, and one file
# for each replicate. Two properties follow.
#
#   Resume is free. A task that hits a wall time limit loses only the
#   replicate in flight. A re-run of the same array skips every file that
#   already exists.
#
#   A failed task is visible. The collect step stops when a replicate
#   file is absent, and it names the array tasks to re-run.
#
# Threads. A task runs its replicates one after another, and it gives
# every core of the task to one replicate. The input file carries
# num.threads = 1 in the engine spec, because the laptop path runs one
# replicate for each future worker. This script replaces that value with
# the core count of the task, and passes the same number to the SHAP step
# and to the ALE step. The task starts no future plan, and the inner
# tuning keeps allow_par = FALSE. So the parallelism still lives in one
# place. Ask for several CPUs for each task.
#
#   The core count comes from SLURM_CPUS_PER_TASK. DO_BOOT_THREADS
#   overrides it. A run outside Slurm gets 1 thread.
#
#   A ranger forest is reproducible at a fixed seed, whatever the thread
#   count. ranger draws the seed of tree i as (i + 1) * seed, in a
#   sequential loop that runs before any thread starts, so the tree
#   seeds do not depend on how the trees divide over the threads.
#   Verified on this data at 1, 2, 4, 8, and 16 threads: the split
#   variables, the split values, the child nodes, and the terminal class
#   counts are identical, and so are the predictions. Threads change the
#   wall time alone.
#
#   Permutation importance is the one thread-dependent quantity, because
#   it sums in thread order. The difference is about 1e-17. It is out of
#   this path: the bootstrap fit never asks for importance.
#
#   This array does not rebuild the replicates of the laptop path, for 2
#   reasons that have nothing to do with threads. The job order differs,
#   as "Scale" below describes. And the streams differ: this script
#   takes stream k of nextRNGStream(), and furrr takes a substream of
#   it. Both paths estimate the same quantity, and neither one is the
#   reference for the other.
#
# Usage:
#   Rscript Code/04_bootstrap_hpc.R setup     # install the packages, once
#   Rscript Code/04_bootstrap_hpc.R verify    # name every absent package
#   Rscript Code/04_bootstrap_hpc.R plan      # print the --array range
#   Rscript Code/04_bootstrap_hpc.R run       # one array task
#   Rscript Code/04_bootstrap_hpc.R collect   # merge into one file
#
# Run "setup" once, before the first sbatch, and never inside the array.
# An array that installs packages holds every other allocation idle while
# one task compiles. The 4 other modes verify the packages first, and
# they stop with the "setup" command when a package is absent.
#
# "Export Bootstrap Inputs" in Code/03_RF.qmd writes the input file that
# "run" reads. Render that chunk before you copy the repository to the
# cluster. The document owns every input. This script computes none of
# them, because a second definition of the bin edges or of the explain
# set breaks the intervals in silence.
#
# Scale. DO_BOOT_R sets the replicate count for each block length, and it
# overrides the boot_R of the input file. The submit file exports it. The
# job order puts the replicate first and the block length second, so job
# index i names the same pair at every value of boot_R. Three properties
# follow.
#
#   The run extends. Raise DO_BOOT_R, submit the new tasks alone, and
#   every file already on disk stays valid.
#
#   The run truncates. Collect at a lower DO_BOOT_R than the array ran,
#   and the intervals read the first replicates of each block length.
#
#   The 2 numbers must agree, or nearly so. The collect step stops when
#   the directory holds more replicates than the call reads, and it
#   prints the DO_BOOT_R value to use.
#
# Environment overrides:
#   DO_BOOT_THREADS  threads for each replicate, in place of
#                    SLURM_CPUS_PER_TASK
#   DO_CRAN_REPO     package repositories for "setup", in place of CRAN.
#                    Separate 2 or more with commas.
#   DO_BOOT_R        replicates for each block length, in place of boot_R
#   DO_BOOT_PARTIAL  run a short array on purpose, for a pilot or a
#                    recovery. It turns off the array size test.
#   DO_BOOT_DIR      output directory, in place of Data/boot. The submit
#                    file sets this to $SCRATCH/do-boot for the real run.
#                    Set it to a scratch subdirectory of its own for a
#                    smoke test, so a smoke test never writes into the
#                    real run's directory and never leaves files that the
#                    full run then skips as already present.

# ---------------------------------------------------------------------
# Modes, packages, and the library path.
#
# This block uses base R alone, and it sits above the library() calls.
# The "setup" mode installs the packages that those calls need, so it
# must not need them itself.
# ---------------------------------------------------------------------

# A single bracket. Double brackets throw a subscript error when the call
# carries no argument, and the usage message below never runs.
mode <- commandArgs(trailingOnly = TRUE)[1]
modes <- c("setup", "verify", "plan", "run", "collect")
if (is.na(mode) || !mode %in% modes) {
  stop(
    "Usage: Rscript Code/04_bootstrap_hpc.R [",
    paste(modes, collapse = "|"),
    "]"
  )
}

# The packages that a bare library needs by name. tidyverse carries
# dplyr, ggplot2, purrr, tibble, and tidyr. tidymodels carries parsnip,
# recipes, rsample, tune, workflows, and yardstick. The helper functions
# in Code/Functions/ also call hardhat, kernelshap, rlang, and
# tidyselect. The first 3 of those need a name here. tidyselect arrives
# with dplyr.
required_pkgs <- c(
  "tidyverse",
  "tidymodels",
  "ranger",
  "kernelshap",
  "here",
  "fs",
  "hardhat",
  "rlang"
)

# The site library of a cluster is read-only. R adds R_LIBS_USER to the
# library path only when that directory exists, so create it first. Every
# mode calls this function, and so the "run" mode reads the packages that
# the "setup" mode wrote.
ensure_user_library <- function() {
  lib <- Sys.getenv("R_LIBS_USER", unset = "")
  lib <- strsplit(lib, .Platform$path.sep, fixed = TRUE)[[1]][1]
  if (is.na(lib) || !nzchar(lib)) {
    return(invisible(NULL))
  }
  if (!dir.exists(lib)) {
    dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    message("Created the user library at ", lib)
  }
  .libPaths(c(lib, .libPaths()))
  invisible(NULL)
}

missing_pkgs <- function() {
  present <- vapply(
    required_pkgs,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
  required_pkgs[!present]
}

install_missing <- function() {
  # A cluster R often carries no repository setting, and pak reads this
  # option. DO_CRAN_REPO takes 1 or more repository URLs, separated by
  # commas. Two reasons to set it.
  #
  #   A binary mirror, for example a Posit Package Manager URL for the
  #   distribution of the cluster, turns a build of tens of minutes into
  #   a copy of a few.
  #
  #   This laptop holds development builds of tidymodels and its parts,
  #   and CRAN carries none of them. Data/boot_inputs.rds records the
  #   versions that wrote it, and read_inputs() reports every gap. To
  #   close a gap, name the repository that holds those builds, for
  #   example https://tidymodels.r-universe.dev.
  repo_env <- Sys.getenv("DO_CRAN_REPO", unset = "https://cloud.r-project.org")
  repos <- trimws(strsplit(repo_env, ",", fixed = TRUE)[[1]])
  repos <- repos[nzchar(repos)]

  # The last entry takes the name CRAN, and the others stay unnamed. pak
  # reads every entry and takes the highest version that any one of them
  # holds. So a repository in front of CRAN adds the builds that CRAN
  # lacks, and it removes nothing.
  names(repos) <- c(rep("", length(repos) - 1L), "CRAN")[seq_along(repos)]
  options(repos = repos)
  message("Repositories: ", paste(repos, collapse = " "))

  if (!requireNamespace("pak", quietly = TRUE)) {
    message("Installing pak.")
    pak_repo <- sprintf(
      "https://r-lib.github.io/p/pak/stable/%s/%s/%s",
      .Platform$pkgType,
      R.version$os,
      R.version$arch
    )
    try(install.packages("pak", repos = pak_repo), silent = TRUE)
  }
  if (!requireNamespace("pak", quietly = TRUE)) {
    # A platform with no pak binary builds pak from source.
    message("No pak binary for this platform. Building pak from source.")
    install.packages("pak", type = "source")
  }

  absent <- missing_pkgs()
  if (length(absent) == 0) {
    message("All ", length(required_pkgs), " packages are present already.")
    return(invisible(NULL))
  }

  message(
    "Installing ",
    length(absent),
    " packages: ",
    paste(absent, collapse = ", ")
  )
  pak::pkg_install(absent, ask = FALSE)

  # pak reports its own errors. This test catches the quiet case, where
  # a dependency failed to build and the install still returned.
  still_absent <- missing_pkgs()
  if (length(still_absent) > 0) {
    stop(
      "The install finished, and these packages are still absent: ",
      paste(still_absent, collapse = ", "),
      ". Read the build log above."
    )
  }
  message("All ", length(required_pkgs), " packages are present.")
}

ensure_user_library()

if (mode == "setup") {
  install_missing()
  quit(save = "no", status = 0)
}

absent_pkgs <- missing_pkgs()
if (length(absent_pkgs) > 0) {
  stop(
    "These packages are absent: ",
    paste(absent_pkgs, collapse = ", "),
    ". Run: Rscript Code/04_bootstrap_hpc.R setup"
  )
}
if (mode == "verify") {
  message("All ", length(required_pkgs), " packages are present.")
  quit(save = "no", status = 0)
}


# ---------------------------------------------------------------------
# The bootstrap. Every line below needs the packages above.
# ---------------------------------------------------------------------

# The kind is set once, at the top, and never restored. Every replicate
# takes its stream from the sequence below, so replicate k draws the same
# blocks whatever the size of the array.
RNGkind("L'Ecuyer-CMRG")

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidymodels)
  library(ranger)
})
here::i_am("Code/04_bootstrap_hpc.R")
library(here)

fs::dir_ls(path = here("Code", "Functions"), type = "file") |> walk(source)

# This value and the --array range of the submit file must agree. Run the
# "plan" mode to print the range. The "run" mode also stops when Slurm
# reports a different task count.
boot_reps_per_task <- 10L

inputs_path <- here("Data", "boot_inputs.rds")

# The merged file follows the replicates. Code/04_bootstrap.slurm sets
# DO_BOOT_DIR to a directory under $SCRATCH by default, because a full
# run writes thousands of files and the repository checkout lives under
# $HOME, where the quota is far smaller. A smoke test sets DO_BOOT_DIR of
# its own, and its merged file then lands beside its own replicates. A
# smoke test that wrote Data/boot_results.rds would leave a few
# replicates where the document expects the whole run, and "Load HPC
# Bootstrap" would read them without a complaint. Copy or symlink the
# merged file at $DO_BOOT_DIR/boot_results.rds to Data/boot_results.rds
# once a real run finishes, so "Load HPC Bootstrap" in Code/03_RF.qmd
# finds it at the path it reads by default.
boot_dir_env <- Sys.getenv("DO_BOOT_DIR", unset = "")
boot_dir <- if (nzchar(boot_dir_env)) boot_dir_env else here("Data", "boot")
results_path <- if (nzchar(boot_dir_env)) {
  file.path(boot_dir, "boot_results.rds")
} else {
  here("Data", "boot_results.rds")
}

# Threads for one replicate. Slurm sets SLURM_CPUS_PER_TASK from the
# --cpus-per-task line of the submit file. A run outside Slurm gets 1,
# so a call of this script on a laptop behaves as it did before.
boot_threads <- function() {
  n <- Sys.getenv("DO_BOOT_THREADS", unset = "")
  if (!nzchar(n)) {
    n <- Sys.getenv("SLURM_CPUS_PER_TASK", unset = "")
  }
  if (!nzchar(n)) {
    return(1L)
  }
  n <- suppressWarnings(as.integer(n))
  if (is.na(n) || n < 1L) 1L else n
}

# Replace num.threads in the engine spec of the workflow.
#
# The document builds rf_wf with num.threads = 1, and the input file
# carries that value. This function rebuilds the engine through
# set_engine(), so it keeps every other engine argument, seed = 42
# included. It never names those arguments, and so it holds no second
# definition of them.
#
# The test runs on the finalized workflow, not on the workflow that this
# function returns. finalize_workflow() writes mtry and min_n into the
# spec, and boot_replicate() fits that finalized object. So the test
# reads the object that the fit reads. It fits no model and costs no
# measurable time. A silent revert to 1 thread would cost the run 8 times
# its wall time, and nothing downstream would report it.
set_engine_threads <- function(wf, n_threads, tune_grid_df) {
  spec <- workflows::extract_spec_parsnip(wf)
  eng_args <- map(spec$eng_args, rlang::eval_tidy)
  eng_args$num.threads <- as.integer(n_threads)
  spec <- rlang::exec(
    parsnip::set_engine,
    object = spec,
    engine = spec$engine,
    !!!eng_args
  )
  wf <- workflows::update_model(wf, spec)

  probe <- finalize_workflow(wf, tune_grid_df[1, ])
  got <- rlang::eval_tidy(
    workflows::extract_spec_parsnip(probe)$eng_args$num.threads
  )
  if (!identical(as.integer(got), as.integer(n_threads))) {
    stop(
      "The finalized workflow reads num.threads = ",
      got,
      ", and this task asked for ",
      n_threads,
      ". The engine override failed."
    )
  }
  wf
}

# One L'Ecuyer stream for each replicate, from one seed. The streams do
# not depend on the array, so a re-run with a different
# boot_reps_per_task reproduces the same replicates.
boot_streams <- function(n, seed = 42) {
  set.seed(seed)
  s <- .Random.seed
  out <- vector("list", n)
  for (i in seq_len(n)) {
    out[[i]] <- s
    s <- parallel::nextRNGStream(s)
  }
  out
}

# The input file and the job list. The "plan", "run", and "collect" modes
# all call this function, so all 3 see one definition of the job order.
read_inputs <- function() {
  if (!file.exists(inputs_path)) {
    stop(
      "No input file at ",
      inputs_path,
      ". Render the \"Export Bootstrap Inputs\" chunk of Code/03_RF.qmd first."
    )
  }
  inputs <- readRDS(inputs_path)

  # A resample carries its Site levels from this table. boot_inner_folds()
  # takes the levels as a separate argument. A disagreement gives an NA
  # fold for every row, and those rows then sit in no fold at all. That
  # failure is silent, so test it here.
  site_levels <- as.character(inputs$site_levels)
  block_levels <- levels(inputs$boot_blocked[[1]]$Site)
  if (!identical(block_levels, site_levels)) {
    stop(
      "The Site levels of boot_blocked and of site_levels disagree. ",
      "Re-render \"Export Bootstrap Inputs\"."
    )
  }

  # The document exports the versions that built rf_wf, because an
  # unfitted workflow is a list of a recipe and a parsnip spec, and a
  # version gap between the 2 machines can change how a fit reads it.
  # Nothing read that record before. Report a gap here, in the log of
  # every task and of the "plan" call.
  #
  # This is a warning and not a stop. A gap breaks a replicate loudly:
  # boot_replicate() returns ok = FALSE, and the collect step stops when
  # a block length kept no replicate. A stop here would instead block a
  # whole run over a patch number.
  if (!is.null(inputs$package_versions)) {
    want <- inputs$package_versions
    got <- map_chr(set_names(names(want)), function(p) {
      if (requireNamespace(p, quietly = TRUE)) {
        as.character(utils::packageVersion(p))
      } else {
        "absent"
      }
    })
    gaps <- names(want)[got != want]
    if (length(gaps) > 0) {
      warning(
        "The package versions here differ from the versions that wrote ",
        "the input file: ",
        paste0(gaps, " ", want[gaps], " -> ", got[gaps], collapse = ", "),
        ". A version with the suffix .9000 is a development build, and no ",
        "CRAN mirror carries it. Set DO_CRAN_REPO to a repository that ",
        "does, for example https://tidymodels.r-universe.dev, and run the ",
        "\"setup\" mode again. Or re-render \"Export Bootstrap Inputs\" on ",
        "the versions that this machine holds.",
        call. = FALSE
      )
    }
  }
  if (!is.null(inputs$r_version) && getRversion() != inputs$r_version) {
    warning(
      "R here is ",
      getRversion(),
      ", and the input file came from R ",
      inputs$r_version,
      ".",
      call. = FALSE
    )
  }

  boot_r <- Sys.getenv("DO_BOOT_R", unset = "")
  if (nzchar(boot_r)) {
    inputs$boot_R <- as.integer(boot_r)
  }
  message(
    "boot_R = ",
    inputs$boot_R,
    " replicates for each of ",
    length(inputs$boot_block_lens),
    " block lengths",
    if (nzchar(boot_r)) " (DO_BOOT_R)" else " (Data/boot_inputs.rds)"
  )

  # The replicate varies slowest, and the block length varies fastest. So
  # job index i means the same pair (block length, replicate) at every
  # value of boot_R, and a larger boot_R only appends indices. The run is
  # extendable for that reason: raise DO_BOOT_R, submit the new tasks,
  # and every file already on disk stays valid.
  #
  # Do not reorder these 2 lines. The order writes the job index, the
  # index names the file, and the index picks the L'Ecuyer stream.
  inputs$job_grid <- expand_grid(
    rep = seq_len(inputs$boot_R),
    block_len = inputs$boot_block_lens
  )
  inputs
}

# The array task that holds a job index. The collect step uses this to
# name the tasks to re-run.
task_of_index <- function(i) ((i - 1L) %/% boot_reps_per_task) + 1L

run_replicates <- function(inputs) {
  job_grid <- inputs$job_grid
  n_jobs <- nrow(job_grid)
  n_tasks <- as.integer(ceiling(n_jobs / boot_reps_per_task))

  task_id <- as.integer(Sys.getenv("SLURM_ARRAY_TASK_ID", unset = "1"))
  array_count <- Sys.getenv("SLURM_ARRAY_TASK_COUNT", unset = "")
  partial <- nzchar(Sys.getenv("DO_BOOT_PARTIAL", unset = ""))

  # A short array runs a part of the job and reports success. Stop
  # instead, and name the correct range.
  #
  # DO_BOOT_PARTIAL turns this test off, and 2 jobs need that. A pilot
  # measures the cost of one task before the full submit. A recovery
  # re-runs the few tasks that the collect step named. Both submit a
  # short array on purpose.
  if (partial) {
    message("DO_BOOT_PARTIAL is set. This array runs a part of the job.")
  } else if (nzchar(array_count) && as.integer(array_count) != n_tasks) {
    stop(
      "Slurm reports ",
      array_count,
      " array tasks. This job needs ",
      n_tasks,
      ". Set --array=1-",
      n_tasks,
      " in the submit file, or set DO_BOOT_PARTIAL=1 for a pilot or a ",
      "recovery run."
    )
  }
  if (task_id > n_tasks) {
    stop("Task ", task_id, " is past the last task, ", n_tasks, ".")
  }

  first <- (task_id - 1L) * boot_reps_per_task + 1L
  last <- min(task_id * boot_reps_per_task, n_jobs)
  streams <- boot_streams(n_jobs)

  # One workflow for the whole task. The override runs once, and its
  # test runs once.
  n_threads <- boot_threads()
  boot_wf <- set_engine_threads(inputs$rf_wf, n_threads, inputs$boot_tune_grid)

  # The engine override reaches the fits alone. parsnip carries no
  # num.threads in its prediction module for ranger, so every predict
  # inside tune_grid() arrives with num.threads = NULL. ranger then reads
  # this option, and its last fallback is 2 threads. One replicate scores
  # 20 candidates over the inner folds, so those predicts cost about 5
  # percent of the replicate at 8 threads. The option closes that gap.
  # compute_shap() and ale_1d() pass num.threads themselves, and an
  # explicit argument beats this option.
  options(ranger.num.threads = n_threads)

  dir.create(boot_dir, recursive = TRUE, showWarnings = FALSE)
  message(
    "Task ",
    task_id,
    " of ",
    n_tasks,
    ": replicates ",
    first,
    " to ",
    last,
    ", ",
    n_threads,
    " threads for each replicate"
  )

  for (i in seq(first, last)) {
    out_file <- file.path(boot_dir, sprintf("rep_%04d.rds", i))
    if (file.exists(out_file)) {
      message("  ", i, ": present already, skipped")
      next
    }

    bl <- job_grid$block_len[[i]]
    r <- job_grid$rep[[i]]
    assign(".Random.seed", streams[[i]], envir = globalenv())

    started <- proc.time()
    res <- boot_replicate(
      blocked_data = inputs$boot_blocked[[as.character(bl)]],
      wf = boot_wf,
      tune_grid_df = inputs$boot_tune_grid,
      explain_data = inputs$shap_explain_150,
      bg_data = inputs$shap_bg_50,
      ale_data = inputs$rf_baked,
      predictors = inputs$selected_predictors,
      ale_breaks = inputs$ale_breaks,
      site_levels = inputs$site_levels,
      outer_v = inputs$boot_outer_v,
      inner_v = inputs$boot_inner_v,
      num_threads = n_threads,
      block_len = bl,
      rep_id = r
    )
    elapsed <- (proc.time() - started)[["elapsed"]]

    # Write to a temporary name, then rename. A task that dies during the
    # write leaves no half-written file for the next run to skip.
    tmp_file <- paste0(out_file, ".part")
    saveRDS(
      list(
        index = i,
        block_len = bl,
        rep = r,
        ok = res$ok,
        fold_counts_ok = res$fold_counts_ok,
        fail_reason = res$fail_reason,
        params = res$params,
        conf_counts = res$conf_counts,
        shap = res$shap,
        ale = res$ale
      ),
      tmp_file
    )
    file.rename(tmp_file, out_file)

    message("  ", i, ": ok = ", res$ok, ", ", round(elapsed), " s")
  }

  message("Task ", task_id, " finished.")
}

collect_replicates <- function(inputs) {
  job_grid <- inputs$job_grid
  n_jobs <- nrow(job_grid)
  files <- file.path(boot_dir, sprintf("rep_%04d.rds", seq_len(n_jobs)))

  # A cluster kills a task for a wall time limit or for memory, and the
  # array still reports a finish. So test for every file, and name the
  # tasks to re-run.
  gaps <- which(!file.exists(files))
  if (length(gaps) > 0) {
    tasks <- sort(unique(task_of_index(gaps)))

    # The replicate count that the finished files already cover. The job
    # order puts the replicate first, so the files before the first gap
    # are whole replicates of every block length. A run that the clock
    # cuts short still gives intervals at this count.
    complete_r <- (min(gaps) - 1L) %/% length(inputs$boot_block_lens)
    rescue <- if (complete_r > 0) {
      paste0(
        " Or collect what finished, with DO_BOOT_R=",
        complete_r,
        "."
      )
    } else {
      ""
    }

    stop(
      length(gaps),
      " of ",
      n_jobs,
      " replicate files are absent. Re-run these array tasks with ",
      "DO_BOOT_PARTIAL=1 and --array=",
      paste(tasks, collapse = ","),
      ".",
      rescue
    )
  }

  # Every file of this call is present. A larger count on disk then means
  # the array ran at a larger boot_R, and this call reads a prefix of it.
  # That is a valid run, and the truncation rescue above prints exactly
  # this state, so it is a warning and not a stop. The job order puts the
  # replicate first, so a prefix is a whole set of replicates and not a
  # part of one.
  on_disk <- if (dir.exists(boot_dir)) {
    length(fs::dir_ls(boot_dir, glob = "*.rds", type = "file"))
  } else {
    0L
  }
  if (on_disk > n_jobs) {
    warning(
      boot_dir,
      " holds ",
      on_disk,
      " replicate files, and this call reads the first ",
      n_jobs,
      ". Set DO_BOOT_R=",
      on_disk %/% length(inputs$boot_block_lens),
      " to read them all.",
      call. = FALSE
    )
  }

  reps <- map(files, readRDS)

  # Every file must hold the job that its index names. A file written by
  # an older job order carries a different pair, and its curves then join
  # the wrong block length. The index is in the file, so this test is
  # exact.
  walk(seq_len(n_jobs), function(i) {
    one <- reps[[i]]
    same <- identical(as.integer(one$index), as.integer(i)) &&
      isTRUE(one$block_len == job_grid$block_len[[i]]) &&
      isTRUE(one$rep == job_grid$rep[[i]])
    if (!same) {
      stop(
        "File ",
        files[[i]],
        " holds block length ",
        one$block_len,
        " and replicate ",
        one$rep,
        ". The current job order puts block length ",
        job_grid$block_len[[i]],
        " and replicate ",
        job_grid$rep[[i]],
        " at that index. These files come from an older job order. ",
        "Delete ",
        boot_dir,
        " and run the array again."
      )
    }
  })

  # Every ok replicate must carry the bin edges of this input file. A
  # curve on different x positions makes a pointwise percentile interval
  # meaningless, and nothing downstream reports that. So test the x grid
  # here, against the edges that the document computed.
  expected_x <- imap(inputs$ale_breaks, function(br, v) {
    tibble(Predictor = v, x = br)
  }) |>
    list_rbind() |>
    arrange(Predictor, x)

  # The loop variable is not named x anywhere below. The ALE table holds
  # a column named x, and dplyr reads a data column before it reads a
  # variable of the calling frame. So a list element named x$something
  # resolves to that column instead.
  walk(reps, function(one) {
    if (!isTRUE(one$ok)) {
      return(invisible(NULL))
    }
    got <- one$ale |>
      distinct(Predictor, x) |>
      arrange(Predictor, x)
    if (!isTRUE(all.equal(got, expected_x, check.attributes = FALSE))) {
      stop(
        "Replicate ",
        one$index,
        " holds ALE positions that the current bin edges do not match. ",
        "These files come from an older input file. Delete ",
        boot_dir,
        " and run the array again."
      )
    }
  })

  boot_status <- tibble(
    block_len = map_dbl(reps, "block_len"),
    rep = map_int(reps, "rep"),
    ok = map_lgl(reps, "ok"),
    fold_counts_ok = map_lgl(reps, function(one) {
      if (isTRUE(one$ok)) one$fold_counts_ok else NA
    }),
    fail_reason = map_chr(reps, function(one) {
      if (isTRUE(one$ok)) NA_character_ else one$fail_reason
    })
  )

  # This matches boot_collect() in the "Run Bootstrap" chunk, so the
  # "Bootstrap Intervals" chunk runs on either path without a change.
  boot_collect <- function(part) {
    map(reps, function(one) {
      if (!isTRUE(one$ok)) {
        return(NULL)
      }
      bl <- one$block_len
      r <- one$rep
      one[[part]] |> mutate(block_len = bl, rep = r)
    }) |>
      list_rbind()
  }

  results <- list(
    boot_status = boot_status,
    boot_shap = boot_collect("shap"),
    boot_conf_counts = boot_collect("conf_counts"),
    boot_ale = boot_collect("ale"),
    boot_params = boot_collect("params")
  )

  print(summarize(
    boot_status,
    replicates = n(),
    kept = sum(ok),
    .by = block_len
  ))
  print(count(filter(boot_status, !ok), fail_reason, sort = TRUE))
  print(
    boot_status |>
      filter(ok) |>
      summarize(uneven_fold_counts = sum(!fold_counts_ok), .by = block_len)
  )
  print(
    results$boot_params |>
      summarize(
        mtry_median = median(mtry),
        mtry_min = min(mtry),
        mtry_max = max(mtry),
        min_n_median = median(min_n),
        min_n_min = min(min_n),
        min_n_max = max(min_n),
        .by = block_len
      )
  )

  # boot_ci() groups by block_len. A block length with zero kept
  # replicates gives that group no rows, not a clean warning. Stop here,
  # with the reasons already printed above.
  starved <- boot_status |>
    summarize(kept = sum(ok), .by = block_len) |>
    filter(kept == 0) |>
    pull(block_len)
  if (length(starved) > 0) {
    stop(
      "No replicates were kept for block length(s): ",
      paste(starved, collapse = ", "),
      ". See the fail_reason table above."
    )
  }

  saveRDS(results, results_path)
  message("Wrote ", results_path)
}

# The mode is parsed at the top of this file, above the library() calls.
# The "setup" mode and the "verify" mode already returned. So only the 3
# modes below reach this line, and only they need the input file.
inputs <- read_inputs()

if (mode == "plan") {
  n_jobs <- nrow(inputs$job_grid)
  n_tasks <- as.integer(ceiling(n_jobs / boot_reps_per_task))
  message(
    n_jobs,
    " replicates, ",
    boot_reps_per_task,
    " for each task. Set --array=1-",
    n_tasks,
    " in the submit file."
  )

  # The number that decides the wall time of a task. A task runs its
  # replicates one after another, so the cost of a task is this count
  # times the cost of one replicate. Measure one replicate on the
  # cluster before the full submit.
  message(
    "One task runs ",
    boot_reps_per_task,
    " replicates in sequence. A task fits the 6 hour limit while one ",
    "replicate costs less than ",
    round(6 * 60 / boot_reps_per_task),
    " minutes."
  )
} else if (mode == "run") {
  run_replicates(inputs)
} else {
  collect_replicates(inputs)
}
