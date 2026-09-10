#!/bin/bash -l
#SBATCH --job-name=do-boot
#SBATCH --partition=sixhour
#SBATCH --mail-type=ALL
#SBATCH --mail-user=connor.brown@ku.edu
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=8
#SBATCH --mem=16G
#SBATCH --time=06:00:00
#SBATCH --array=1-2000
#SBATCH --output=/kuhpc/scratch/kbs/c043b274/do-boot-logs/boot_%A_%a.out

# Block bootstrap of the driver effects. See Code/04_bootstrap_hpc.R.
#
# Submit from the repository root:
#   DO_CRAN_REPO=https://tidymodels.r-universe.dev,https://cloud.r-project.org \
#     Rscript Code/04_bootstrap_hpc.R setup  # once, on a login node
#   DO_BOOT_R=5000 DO_BOOT_DIR=$SCRATCH/do-boot \
#     Rscript Code/04_bootstrap_hpc.R plan
#   mkdir -p /kuhpc/scratch/kbs/c043b274/do-boot-logs     # once, before the first sbatch
#   DO_BOOT_PARTIAL=1 sbatch --array=1 Code/04_bootstrap.slurm    # pilot
#   sbatch Code/04_bootstrap.slurm                                # full run
#   DO_BOOT_R=5000 DO_BOOT_DIR=$SCRATCH/do-boot \
#     Rscript Code/04_bootstrap_hpc.R collect
#
# DO_BOOT_R must carry the same value on the collect call that this file
# exports. The collect step stops when the directory holds more
# replicates than the call reads, and it prints the value to use.
#
# OUTPUT LOCATION. This file exports DO_BOOT_DIR=$SCRATCH/do-boot below,
# so every replicate file and the merged boot_results.rds land under
# $SCRATCH, not under $HOME, where the repository checkout lives. A full
# run writes 20000 replicate files (see SCALE below), and $HOME quotas on
# this cluster are far too small for that. The "plan" and "collect" calls
# above run outside this script, on a login node, so they need the same
# DO_BOOT_DIR passed by hand -- they do not inherit the export below.
# Copy or symlink $SCRATCH/do-boot/boot_results.rds to
# Data/boot_results.rds once "collect" finishes, so "Load HPC Bootstrap"
# in Code/03_RF.qmd finds it at the path it reads by default.
#
# Run the "setup" mode before the first sbatch, and give it time. It
# installs the packages with pak, and a source build of tidymodels costs
# tens of minutes. The array itself never installs. Every task verifies
# the packages in base R and stops in seconds when one is absent, so a
# forgotten setup costs 1 minute of queue time and not 2000 idle
# allocations.
#
# Run the pilot line before the full array. It runs 1 task of 10
# replicates and writes the elapsed seconds of each one to
# /kuhpc/scratch/kbs/c043b274/do-boot-logs/boot_*_1.out. Read that
# number, then divide 6 hours by it to see how many replicates a task
# holds. The pilot writes real replicate files, and the full array skips
# them.
#
# LOGS. --output above is a literal, hardcoded path under $SCRATCH, not
# $SCRATCH itself, because a #SBATCH pragma is plain text to sbatch: it
# expands only Slurm's own %-patterns (%A, %a, ...), never a shell
# variable. A first version of this script tried to pass --output on the
# sbatch command line instead, so it could read $SCRATCH dynamically --
# that depends on remembering the flag on every submit, and a plain
# `sbatch Code/04_bootstrap.slurm` silently fell back to Slurm's own
# default (a slurm-<job>.out file in the submission directory, under
# $HOME) when the flag was missed. The hardcoded path removes that
# failure mode: it is correct for this account on this cluster on every
# submit, with no flag to forget. Update it, together with --partition,
# --mail-user, and --account below, on a different cluster or account.
# mkdir -p the log directory once, before the first submit -- Slurm opens
# the output file before this script runs, so a mkdir inside the script
# is too late. There is no --error flag, so the progress messages of R
# and its output share one file. The repository's own Logs/ directory is
# unrelated to this path and stays empty.
#
# LOGIN SHELL. The shebang above is "bash -l", not plain "bash", so this
# script sources the same profile scripts that set $SCRATCH, $WORK, and
# $HOME at an interactive login. A plain "bash" runs sbatch jobs as a
# non-interactive, non-login shell by default, which on this cluster does
# not source those scripts -- $SCRATCH then reads empty inside the job,
# even though it is set at login, and DO_BOOT_DIR below falls through to
# the guard a few lines down. That guard stays as a second line of
# defense, in case a future cluster does not treat "-l" the same way.
#
# Edit before the first run:
#   --partition, --mail-user, --account, and --output for your cluster.
#   The module load lines below.
#
# SCALE. DO_BOOT_R below sets the replicates for each of the 4 block
# lengths (7, 30, 45, and 60), so 5000 means 20000 fits. The --array
# range must cover them at boot_reps_per_task = 10 replicates for each
# task:
#
#   DO_BOOT_R   replicates   --array
#         100          400     1-40
#         500         2000    1-200
#        1000         4000    1-400
#        5000        20000    1-2000
#
# The "plan" mode prints this range. A full array stops at once when the
# range and the replicate count disagree. DO_BOOT_PARTIAL=1 turns that
# test off, for the pilot and for a recovery run.
#
# The job order puts the replicate first and the block length second, so
# the run extends. To add replicates after a finished run, raise
# DO_BOOT_R, and submit the new tasks alone with DO_BOOT_PARTIAL=1 and
# --array=<first new task>-<last new task>. Every file already on disk
# stays valid. Do not delete $SCRATCH/do-boot to grow the run.
#
# --cpus-per-task is the thread count of one replicate. The R script
# reads SLURM_CPUS_PER_TASK, overrides num.threads in the engine spec,
# and passes the same number to the SHAP step and to the ALE step. A task
# runs its replicates one after another, so the cores never contend.
# Raise or lower this line alone. Change no R code.
#
# 8 is a compromise, not a measurement. ranger threads the tree loop and
# the prediction loop, and both scale well to about 8 threads on this
# data of 3868 rows. A larger count adds thread overhead to 254 small
# kernelshap predictions. Threads also cost efficiency: 8 cores return
# less than 8 times the throughput. If the queue limits your cores and
# not your jobs, 4 threads and twice the array finish sooner.
#
# The time limit covers 10 replicates. One replicate costs about 5
# minutes on 1 core, so 8 cores bring a task well inside 6 hours. A task
# that hits the limit loses only the replicate in flight, because each
# replicate writes its own file. Re-run the same array to finish.
#
# 16G is generous. The data holds 3868 rows and 8 predictors, and one
# forest of 1000 trees needs a few hundred megabytes.

set -euo pipefail

module load R
module load cmake
module load gdal

cd "${SLURM_SUBMIT_DIR}"

# The replicate files and the merged results file go under $SCRATCH, not
# under $HOME, where the repository checkout lives -- see "OUTPUT
# LOCATION" above. "bash -l" in the shebang should already guarantee
# $SCRATCH here (see "LOGIN SHELL" above); this is the fallback. Stop
# here, loudly, rather than silently fall back to Data/boot under $HOME
# and run past its quota partway through the array. --output above is
# hardcoded, so this failure is visible in the real log file this time,
# not lost in a $HOME default.
if [ -z "${SCRATCH:-}" ]; then
  echo "SCRATCH is not set. This script writes bootstrap output under" >&2
  echo "\$SCRATCH, not \$HOME. Set SCRATCH, or override DO_BOOT_DIR" >&2
  echo "directly, before submitting." >&2
  exit 1
fi

export DO_BOOT_R="${DO_BOOT_R:=5000}"
export DO_BOOT_DIR="${DO_BOOT_DIR:=${SCRATCH}/do-boot}"

# Stop here when the setup step never ran, or ran against another R
# module. This costs seconds and needs no package of the analysis.
Rscript Code/04_bootstrap_hpc.R verify

Rscript Code/04_bootstrap_hpc.R run
