#!/bin/bash
#SBATCH --job-name=episodic-study
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=64
#SBATCH --mem=160G
#SBATCH --time=24:00:00
#SBATCH --output=episodic-study-%j.out
#
# The validation study on a computing cluster that uses Slurm. Everything
# is given from the root of the clone, on a login node:
#
#   module avail R                                 which versions of R there are
#   export R_MODULE=R/<version>                    the one to use, every time
#   bash data-raw/validation/run_study_slurm.sh packages      once
#   sbatch data-raw/validation/run_study_slurm.sh rehearsal   a trial
#   sbatch data-raw/validation/run_study_slurm.sh study       the study
#   squeue -u $USER                                is it waiting or running?
#
# The rehearsal uses development seeds and overwrites the results folder:
# give it a clone of its own. A study that reached its time limit goes on
# where it stopped when it is submitted again. The study uses one node,
# since its workers are forks of one R session.
set -euo pipefail

what="${1:-}"
case "$what" in
  packages | rehearsal | study) ;;
  *) echo "Say what to run: packages, rehearsal or study." >&2; exit 1 ;;
esac
if [ ! -f data-raw/validation/run_study.R ]; then
  echo "Run this from the root of the clone." >&2
  exit 1
fi
if command -v module > /dev/null 2>&1; then
  : "${R_MODULE:?Set R_MODULE to a version of R that module avail R lists}"
  # The module system itself reads variables that may be unset.
  set +u
  module purge
  module load "$R_MODULE"
  set -u
fi

# Packages go to a library in the home directory, one per version of R.
R_LIBS_USER="$HOME/R/episodic-$(Rscript -e 'cat(as.character(getRversion()))')"
export R_LIBS_USER
mkdir -p "$R_LIBS_USER"

if [ "$what" = packages ]; then
  Rscript -e '
    options(repos = c(CRAN = "https://cloud.r-project.org"))
    if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
    remotes::install_deps(dependencies = NA, upgrade = "never")
    wanted <- c("pkgload", "future", "future.apply", "parallelly", "scanstatistics")
    install.packages(setdiff(wanted, rownames(installed.packages())))
    missing <- Filter(function(p) !requireNamespace(p, quietly = TRUE), wanted)
    if (length(missing) > 0) stop("Not installed: ", paste(missing, collapse = ", "))
  '
  exit 0
fi

# One thread per worker: the workers already use every core.
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export EPISODIC_VALIDATION_WORKERS="${SLURM_CPUS_PER_TASK:-1}"
if [ "$what" = rehearsal ]; then export EPISODIC_VALIDATION_REHEARSAL=true; fi

# The throwaway databases go to R's temporary directory. On a cluster
# that must be the node's own disk, not the shared file system.
echo "Temporary files: ${TMPDIR:-/tmp}"
Rscript data-raw/validation/run_study.R
