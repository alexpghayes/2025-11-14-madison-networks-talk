#!/bin/bash
#SBATCH --job-name hbad      # Set a name for your job. This is especially useful if you have multiple jobs queued.
#SBATCH --partition medium     # Slurm partition to use
#SBATCH --ntasks 1          # Number of tasks to run. By default, one CPU core will be allocated per task
#SBATCH --time 4-00:20        # Wall time limit in D-HH:MM
#SBATCH --mem-per-cpu=8000     # Memory limit for each tasks (in MB)
#SBATCH -o outs/Rt_%j.out    # File to which STDOUT will be written
#SBATCH -e outs/Rt_%j.err    # File to which STDERR will be written
# #SBATCH --mail-type=ALL       # Type of email notification- BEGIN,END,FAIL,ALL
# #SBATCH --mail-user=tylermc@uw.edu Email to which notifications will be sent

module load GCC
module load R
Rscript simulate_graphs_from_params_hyderabad_v2.R  outs/hbad_"$SLURM_ARRAY_TASK_ID".Rout
