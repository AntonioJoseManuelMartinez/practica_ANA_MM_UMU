#!/bin/bash
#
#SBATCH --job-name=run_298
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=16          # Usamos 16 cores
#SBATCH --time=1-00:00:00
#SBATCH --partition=eck-q

date
gmx mdrun -s ana_298K_500ps.tpr -c ana_298K_500ps.g96 -nt 16
date
