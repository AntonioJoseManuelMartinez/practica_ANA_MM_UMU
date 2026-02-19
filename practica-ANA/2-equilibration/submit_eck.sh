#!/bin/bash
#
#SBATCH -p eck-q
#SBATCH --chdir=/home/alumno14/Master/MM/practica-ANA/2-equilibration
#SBATCH -J equilibrado
#SBATCH --cpus-per-task=1

date
gmx mdrun -deffnm ana -c ana.g96 -nt 1
date



