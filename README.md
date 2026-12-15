# EEG–fMRI cognitive control: analysis code
Research code for the supraliminal and strongly masked Go/No-Go study. 

## Running
Launch MATLAB or R from the repository root. Run MATLAB scripts using the Editor or `run` only if the current directory remains the repository root (MATLAB `run` can change directories; alternatively use `addpath` then invoke the script by name). For R use `Rscript 01_behaviour/plot_accuracy.R` and analogous paths. See each directory README. Outputs are local and ignored by Git.

## Software
MATLAB with Statistics and Machine Learning Toolbox; modern graphics functions require a recent release (R2020a or later recommended, not tested). SPM12 (original batch metadata revision 7771) for historical fMRI models. R: afex, writexl, tidyverse, ggplot2, viridis, rstatix; plotting uses linewidth (ggplot2 >=3.4). Original ERP analysis targeted R 3.6.3; compatible package versions must be selected separately. No Python source was supplied. No exact environment lockfile was available.

