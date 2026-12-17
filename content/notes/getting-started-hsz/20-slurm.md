---
title: Slurm
date: 2026-12-08T00:00:00Z
type: docs
weight: 200
menu:
    getting-started-hsz:
---

Slurm manages the hardware resources on the cluster (e.g. compute nodes/cpu cores, compute memory, etc.) and allows you to request resources within the cluster to run your code.

It is used for submitting jobs to compute nodes from an access point (**Linux VM**). Frontends are intended for editing, compiling, and submitting jobs, while production jobs go to the compute nodes through the resource manager.

Slurm has [documentation](https://slurm.schedmd.com/ "Official Slurm Documentation") and we have [condensed notes](https://archive.rc.virginia.edu/userinfo/hpc/slurm/ "Slurm Job Manager page on the RC Website") on our website.

## Partitions

Rio has several partitions (or queues) for job submissions. You will need to specify a partition when you submit a job. To see the partitions that are available to you, type `qlist` at the command-line prompt.

{{< figure src="/notes/getting-started-hsz/img/rio-partitions.png" alt="Terminal output of the qlist command, a table with the columns Queue (partition), Total Cores, Free Cores, Jobs Running, Jobs Pending, and Time Limit. It lists four partitions: standard with a 7-day limit, and gpu, gpu-h200, and gpu-gh200-public with 3-day limits." >}}

## Slurm Script Example

A Slurm script is a bash script with Slurm directives (`#SBATCH`) and command-line instructions for running your program.


```bash
#!/bin/bash
#SBATCH --nodes=1                   #total number of nodes for the job
#SBATCH --cpus-per-task=1           #total number of cores for the job
#SBATCH --time=1-12:00:00           #amount of time for the whole job
#SBATCH --partition=standard        #the queue/partition to run on
#SBATCH --account=ivy-hip-name      #name of your Ivy group


module purge
module load goolf R       #load modules that my job needs
Rscript myProg.R          #command-line execution of my job
```

## Submitting a Slurm Job

To submit the Slurm command file to the queue, use the `sbatch` command at the command line prompt.

Note that `/home` only exists on the VM and compute nodes do not have access to it. Job submission needs to be done from `/standard` or `/project` storage, and it is recommended to include the complete file paths in the script.

## Submitting an Interactive Slurm Job

To submit an interactive SLURM job to the queue, use the `ijob` command at the command line prompt.

For example, if you want to run an interactive application on a compute node in the standard queue using one CPU, we can submit it as follows:

```bash
-bash-4.1$ ijob -c 1 -p standard -A ivy-hip-name -t 06:00:00

salloc: Pending job allocation 21640112

salloc: job 21640112 queued and waiting for resources

salloc: job 21640112 has been allocated resources

salloc: Granted job allocation 21640112

srun: Step created for job 21640112

udc-aw34-21c0-teh1m$
```
