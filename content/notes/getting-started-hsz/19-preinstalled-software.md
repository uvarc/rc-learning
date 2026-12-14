---
title: Preinstalled Software
date: 2026-12-08T00:00:00Z
type: docs
weight: 190
menu:
    getting-started-hsz:
---

Preinstalled software can be requested during the initial provisioning request submitted through the Ivy Services App. Additional software can be installed upon request, subject to license, compatibility, and security requirements.

Software that has not already been approved for use in the HSZ must undergo a security evaluation before installation. To request a software installation or security review, please contact [ivy-support@virginia.edu](mailto:ivy-support@virginia.edu).

## Linux VMs – Software Modules

Linux VMs include a base installation of software by default. Users access installed software through the Lmod Module System.

To use an application, load its corresponding module using the module load command. For example:

```bash
module load apptainer/1.3.1
```

Modules are loaded only within your current shell session. For repeated use, software must be reloaded every time you log in or start a new shell session.

Modules must also be loaded within batch job scripts when running jobs on compute nodes.

## Module Basics

Some basic commands to use lmod:

- `module avail` - lists every module available to load
- `module key <keyword>` - searches for modules in a category specified (e.g., `module key bio`)
- `module spider <module-name>` - prints information about the software including different offered versions
- `module load <module-name>` - load the desired software (use `module load <module-name/ver-number>` to load a specific version)
- `module unload <module-name>` - unloads the desired software
- `module list` - prints all currently loaded modules
- `module purge` - unloads all modules

## Python & R packages

Since `/home` is not mounted on Rio compute nodes, locally installed Python and R packages must be stored in a location accessible from the compute nodes (i.e., `/standard` or `/project`).

By default, both languages may install packages or environments to your `/home` directory. Configuration changes are therefore necessary to ensure that locally installed packages are available when submitting compute jobs to Rio HPC.

Instructions for each are posted on our website:

- [Conda environments](https://archive.rc.virginia.edu/userinfo/hpc/software/miniforge/#using-conda-environments-on-rio "Using Conda Environments on Rio page from the RC Website")
- [R libraries](https://archive.rc.virginia.edu/userinfo/hpc/software/r/#submitting-jobs-to-rio "Submitting Jobs to Rio page from the RC Website")

Additional configuration is not necessary when using interactive JupyterLab or RStudio sessions from OOD.

## Windows Software

Windows VMs include a selection of preinstalled Microsoft and analytical software including:

- Microsoft software - Office LTSC 2024, Visual Studio Code
- Development and analytical software - Miniforge, R, RStudio.

All applications running on a Windows VM execute using the VM's allocated computing resources, including its CPU and memory. Unlike Linux VMs, Windows VM workloads cannot run on shared Rio HPC compute nodes. The VM’s allocated resources therefore determine the computing capacity available to applications and analyses.

If your software or workload requires additional computing resources, you may request an upgrade or downgrade to your configuration by contacting [ivy-support@virginia.edu](mailto:ivy-support@virginia.edu). Changes are subject to resource availability.
