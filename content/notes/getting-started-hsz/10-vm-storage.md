---
title: HSZ Storage
date: 2026-12-08T00:00:00Z
type: docs
weight: 100
menu:
    getting-started-hsz:
---

Storage is available and only accessible to authorized project members.

Similar to the Standard Security Zone (SSZ), there are two shared storage services available to projects: High Security Research Standard Storage (`/standard`) and High Security Research Project Storage (`/project`). Please see our [storage page](https://rc.virginia.edu/services/compute-and-storage/storage-aftonrivanna) for information on the features of both.

## Personal Directory (/home)

The personal directory for individual data storage is mounted under `/home/$USER`. Minimal space is allotted for `/home` directories per VM. Individual home directories are not shareable but are suitable for storing software configuration files and personal files.

## Shared Storage (/standard & /project)

Shared storage is mounted under either `/standard/ivy-xxx-xxx` or `/project/ivy-xxx-xxx` where `ivy-xxx-xxx` is the name of your project’s Grouper group name assigned during resource provisioning. The group name can be found on the project page on the **Ivy Services App**.

Similar to SSZ, `/standard` storage is recommended for long-term storage of HPC job outputs and it is not suited for running Rio HPC jobs. `/project` storage is recommended for running HPC jobs.

## Requesting Storage

1 TB of `/standard` is provisioned to each project at no cost. Additional storage, including `/project`, can be requested using the [Research Computing Resources Portal](https://rc.virginia.edu/request-manage/research-computing-resources-portal).

## Rio HPC

{{< warning >}}
Personal `/home` storage directories are not mounted on Rio HPC compute nodes. Compute jobs referencing files within `/home` are not available.
{{< /warning >}}

As noted above, `/project` storage is recommended for running Rio HPC jobs.
