---
title: Canceling a Job
date: 2026-12-08T00:00:00Z
type: docs
weight: 220
menu:
    getting-started-hsz:
        parent: Slurm
---

To delete a job from the queue, use the `scancel` command with the job ID number at the command line prompt:

```bash
scancel 18316
```

To cancel all your jobs, run this command:

```bash
scancel -u $USER
```