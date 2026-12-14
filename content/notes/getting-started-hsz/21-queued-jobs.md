---
title: Checking Queued Jobs
date: 2026-12-08T00:00:00Z
type: docs
weight: 210
menu:
    getting-started-hsz:
        parent: Slurm
---

To display the status of only your active jobs, type:

```bash
squeue -u <your_user_id>
```

The `squeue` command will show pending jobs and running jobs, but not failed, canceled, or completed jobs. A job's status is indicated by: PD (pending), R (running), or CG (exiting).

```bash
-bash-4.2$ squeue -u mst3k

JOBID   PARTITION   NAME     USER   ST   TIME   NODES  NODELIST(REASON)

standard    job_sci  mst3k  R    1:45    1     udc-aw38-34-l
```