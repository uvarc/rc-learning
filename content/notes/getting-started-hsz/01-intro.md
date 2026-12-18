---
title: Research Computing High Security Zone Overview
date: 2026-12-08T00:00:00Z
type: docs
weight: 10
menu:
    getting-started-hsz:
---

The High Security Zone (HSZ) is designed to support research involving controlled access, regulated, or otherwise highly sensitive data. This environment provides secure computing and storage that meet institutional regulatory requirements for projects with highly sensitive research data.

## High Security Zone Architectural Design

{{< figure src="/notes/getting-started-hsz/img/hsz-overview.png" alt="Architecture diagram of the Research High-Security Zone. A researcher with a digital certificate connects over TLS through the ACL VPN, then by SSH or HTTPS to virtual frontends in the Ivy cloud. Ivy submits jobs with Slurm to the Rio HPC control node and compute nodes, and checks identities over LDAPS against IAM assets (Fisher, Grouper) and Active Directory in UVA ITS enterprise infrastructure. Ivy connects to Standard Storage over CephFS and to Project Storage, and Rio connects to Project Storage over GPFS and to Standard Storage. A DTN connects both storage systems to the Globus Web App, where researchers and an external data source exchange encrypted data." >}}

From a researcher’s perspective, the HSZ is primarily composed of three distinct components: the access zone (Ivy Cloud), the computing zone (Rio HPC), and the storage zone (Standard and Project Storage).

Together, these components provide a secure environment for accessing, analyzing, and storing highly sensitive research data.

- The **access zone** is where researchers log into their **Ivy Virtual Machine (VM)**. An Ivy VM provides a secure cloud computing environment available in both Windows and Linux operating systems. To provide project-level resource isolation, each project is provisioned with its own VM. Multiple authorized users are able to access and work within a project’s VM concurrently.
- The **compute zone** is the **Rio HPC** cluster, which provides computational resources for analyses. It currently includes CPU nodes and NVIDIA HGX H200, NVIDIA GH200, and L40 GPU nodes. Researchers submit computational jobs to Rio through the Open OnDemand web portal or from their Ivy VM's terminal using the Slurm workload manager.
- The **storage zone** provides centralized storage resources for projects and is composed of High Security Research **Project** (`/project`) and **Standard** (`/standard`) storage. Each project is provisioned with 1 TB of High Security Research Standard storage at no cost. Additional storage, including high-performance Project storage suitable for Rio HPC analyses, can be requested through the [RC Resources Portal](https://user-resource-requests.rc.virginia.edu/home).

## Permitted Data Types

The HSZ is authorized to host the following regulated data types: highly-sensitive data, health research data with PHI, [Controlled Unclassified Information (CUI)](https://security.research.virginia.edu/research-data-security-compliance/controlled-unclassified-information), [NIH Controlled-Access Data (CAD)](https://grants.nih.gov/policy-and-compliance/policy-topics/sharing-policies/accessing-data/requirements), FERPA, and [Export Controlled](https://security.research.virginia.edu/export-controls/export-controls-regulations).

While specifically designed for highly sensitive data, public, internal-use, and sensitive data are also permitted to be stored and processed in the HSZ.

{{< info >}}
Note: not all regulated data types are authorized for use with Rio HPC. For more information on the data types, please see the [RC Systems Data Sensitivity page](https://rc.virginia.edu/getting-started/get-access-high-performance-computing-resources/rc-systems-data-sensitivity) on our website.
{{< /info >}}
