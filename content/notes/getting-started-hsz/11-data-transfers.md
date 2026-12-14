---
title: Transferring Data
date: 2026-12-08T00:00:00Z
type: docs
weight: 110
menu:
    getting-started-hsz:
---

To maintain the high security posture of the HSZ, access to external websites is restricted by an HTTP proxy server and data transfer protocols are limited. To ingress to the project’s HSZ storage, please use the methods below.

## Globus

Globus is the primary data transfer tool for transferring data into the HSZ. It is a research data management services developed by the University of Chicago to transfer, synchronize, and share datasets across storage systems. It is available through the [Globus Web Interface](https://app.globus.org/) or the [Globus CLI](https://docs.globus.org/cli/).

Transfers using Globus travel through the **UVA IVY DTN**. The UVA IVY DTN is a [high assurance](https://docs.globus.org/guides/overviews/high-assurance/) subscription that enforces encryption of protected data during transit in addition to enhanced security features.

Please see our tutorial on [Using Globus to Transfer Data](/notes/globus-data-transfer/) as well as Globus’ [documentation](https://docs.globus.org/) for more information on how to leverage it for your project’s workflows.

## HTTP Proxy

An HTTP proxy is an intermediary server between the VM and the external network. Any external connection to the VM must travel through the HTTP proxy server.

Any external domain must be vetted by RC system administrators to ensure the domain meets security requirements before being made accessible through the HTTP proxy. Please submit security review requests to [ivy-support@virginia.edu](mailto:ivy-support@virginia.edu)

Once the security review has been completed for the domain, it will be approved for access from web browser of the VM. Depending on the research use case, access to the domain may be time limited.
