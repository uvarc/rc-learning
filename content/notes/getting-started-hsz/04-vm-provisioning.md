---
title: VM provisioning
date: 2026-12-08T00:00:00Z
type: docs
weight: 40
menu:
    getting-started-hsz:
        parent: Requesting Access to the HSZ
---

{{< figure src="/notes/getting-started-hsz/img/vm-provisioning.png" alt="Swimlane flowchart of Resource Provisioning. The researcher submits a provisioning request through the Ivy Services App. User Services verifies PI eligibility and regulatory requirements, generates a resource provisioning ticket and a Grouper group, records billing information if applicable, and tests the VM. Infrastructure submits the HSVPN filter request for the group and the IP address request, then provisions the virtual machine and HSRSS storage." >}}

Once the project is requested, the RC team will begin to provision the VM

1. **Project Approval** – User Services (US) will verify project eligibility by confirming the project lead is a PI and collect relevant regulatory information as applicable. For example, if the project involves health research data with PHI, they may ask the PI for the corresponding IRB-HSR project number and to ensure the protocol includes a waiver of HIPAA authorization.
2. **Grouper** – Once confirmed, the project’s Grouper group will be requested. This group helps ensure only authorized users are able to access project resources. While RC is responsible for managing this Grouper group, any changes to group composition can be submitted by the **PI** via the **Ivy Services App** or [ivy-support@virginia.edu](mailto:ivy-support@virginia.edu)
3. **HSVPN Filter** – Authorized access to project resources is further enforced through HSVPN filters managed by ITS Networks. RC submits the filter request on behalf of the project.
4. **IP Address** – The IP address used to connect to the VM is created. Once active, the IP address can be found on the project page on the **Ivy Services App**.
5. **Provision VM** – The VM server will be provisioned based on the configuration requested using the appropriate security baseline. This includes installing requested software.
6. **Provision High Security Research Standard Storage (HSRSS)** – Each project is provided with 1 TB of HSRSS at no cost. Additional storage can be requested after the project is provisioned using the [Research Computing Resources Portal](https://rc.virginia.edu/request-manage/research-computing-resources-portal).
