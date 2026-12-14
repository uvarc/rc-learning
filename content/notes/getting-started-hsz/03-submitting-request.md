---
title: Submitting a Request
date: 2026-12-08T00:00:00Z
type: docs
weight: 30
menu:
    getting-started-hsz:
        parent: Requesting Access to the HSZ
---

Projects can only be requested by the **PI** via the [Ivy Services Application](https://services.rc.virginia.edu/). The following fields are available on the project requesting page:

1. **Member Information** – Adding project members to this section triggers the user provisioning workflow. Only add users who should be authorized for access.
2. **School / Department Affiliation** – Indicate the School the PI is primarily affiliated with.
3. **Project Title** – Assign a name to the project.
4. **Description** – Provide a substantive description of your project including the type of regulated data to be stored and processed, software requirements, and planned analyses. This enables us to better understand your project and configure the environment so that it meets your project’s requirements.
5. **Regulatory Classification** – Use this section to indicate the regulatory classification(s) applicable to the data for the project. Please check the boxes for the applicable classification. If none of the available options apply, please indicate the data type in the “Other Sensitive Data” field. Note: if working with **NIH CAD**, please select both the CUI and Other Sensitive Data box and add the NIH CADR you are planning to access to the text field.
6. **Technical Control Plan (TCP) Number** – The TCP number is assigned to documentation related to NIH CADR, CUI, and Export Control projects.
7. **Billing** – Use this section to enter the FDM worktag charges will be applied to.

    {{< info >}}Note: While the **Rio Frontend** are offered at **no cost**, please enter a valid FDM so that we can facilitate any configuration upgrade and charge the correct account seamlessly.{{< /info >}}

8. **Virtual Machine (Base Configuration)** – Select the configuration of the VM environment. The base configuration can be upgraded or downgraded by contacting Ivy Support ([ivy-support@virginia.edu](mailto:ivy-support@virginia.edu)).
9. **Virtual Machine (Operating System)** – Select the OS for your VM environment: either Windows or CentOS (Rocky Linux 8).

    {{< warning >}}Note: Access to Rio is only available to **Linux VMs**. Windows VMs do not have access to Rio HPC.{{< /warning >}}

10. **Pre-Installed Software** – After an OS is selected, software available to be pre-installed to the VM will be listed. Check the box of the software needed for the project and provide the licensing information when requested by RC staff.

Once all the fields are complete, select the submit button.
