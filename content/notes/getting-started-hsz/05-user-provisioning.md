---
title: User Provisioning
date: 2026-12-08T00:00:00Z
type: docs
weight: 50
menu:
    getting-started-hsz:
        parent: Requesting Access to the HSZ
---

{{< figure src="/notes/getting-started-hsz/img/user-provisioning.png" alt="Swimlane flowchart of User Provisioning. The researcher completes a background check, required training, and workstation configuration for HSVPN access, then accesses the VM. User Services generates user provisioning tickets, verifies training, adds the user to the project group and mailing list, submits the HSVPN filter request for the user, and approves the user for access on the Ivy Services App. Infrastructure creates the DTN landing on HSRSS. The Office of Research Security verifies training and the background check if applicable." >}}

All user provisioning requests must be submitted by the PI through the [**Ivy Services App**](https://services.rc.virginia.edu/), either during the initial project provisioning request, or from the project page.

To begin the user provisioning workflow all users must sign the **Research Use Data Agreement(s) (RUDA)**. This agreement outlines the policies users and PIs are required to follow to access HSZ resources and ensure the security posture of the environment is maintained.

When a project member is added to the project by the PI, an automated email will be sent to their virginia.edu inbox which includes a link to the **Ivy Services App** for signing the agreement.

If you did not receive the email, please contact [ivy-support@virginia.edu](mailto:ivy-support@virginia.edu) and we’d be happy to re-send it.

{{< warning >}}
It is critical the RUDA is signed to allow RC to begin provisioning the user for access.
{{< /warning >}}

While they complete the user provisioning process, there are trainings to complete to ensure access is granted seamlessly.

## Training Requirement

In order to use the HSVPN and access project resources, **all authorized users** are required to complete the [High Security Awareness Training (HSAT)](https://security.virginia.edu/hsat-info). This training is required to be completed annually via the [Litmos training platform](https://virginia.litmos.com/home/dashboard).

For CUI and NIH CAD projects, [Safeguarding CUI training](https://security.research.virginia.edu/research-data-security-compliance/controlled-unclassified-information) is also required for access to be granted. This is completed on Workday in collaboration with the Office of Research Security. More information on how to be enrolled and complete the training is available at: [https://security.research.virginia.edu/research-data-security-compliance/controlled-unclassified-information](https://security.research.virginia.edu/research-data-security-compliance/controlled-unclassified-information)

## Background Check

A background check is required for CUI or NIH CAD projects. The background check and verification process is facilitated by UVA HR and the Office of Research Security through Workday.

Typically, the standard background check performed prior to employment suffices, if not, ORS will work with HR and the requested authorized user to complete the necessary steps.

## Workstation Configuration for HSVPN access

HSVPN access is required to login to project resources. The workstation used to connect to the VM must be configured to ensure it is protected and meets security requirements.

Depending on how the workstation is managed, you may need to work with your local IT support (or LSP) to ensure it is configured correctly.

1. **Install VPN Assessment Application (Opswat)** – [Opswat](https://in.virginia.edu/vpncheck) is the University’s VPN assessment application to ensure the workstation connecting to the HSVPN is compliant with [University policy](https://security.virginia.edu/security-network-connected-devices-standard). This includes using an updated operating system, enabling host-based firewalls, installing and enabling [antimalware software](https://in.virginia.edu/antivirus), enabling whole-disk encryption, and enabling a device password. Please see [https://in.virginia.edu/vpncheck](https://in.virginia.edu/vpncheck) for more information on resolving issues flagged by Opswat.
2. **Install Cisco AnyConnect VPN Client** – [Cisco AnyConnect](https://in.virginia.edu/vpn) is the VPN client for the University. It is available for download at the UVA ITS Software Gateway.

## Globus DTN Landing

Globus is the primary method for transferring data into the HSZ. A DTN landing is created by RC for every authorized user so that data can be transferred through the **UVA IVY DTN** into their project’s storage directory.

## Ivy Users Group Email

RC will add authorized users @virginia.edu email handle to the group email list ([ivy-notifications@virginia.edu](mailto:ivy-notifications@virginia.edu)). This is used to communicate system-level changes and updates.

## HSVPN Filter (User)

For an additional layer of security, each authorized user will be added to the HSVPN filter created during the initial resource provisioning. This request is submitted by RC on behalf of the user.

Once the steps above have been completed you will be notified via email when access is granted. This email will include a link to the project page on the **Ivy Services App** where you can find the IP address (e.g., `10.xxx.xx.xxxx`) you’ll use to connect to the VM as well as the project group name (e.g., `ivy-xxx-xxxx`).
