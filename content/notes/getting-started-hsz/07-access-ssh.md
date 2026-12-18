---
title: Linux VM – Access from SSH
date: 2026-12-08T00:00:00Z
type: docs
weight: 70
menu:
    getting-started-hsz:
        parent: Connecting to the System
---

1. Start the HSVPN.
2. Open the SSH client on your workstation (e.g. macOS terminal, Windows PowerShell, MobaXterm terminal) and type the command below. Replace `mst3k` with your UVA Computing ID and the `x`’s with the IP address of the VM.

    {{< info >}}Note: the IP address can be found on the project page on the **Ivy Services App**.{{< /info >}}

    ```bash
    ssh mst3k@10.xxx.xx.xxx
    ```

3. When prompted enter your UVA password and login!

    {{< info >}}Note: If you need assistance with your UVA Computing ID or password, please visit the [Identity and Access Management Portal](https://in.virginia.edu/profile){{< /info >}}
