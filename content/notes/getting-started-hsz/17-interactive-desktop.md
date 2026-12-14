---
title: Interactive Desktop
date: 2026-12-08T00:00:00Z
type: docs
weight: 170
menu:
    getting-started-hsz:
        parent: Open OnDemand
---

The Interactive Desktop application launches a virtual desktop session.

The Desktop app is a tool for managing files and launching applications from a familiar desktop interface.

{{< figure src="/notes/getting-started-hsz/img/mate-desktop.png" alt="MATE desktop session with a top menu bar containing Applications, Places, and System, followed by launcher icons for a file manager, a terminal, and Firefox. Computer, Home, and Trash icons sit at the upper left of a blue-to-green background." >}}

A **Firefox** browser is available and can be used to browse the web. The browser must be launched from a terminal with the network proxy set. Use the following commands in a terminal:

```bash
export HTTP_PROXY=http://felix-s.hpc.virginia.edu:8080
export HTTPS_PROXY=http://felix-s.hpc.virginia.edu:8080

firefox
```
