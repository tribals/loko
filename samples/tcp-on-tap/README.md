<!--
SPDX-FileCopyrightText: 2022 Gwen Weinholt

SPDX-License-Identifier: EUPL-1.2+
-->

# TCP/IP on Linux tap interface demo

Lets you exercise the Loko TCP/IP stack on a Linux tap interface.

```
$ sudo tunctl -t tap0 -u $USER
$ sudo ip a a 10.20.30.1/24 dev tap0
$ sudo ip link set tap0 up
```

Then type `make run` to get the sample going. Read the output for
further instructions.
