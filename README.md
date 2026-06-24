<!--
SPDX-FileCopyrightText: 2022 Gwen Weinholt

SPDX-License-Identifier: EUPL-1.2+
-->

# Loko Scheme

Loko Scheme is an implementation of the algorithmic language Scheme.
It runs on Linux/amd64, NetBSD/amd64 and on bare amd64 hardware. Both
the R6RS and the R7RS standards are supported.

Loko Scheme is intended to be a platform for application and operating
system development. It is written purely in Scheme and some assembler.
There's no C code at the bottom; Loko is the last turtle.

Loko starts quickly. The Loko REPL currently starts in 1.2 ms ± 0.2 ms
on an AMD 3950X according to [Hyperfine][hyperfine]. Loko does fairly
well in the [R7RS benchmarks][r7rs-benchmarks].

 [hyperfine]: https://github.com/sharkdp/hyperfine
 [r7rs-benchmarks]: https://ecraven.github.io/r7rs-benchmarks/

## Current status

Loko Scheme generally works well enough to be used in applications,
and is being used in at least one application the author knows about.

It passes almost everything in Racket's R6RS test suite and Chibi's
R7RS test suites. Any deviations from the reports is considered to be
a bug.

The current limitations compared to other popular Scheme
implementations are:

* The memory allocator uses a fixed heap size, which can be controlled
  at start with the `LOKO_HEAP` variable.

* There is no foreign function interface.

* There is no support for architectures other than AMD64.

* Inexact numbers use only IEEE single precision.

* The compiler is not invoked by `eval`. Compilation is only
  ahead-of-time, giving statically linked binaries.

(None of the limitations are beyond fixing).

The packages in [Akku](https://akkuscm.org) work for the most part.
Packages that use require implementation-specific extensions are
generally not yet ported to Loko.

## Hardware support

* Minimal EFI support to fetch ACPI and SMBIOS info
* Networking (rtl8169, rtl8139, eepro100, e1000e, virtio-net, tuntap) with TCP/IP support.
* Disk (ATA, ATAPI, SCSI, IDE, AHCI) drivers with FAT file system support.
* Video (VESA VBE, Bochs graphics).
* Serial (8250 UART).
* PS/2 keyboard and mouse support.
* USB stack with USB1.0 (UHCI), USB2.0 (EHCI), HID & mass storage support.

## Documentation

[The Loko Scheme Developer's Manual](https://scheme.fail/manual/loko.html) is
available online. It is also available
in [PDF format](https://scheme.fail/manual/loko.pdf).

It contains a lot of relevant and interesting information, so please take a look.

The manual can also be build from the Texinfo sources with `make
manual`.

## Building

See the section
[Building Loko](https://scheme.fail/manual/loko.html#Building) in
the manual.

## Resources

Discussions happen on the mailing list. You can subscribe by
visiting <https://lists.scheme.fail>.

Other resources:

* The [Loko Scheme](https://scheme.fail/) website.
* [Loko Scheme on GitLab](https://gitlab.com/weinholt/loko).
* The IRC channel `#scheme` on [Libera.Chat](https://libera.chat/).
* The Usenet group comp.lang.scheme, available through any Usenet
  provider,
  e.g. [Eternal September](https://www.eternal-september.org/).

## Troubleshooting

* If you should run Loko in a virtualized environment and  get an error like
  '... the system does not support #AC', then see section 2.2.2 
  [Running inside a virtual machine](https://scheme.fail/manual/loko.html#Running-inside-a-virtual-machine").

## License

Copyright © 2019-2026 Gwen Weinholt

Licensed under the [EUPL-1.2-or-later](https://joinup.ec.europa.eu/collection/eupl/eupl-text-eupl-12).
