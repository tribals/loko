# SPDX-FileCopyrightText: 2019-2026 Gwen Weinholt
#
# SPDX-License-Identifier: EUPL-1.2+

LOKO := ../../../loko
LOKO_SOURCE := ../../../.akku/lib

PROGRAM := ata-test

all: $(PROGRAM)

.akku/env:
	akku install

$(PROGRAM): $(PROGRAM).sps $(LOKO) .akku/env
	LOKO_SOURCE=$(LOKO_SOURCE) .akku/env $(LOKO) --verbose -ftarget=pc --compile $< --output $@

test: test-ide test-sata

test-sata: $(PROGRAM) testdisk.img
	qemu-system-x86_64 -enable-kvm -kernel $(PROGRAM) -m 512 -M q35 \
	  -nographic -serial stdio -monitor none -vga none -append 'CONSOLE=com1' \
          -device isa-debug-exit,iobase=0xf4,iosize=0x04 \
	  -hda testdisk.img; exit $$(($$? >> 1 ))

test-ide: $(PROGRAM) testdisk.img
	qemu-system-x86_64 -enable-kvm -kernel $(PROGRAM) -m 512 \
	  -nographic -serial stdio -monitor none -vga none -append 'CONSOLE=com1' \
          -device isa-debug-exit,iobase=0xf4,iosize=0x04 \
	  -hda testdisk.img; exit $$(($$? >> 1 ))

.INTERMEDIATE: testdisk.img

testdisk.img:
	dd if=/dev/zero of=$@ bs=512 seek=$$(( ( 16 * 1024 * 1024 * 1024 ) / 512 - 1 )) count=1

clean:
	rm -f $(PROGRAM) testdisk.img
