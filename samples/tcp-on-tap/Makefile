# SPDX-FileCopyrightText: 2019-2026 Gwen Weinholt
#
# SPDX-License-Identifier: EUPL-1.2+

LOKO := ../../loko
LOKO_SOURCE := ../../.akku/lib

PROGRAM := tcp-on-tap

all: $(PROGRAM)

.akku/env:
	akku install

$(PROGRAM): $(PROGRAM).sps $(LOKO) .akku/env
	LOKO_SOURCE=$(LOKO_SOURCE) .akku/env $(LOKO) -ftarget=linux --compile $< --output $@

run: $(PROGRAM)
	.akku/env ./tcp-on-tap tap0

clean:
	rm -f $(PROGRAM)
