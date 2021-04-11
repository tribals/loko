# Copyright © 2021 Göran Weinholt
# SPDX-License-Identifier: AGPL-3.0-or-later

LOKO := ../../loko
LOKO_SOURCE := ../../.akku/lib

programs := $(patsubst %.sps,%,$(wildcard *.sps))

all: $(programs)

$(programs): %: %.sps $(LOKO)
	LOKO_SOURCE=$(LOKO_SOURCE) $(LOKO) --compile $< --output $@

clean:
	rm -f $(programs)
