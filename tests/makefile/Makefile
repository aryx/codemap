###############################################################################
# Prelude
###############################################################################

export NPROC ?= 8
CFLAGS := -O2 -g
SRCS = $(wildcard *.c)
OBJS = $(patsubst %.c,%.o,$(SRCS))
-include .depend

.PHONY: all clean
all: prog

prog: $(OBJS) | build
	$(CC) -o $@ $^
ifeq ($(OS),Linux)
	strip $@
endif

clean:
	rm -f prog $(OBJS) && for f in *.o; do echo $$f; done

define HELP
usage: make [target]
endef
