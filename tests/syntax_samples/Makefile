# Build rules
CC ?= gcc
CFLAGS := -O2 -Wall $(EXTRA)
SRCS = $(wildcard src/*.c)
OBJS = $(SRCS:.c=.o)

.PHONY: all clean

all: app

app: $(OBJS)
	$(CC) $(CFLAGS) -o $@ $^

%.o: %.c
	@echo "compiling $<"
	$(CC) -c $< -o $@

ifeq ($(DEBUG),1)
CFLAGS += -g
endif

clean:
	rm -f $(OBJS) app \
	  core
include extra.mk
