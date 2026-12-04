KEG ?= ./bin/keg
export PATH := $(CURDIR)/bin:$(PATH)

.PHONY: build lint test check clean

build:
	$(KEG) build

lint:
	$(KEG) lint

test:
	$(KEG) run test-all-keg

check: lint test

clean:
	$(KEG) clean
