.PHONY: all install test

all: list-keyboards

test: list-keyboards
	@set -eu; tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	$(CXX) -std=c++14 -Wall -Wextra -Werror ../../test/mac-selector.cpp -o "$$tmp/selector"; \
	"$$tmp/selector"; \
	$(CXX) -std=c++14 ../../test/mac-missing.cpp -framework IOKit -framework CoreFoundation -o "$$tmp/missing"; \
	"$$tmp/missing"; \
	./list-keyboards

install: list-keyboards
	mkdir -p $(DESTDIR)/bin
	cp $< $(DESTDIR)/bin

list-keyboards: list-keyboards.c keyboard-properties.h
	$(CC) $< -o $@ -framework IOKit -framework CoreFoundation
