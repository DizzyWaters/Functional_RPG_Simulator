.DEFAULT_GOAL := build

GHC := ghc
GHCI := ghci
GHCFLAGS := -Wall -isrc -hide-all-packages -package base
SOURCES := $(wildcard src/*.hs)
APP := build/app/rpg
TEST := build/tests/tests

.PHONY: build run test repl clean

build: $(APP)

$(APP): app/Main.hs $(SOURCES) Makefile
	mkdir -p build/app
	$(GHC) --make $(GHCFLAGS) -outputdir build/app app/Main.hs -o $(APP)

run: build
	./$(APP)

$(TEST): tests/Test.hs $(SOURCES) Makefile
	mkdir -p build/tests
	$(GHC) --make $(GHCFLAGS) -outputdir build/tests tests/Test.hs -o $(TEST)

test: $(TEST)
	./$(TEST)

repl:
	mkdir -p build/repl
	$(GHCI) $(GHCFLAGS) -outputdir build/repl app/Main.hs

clean:
	rm -rf build
