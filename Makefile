SCALA_CLI ?= scala-cli
SOURCES := compiler/project.scala $(wildcard compiler/src/*.scala)

.PHONY: all unit lang test clean

all: build/trec

build/trec: $(SOURCES)
	@mkdir -p build
	$(SCALA_CLI) --power package compiler -o $@ -f

# Unit tests of the Scala code.
unit:
	$(SCALA_CLI) test compiler

# Language tests. One milestone only: make lang T=tests/milestone-1
lang: build/trec
	python3 tests/run.py $(T)

test: unit lang

clean:
	rm -rf build
