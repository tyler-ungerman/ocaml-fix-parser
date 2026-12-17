# Shortcuts for common tasks. Everything here is plain dune underneath.

.PHONY: all build test demo bench deps fmt clean

all: build test

build:
	dune build

test:
	dune test --force

# Explain the sample session and run the streaming example.
demo: build
	-dune exec fixparse -- examples/session.fix
	dune exec examples/stream_example.exe

# Throughput of each stage, built with release optimisations.
bench:
	dune exec --profile release bench/bench.exe

deps:
	opam install . --deps-only --with-test

fmt:
	dune fmt

clean:
	dune clean
