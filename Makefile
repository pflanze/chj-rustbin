all:
	cargo build --release

# Build without involving rustup, using Debian's packages (`apt install rustc
# cargo rust-src musl-dev musl-tools`).
all-musl:
	RUSTC_BOOTSTRAP=1 \
	CARGO_TARGET_X86_64_UNKNOWN_LINUX_MUSL_LINKER=musl-gcc \
	RUSTFLAGS="-C link-self-contained=no -L native=$$HOME/opt/libunwind-musl/lib -C link-arg=-lunwind -C link-arg=-lc" \
	cargo -Z build-std=std \
	      build --release --target x86_64-unknown-linux-musl

test_intersection: target/release/intersection
	test/intersection-run

test_priorities: target/release/priorities
	test/priorities-run

test_bag: target/release/test-bag
	target/release/test-bag --random-len 50000000 --slice-len 500000

# This test allocates a somewhat high amount of memory (~2 GB) and
# takes around 1s of real time (2s CPU time).
test_write-all-vectored: target/release/test-write-all-vectored
	test/write-all-vectored

test-cargo:
	cargo test --release
	git status > /dev/null || true

test-fast: test-cargo test_intersection test_priorities

test-only-expensive: test_bag test_write-all-vectored


test: test-fast

test-all: test-fast test-only-expensive


test-everything: test-all miri-all


miri-all: miri-test miri-bag miri-shared-regions miri-lst-segmented miri-lst

miri-test:
	RUST_LOG=trace MIRIFLAGS='-Zmiri-ignore-leaks -Zmiri-tree-borrows -Zmiri-disable-isolation' \
	   cargo +nightly miri test

miri-shared-regions:
	RUST_LOG=trace MIRIFLAGS='-Zmiri-tree-borrows -Zmiri-disable-isolation' \
	   cargo +nightly miri run --bin test-shared-regions

miri-bag:
	RUST_LOG=trace MIRIFLAGS='-Zmiri-tree-borrows -Zmiri-disable-isolation' \
	   cargo +nightly miri run --bin test-bag -- --random-len 500000 --slice-len 5000

# -Zmiri-ignore-leaks only because of threads that are not joined
# (perhaps the rayon thread pools?). Requires a dir ~/.mozilla with
# some stuff in it (something like ~2600 entries).
miri-lst:
	RUST_LOG=trace MIRIFLAGS='-Zmiri-ignore-leaks -Zmiri-tree-borrows -Zmiri-disable-isolation' \
           cargo +nightly miri run --bin lst -- -rt --find ~/.mozilla tail 10 --dev-old-path

miri-lst-segmented:
	RUST_LOG=trace MIRIFLAGS='-Zmiri-ignore-leaks -Zmiri-tree-borrows -Zmiri-disable-isolation' \
           cargo +nightly miri run --bin lst -- -rt --find ~/.mozilla tail 10

target/release/%: src/bin/%.rs src/*.rs src/io/*.rs src/parse/*.rs src/text/*.rs src/time/*.rs src/util/*.rs
	cargo build --release
	touch $@
# ^ touch because cargo won't update binaries if they don't depend on
# a src/*.rs file; and then running make as root again runs cargo
# again, which is rebuilding everything.

target/x86_64-unknown-linux-musl/release/%: src/bin/%.rs src/*.rs src/io/*.rs src/parse/*.rs src/text/*.rs src/time/*.rs src/util/*.rs
	make all-musl
	touch $@

/usr/local/bin/lastitem: target/$(TARGET)/release/lastitem
	install target/$(TARGET)/release/lastitem /usr/local/bin/lastitem
	rm -f /usr/local/bin/lastfile && ln -s -r /usr/local/bin/lastitem /usr/local/bin/lastfile
	rm -f /usr/local/bin/lastdir && ln -s -r /usr/local/bin/lastitem /usr/local/bin/lastdir

/usr/local/bin/e: target/$(TARGET)/release/e
	install target/$(TARGET)/release/e /usr/local/bin/e
	rm -f /usr/local/bin/ew && ln -s -r /usr/local/bin/e /usr/local/bin/ew
	rm -f /usr/local/bin/eg && ln -s -r /usr/local/bin/e /usr/local/bin/eg
	rm -f /usr/local/bin/g && ln -s -r /usr/local/bin/e /usr/local/bin/g
	rm -f /usr/local/bin/v && ln -s -r /usr/local/bin/e /usr/local/bin/v
	rm -f /usr/local/bin/vg && ln -s -r /usr/local/bin/e /usr/local/bin/vg
	rm -f /usr/local/bin/f && ln -s -r /usr/local/bin/e /usr/local/bin/f
	rm -f /usr/local/bin/fw && ln -s -r /usr/local/bin/e /usr/local/bin/fw

/usr/local/bin/%: target/$(TARGET)/release/%
	install $< $@


# NOTE: `install` does not have a dependency on `all` to avoid root re-running
# `cargo` (from scratch again) for no reason; this setup is meant to first run
# `make` as non-root user, then `make install` as root.

install: /usr/local/bin/lastitem
install: /usr/local/bin/symlinks-index
install: /usr/local/bin/e
install: /usr/local/bin/intersection
install: /usr/local/bin/priorities
install: /usr/local/bin/duu
install: /usr/local/bin/lst
install: /usr/local/bin/onthemove
install: /usr/local/bin/debian-version
install: /usr/local/bin/kernel-upgrade
install: /usr/local/bin/eogfiles
install: /usr/local/bin/linux-config-diff
install: /usr/local/bin/gen-calendar
install: /usr/local/bin/closest-path

install-musl:
	TARGET=x86_64-unknown-linux-musl make install

.PHONY: test test_intersection
