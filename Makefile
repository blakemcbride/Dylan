# Copyright 2026 Blake McBride.  See LICENSE.
#
# make            build bin/dylan, the Common Lisp implementation, which
#                 starts in the read-eval-print loop: the executable
#                 bin/dylan-image and the script bin/dylan that starts it
# make clean      remove it and the compiled Lisp files
# make bench      compare interpreted Dylan, compiled Dylan and C on the
#                 benchmarks (BENCH_SCALE=10 by default; make bench
#                 BENCH_SCALE=1 is quicker)
# make distclean  remove everything built: also the compiler's fasls, the C
#                 runtime, the benchmarks' builds and the manual's LaTeX
#                 files (not its PDF, which is kept in the repository)
#                 (realclean is the same)

# The build writes both bin/dylan and bin/dylan-image; either one missing
# or older than the sources builds both.  bin/dylan, written first, is
# then touched, so that it is not older than the image.
bin/dylan: bin/dylan-image
	test -f $@ || sbcl --script src/build-dylan.lisp
	touch $@

bin/dylan-image: src/*.lisp $(wildcard VERSION)
	sbcl --script src/build-dylan.lisp

BENCH_SCALE ?= 10

bench:
	BENCH_SCALE=$(BENCH_SCALE) sbcl --script bench/compare.lisp

clean:
	rm -rf bin/dylan bin/dylan-image bin/dylan.exe src/fasl

distclean realclean: clean
	rm -rf compiler/fasl runtime/build bench/build
	$(MAKE) -C manual/UserManual clean

.PHONY: bench clean distclean realclean
