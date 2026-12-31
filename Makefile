# Tests the library, translated by gfortran with all checks and by F1. F1 comes from ffc at a fixed commit, which builds it from the seed.

# gfortran takes a module file of this folder before those of -J, also an old one
STRAY := $(wildcard *.mod *.smod)
ifneq ($(STRAY),)
$(info removed module files of other builds: $(STRAY))
$(shell rm -f $(STRAY))
endif

FFC_COMMIT := 725c6668eef6e4d236429f2271d79d82618a26e8
FFC := build/ffc-$(FFC_COMMIT)
F1 := $(FFC)/build/compiler/f1
B := build/test
.DELETE_ON_ERROR:
TESTS := gcm envelopes argon2 sorted_runs store open_store folders layers
# Two of the random numbers that found an error: a removed name came back after a recovery, a full disk with little in it stayed full
KNOWN_SEEDS := 123212011499 28110936777308999
SEEDS ?= 50
.PHONY: rescue test test-seeds test-format test-image test-rescue test-file test-s3 test-layered test-layered-disk $(TESTS:%=test-%)
test: $(TESTS:%=test-%) test-format test-image test-rescue test-file test-s3 test-layered test-layered-disk $(KNOWN_SEEDS:%=test-seed-%)

build/ffc-$(FFC_COMMIT)/bootstrap.sh:
	@mkdir -p $(@D)
	git -C $(@D) init -q
	git -C $(@D) fetch -q --depth 1 https://github.com/lazy-fortran/ffc $(FFC_COMMIT)
	git -C $(@D) -c advice.detachedHead=false checkout -q FETCH_HEAD
	touch $@
# Where fortseed lies there, and its folder with the starter and the assembler A2
build/ffc.mk: $(FFC)/bootstrap.sh Makefile
	@mkdir -p $(@D)
	sh $(FFC)/bootstrap.sh f1
	. $(abspath $(FFC))/build/compiler/places && echo "SEED := $$fortseed" > $@ && echo "CHAIN := $$chain" >> $@
include build/ffc.mk
# What a program with this library supplies: SHA-256 and copies of bytes
SUPPLIED := test/machine.f90 test/hashes.f90
# Behind the text of every program that F1 translates
RUNTIME := $(FFC)/chain/f1_runtime.a2 $(SEED)/runtime.a2

GCM := src/processor_ffi.f90 src/gcm.f90
$(B)/gcm.f90: $(SUPPLIED) $(GCM) test/checks.f90 test/gcm.f90
ENVELOPES := src/byte_numbers.f90 $(GCM) src/envelopes.f90
$(B)/argon2.f90: $(SUPPLIED) src/byte_numbers.f90 src/processor_ffi.f90 src/argon2.f90 test/checks.f90 test/argon2.f90
$(B)/envelopes.f90: $(SUPPLIED) $(ENVELOPES) test/checks.f90 test/envelopes.f90
$(B)/sorted_runs.f90: $(SUPPLIED) src/byte_numbers.f90 test/index_files_in_memory.f90 src/sorted_runs.f90 src/merges.f90 test/checks.f90 test/sorted_runs.f90
LIBRARY := $(addprefix src/,regions.f90 blocks.f90 writing.f90 packs.f90 frames.f90 index_files.f90 sorted_runs.f90 merges.f90 values.f90 marks.f90 nodes.f90 maps.f90 \
	argon2.f90 key_pages.f90 names.f90 store.f90 layers.f90 recovery.f90 cleaning.f90 folders.f90 states.f90)
$(B)/store.f90: $(SUPPLIED) $(ENVELOPES) test/disk_in_memory.f90 test/compression.f90 $(LIBRARY) test/checks.f90 test/store.f90
$(B)/folders.f90: $(SUPPLIED) $(ENVELOPES) test/disk_in_memory.f90 test/compression.f90 $(LIBRARY) test/checks.f90 test/folders.f90
$(B)/layers.f90: $(SUPPLIED) $(ENVELOPES) test/disk_in_memory.f90 test/compression.f90 $(LIBRARY) test/checks.f90 test/layers.f90
$(B)/image.f90: $(SUPPLIED) $(ENVELOPES) test/disk_in_memory.f90 fortos/no_compression.f90 $(LIBRARY) test/checks.f90 test/image.f90
# The same store without encryption
$(B)/open_store.f90: $(B)/store.f90
	sed 's/is_open = .false./is_open = .true./' $< > $@
	grep -q 'is_open = .true.' $@
$(B)/%.f90:
	@mkdir -p $(B)
	cat $^ > $@
$(B)/%.a2: $(B)/%.f90 $(F1)
	$(CHAIN)/starter $(F1) < $< > $@

# For Linux: copies the files of a damaged store to a folder
rescue: build/rescue
build/rescue: $(SUPPLIED) $(ENVELOPES) tools/file_disk.f90 fortos/no_compression.f90 $(LIBRARY) tools/rescue.f90 src/processor_none.f90 test/host.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Wextra -Werror -Wno-integer-division -Wno-unused-function -O2 -J $@-files -o $@ $^ $(SEED)/tests/bytes.f90

# With the instructions of the processor, without them, and by gfortran
$(B)/%-fast: $(B)/%.a2 src/processor_x86_64.a2 test/machine.a2 test/hashing_x86_64.a2
	cat $< $(RUNTIME) test/machine.a2 src/processor_x86_64.a2 test/hashing_x86_64.a2 | $(CHAIN)/starter $(CHAIN)/a2 > $@
$(B)/%-plain: $(B)/%.a2 src/processor_none.a2 test/machine.a2 test/hashing_none.a2
	cat $< $(RUNTIME) test/machine.a2 src/processor_none.a2 test/hashing_none.a2 | $(CHAIN)/starter $(CHAIN)/a2 > $@
$(B)/%-host: $(B)/%.f90 src/processor_none.f90 test/host.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Wextra -Werror -Wno-integer-division -O1 -g -fcheck=all -fsanitize=undefined -fno-sanitize-recover -J $@-files \
		-o $@ $^ $(SEED)/tests/bytes.f90

# One target for each way of translating, so that make -j runs them at the same time
$(TESTS:%=test-%): test-%: run-%-fast run-%-plain run-%-host
run-%-fast: $(B)/%-fast
	$(CHAIN)/starter $<
run-%-plain: $(B)/%-plain
	$(CHAIN)/starter $<
run-%-host: $(B)/%-host
	$<

# The store test with other random numbers. One run takes about 10 s and 1.2 GB of memory
$(B)/seed-%.f90: $(B)/store.f90
	sed 's/state = 88172645463325252_int64/state = $*_int64/' $< > $@
	grep -q 'state = $*_int64' $@
test-seed-%: $(B)/seed-%-fast
	@$(CHAIN)/starter $< > $(B)/seed-$*.log || { echo "fails: make test-seed-$*"; exit 1; }
test-seeds:
	$(MAKE) -k $$(for i in $$(seq $(SEEDS)); do echo test-seed-$$(od -An -N7 -tu8 /dev/urandom | tr -d ' '); done)

test-file:                             # the store in a file of Linux, as other programs get it by fpm
	bash test/file.sh

test-s3: test-file                     # after it, since both use the build folder of fpm
	fpm test pace --profile release
	rm -f build/s3-port build/s3-frozen; python3 test/s3/server.py > build/s3-port & server=$$!; trap 'kill $$server $$frozen' EXIT; \
	until [ -s build/s3-port ]; do sleep 0.1; done; python3 test/s3/frozen.py $$(cat build/s3-port) > build/s3-frozen & frozen=$$!; \
	until [ -s build/s3-frozen ]; do sleep 0.1; done; fpm test s3 --profile release -- $$(cat build/s3-port build/s3-frozen)

test-layered: test-s3                  # the store in a bucket, with a small file above it
	bash test/layered/bucket.sh

# The layered disk with simulated devices: power cuts, faults, a lost local device. Small regions, so that much happens in little time.
# Seed 161 found a block that was noted as local before its bytes were safe
LAYERED_SEEDS ?= $(shell seq 24) 161
SMALL := s/67108864_int64, block_bytes/4194304_int64, block_bytes/; s/region_blocks = 1024/region_blocks = 64/; \
	s/long_journal = 16777216_int64/long_journal = 20000_int64/; s/16777216_int64/1048576_int64/g; s/leaving_limit = 256/leaving_limit = 8/
LAYERED := $(addprefix src/system/,kept_blocks.f90 layer_table.f90 object_list.f90 layered_disk.f90 layer_upload.f90)
$(B)/layered.f90: src/byte_numbers.f90 test/layered/local_device.f90 test/layered/objects.f90 $(LAYERED) test/layered/simulate.f90
	@mkdir -p $(B)
	cat $^ | sed '$(SMALL)' > $@
$(B)/layered: $(SUPPLIED) $(B)/layered.f90 test/host.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Wextra -Wno-integer-division -Wno-function-elimination -O2 -g -fcheck=all -J $@-files -o $@ $^ \
		$(SEED)/tests/bytes.f90
test-layered-disk: $(LAYERED_SEEDS:%=layered-seed-%)
layered-seed-%: $(B)/layered
	@$< $* 4000

# The format by itself, and a store of the library read by an independent program
test-format:
	python3 test/format.py check
$(B)/image: $(B)/image-fast
	$(CHAIN)/starter $< > $@
test-image: $(B)/image
	python3 test/format.py disk $<
test-rescue: $(B)/image build/rescue
	python3 test/format.py rescue $< build/rescue
