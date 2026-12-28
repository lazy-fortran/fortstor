# Tests the library, translated by gfortran with all checks and by F1. F1, the assembler and the hashes come from FortOS at a fixed commit.
FORTOS_COMMIT := aeebd4d9332d7ff9e2be20a38ee1d906702ffe8b
FORTOS := build/fortos-$(FORTOS_COMMIT)
CHAIN := $(FORTOS)/build/x86_64
B := build/test
.DELETE_ON_ERROR:
TESTS := gcm envelopes argon2 store
.PHONY: rescue test test-format test-image test-rescue $(TESTS:%=test-%)
test: $(TESTS:%=test-%) test-format test-image test-rescue

$(FORTOS)/Makefile:
	@mkdir -p $(@D)
	git -C $(@D) init -q
	git -C $(@D) fetch -q --depth 1 https://github.com/lazy-fortran/fortos $(FORTOS_COMMIT)
	git -C $(@D) -c advice.detachedHead=false checkout -q FETCH_HEAD
$(CHAIN)/f1: | $(FORTOS)/Makefile
	+$(MAKE) -C $(FORTOS) build/x86_64/f1
FROM_FORTOS := $(addprefix $(FORTOS)/,kernel/machine_ffi.f90 kernel/hashes.f90)
$(FROM_FORTOS): | $(FORTOS)/Makefile
# Behind the text of every program that F1 translates
RUNTIME = $(wildcard $(FORTOS)/build/ffc-*/chain/f1_runtime.a2 $(FORTOS)/build/fortseed-*/runtime.a2)

GCM := src/processor_ffi.f90 src/gcm.f90
$(B)/gcm.f90: $(FROM_FORTOS) $(GCM) test/checks.f90 test/gcm.f90
MACHINE := $(FORTOS)/linux/linux_machine.a2 $(FORTOS)/network/network_machine.a2
ENVELOPES := src/byte_numbers.f90 $(GCM) src/envelopes.f90
$(B)/argon2.f90: $(FROM_FORTOS) src/byte_numbers.f90 src/processor_ffi.f90 src/argon2.f90 test/checks.f90 test/argon2.f90
$(B)/envelopes.f90: $(FROM_FORTOS) $(ENVELOPES) test/checks.f90 test/envelopes.f90
LIBRARY := $(addprefix src/,regions.f90 packs.f90 values.f90 maps.f90 argon2.f90 key_pages.f90 store.f90 cleaning.f90)
$(B)/store.f90: $(FROM_FORTOS) $(ENVELOPES) test/disk_in_memory.f90 $(LIBRARY) test/checks.f90 test/store.f90
$(B)/image.f90: $(FROM_FORTOS) $(ENVELOPES) test/disk_in_memory.f90 $(LIBRARY) test/checks.f90 test/image.f90
$(B)/%.f90:
	@mkdir -p $(B)
	cat $^ > $@
$(B)/%.a2: $(B)/%.f90 $(CHAIN)/f1
	$(CHAIN)/starter $(CHAIN)/f1 < $< > $@

# For Linux: copies the files of a damaged store to a folder
rescue: build/rescue
build/rescue: $(FROM_FORTOS) $(ENVELOPES) tools/file_disk.f90 $(LIBRARY) tools/rescue.f90 src/processor_none.f90 test/host.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Wextra -Werror -Wno-integer-division -Wno-unused-function -O2 -J $@-files -o $@ $^ $(FORTOS)/tests/host/hashing.f90 $(FORTOS)/tests/host/bytes.f90

# With the instructions of the processor, without them, and by gfortran
$(B)/%-fast: $(B)/%.a2 src/processor_x86_64.a2
	cat $< $(RUNTIME) $(MACHINE) src/processor_x86_64.a2 $(FORTOS)/kernel/hardware/x86_64/hashing.a2 | $(CHAIN)/starter $(CHAIN)/a2 > $@
$(B)/%-plain: $(B)/%.a2 src/processor_none.a2
	cat $< $(RUNTIME) $(MACHINE) src/processor_none.a2 $(FORTOS)/kernel/hardware/riscv64/hashing.a2 | $(CHAIN)/starter $(CHAIN)/a2 > $@
$(B)/%-host: $(B)/%.f90 src/processor_none.f90 test/host.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Wextra -Werror -Wno-integer-division -O1 -g -fcheck=all -fsanitize=undefined -fno-sanitize-recover -J $@-files \
		-o $@ $^ $(FORTOS)/tests/host/hashing.f90 $(FORTOS)/tests/host/bytes.f90

$(TESTS:%=test-%): test-%: $(B)/%-fast $(B)/%-plain $(B)/%-host
	$(CHAIN)/starter $(B)/$*-fast
	$(CHAIN)/starter $(B)/$*-plain
	$(B)/$*-host

# The format by itself, and a store of the library read by an independent program
test-format:
	python3 test/format.py check
$(B)/image: $(B)/image-fast
	$(CHAIN)/starter $< > $@
test-image: $(B)/image
	python3 test/format.py disk $<
test-rescue: $(B)/image build/rescue
	python3 test/format.py rescue $< build/rescue
