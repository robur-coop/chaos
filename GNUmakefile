_mfetch:
	@echo " INFER"
	unic infer -r . -x _build -x vendors \
		--prefer digestif.c --prefer checkseum.c \
                --prefer mirage-ptime.solo5 \
		-o _mfetch

vendors: _mfetch
	@echo " FETCH"
	mfetch -q

chaos.hvt.target: | vendors
	@echo " BUILD bin/unikernel.exe"
	@dune build --root . --profile=release ./bin/unikernel.exe
	@echo " DESCR bin/unikernel.exe"
	@$(shell dune describe location \
		--context solo5 --no-print-directory --root . --display=quiet \
		./bin/unikernel.exe 1> $@ 2>&1)

chaos.hvt: chaos.hvt.target
	@echo " COPY chaos.hvt"
	@cp $(file < chaos.hvt.target) $@
	@chmod +w $@
	@echo " STRIP chaos.hvt"
	@strip $@

chaos.hvt.debug: chaos.hvt.target
	@echo " COPY chaos.hvt"
	@cp $(file < chaos.hvt.target) $@

mchaos.install: chaos.hvt chaos.hvt.debug
	@echo " GEN mchaos.install"
	@ocaml install.ml > $@

all: mchaos.install | vendors

.PHONY: clean
clean:
	if [ -d vendors ] ; then rm -fr vendors ; fi
	rm -f chaos.hvt.target
	rm -f chaos.hvt
	rm -f chaos.hvt.debug
	rm -f mchaos.install

install: mchaos.intall
	@echo " INSTALL mchaos"
	opam-installer mchaos.install
