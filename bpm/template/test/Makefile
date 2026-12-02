BIGLOO = bigloo

BPATH = -I ../src
BCFLAGS =
BWFLAGS = -wasm
BJFLAGS = -jvm

OBJECTS = test.o @PKG@.o

.SUFFIXES:
.SUFFIXES: .bgl .o .class .wasm

check:
	if [ "`grep backends ../package.sexp | awk '{print $$2}' | grep c`" != "" -a "`$(BIGLOO) -config backend-c`" = "#t" ]; then $(MAKE) c; fi
	if [ "`grep backends ../package.sexp | grep jvm`" != "" -a "`$(BIGLOO) -config backend-jvm`" = "#t" ]; then $(MAKE) jvm; fi
	if [ "`grep backends ../package.sexp | grep wasm`" != "" -a "`$(BIGLOO) -config backend-wasm`" = "#t" ]; then $(MAKE) wasm; fi
	  
c: check_c
jvm: check_jvm
wasm: check_wasm

test_c: $(OBJECTS)
	$(BIGLOO) $(BPATH) $(BCFLAGS) $+ -o $@
check_c: test_c
	./test_c

test_jvm: $(OBJECTS:%.o=%.class)
	$(BIGLOO) $(BPATH) $(BJFLAGS) $+ -o $@
check_jvm: test_jvm
	./test_jvm

test_wasm: $(OBJECTS:%.o=%.wat)
	$(BIGLOO) $(BPATH) $(BWFLAGS) $+ -o $@
check_wasm: test_wasm
	./test_wasm

clean:
	rm -f *.o *.class *.wat *.wasm 2> /dev/null
	rm -f test_c test_jvm test_wasm

%.o: ../src/%.bgl
	$(BIGLOO) $(BFLAGS) -c $(BCFLAGS) $< -o $@

%.class: ../src/%.bgl
	$(BIGLOO) -c $(BJFLAGS) $< -o $@

%.wat: ../src/%.bgl
	$(BIGLOO) -c $(BWFLAGS) $< -o $@

%.o: %.bgl
	$(BIGLOO) -c $(BCFLAGS) $< -o $@

%.class: %.bgl
	$(BIGLOO) -c $(BJFLAGS) $< -o $@

%.wat: %.bgl
	$(BIGLOO) -c $(BWFLAGS) $< -o $@

