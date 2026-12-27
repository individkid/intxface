.SECONDARY:
.SUFFIXES:
.DELETE_ON_ERROR:

UNAME = $(shell uname)
all: facer.log typra.log typer.log filer.log vulkan.log vulkanAsan.log planra.log planer.log spacra.log spacer.log sharer.log hole line

ifeq ($(UNAME),Linux)
LIBRARIES = -llua -lportaudio -lglfw -lvulkan
CXX = g++
CC = gcc
GHC = ghc
RS = rustc
SWC = oops
GC = glslc
endif
ifeq ($(UNAME),Darwin)
LIBRARIES = -llua -lportaudio
# -ldl -lpthread -lX11 -lXrandr
CXX = clang++
CC = clang
GHC = ghc
RS = rustc
SWC = swiftc
GC = xcrun
endif
INCLUDEPATH = -I/usr/local/include -I/usr/include/stb
LIBRARYPATH = -L/usr/local/lib

# lua depend.lua
include depend.mk

facer.log:
	./facerC > facer.log
	./facerHs >> facer.log
	./facerLua >> facer.log
typra.log:
	./typraLua > typra.log
typer.log:
	./typerC > typer.log
filer.log:
	rm -f *.--; rm -f .*.--; rm -f ..*.--; rm -f ...*.--
	./filerLua > filer.log
planra.log:
	/bin/sh -e ./planra.sh > planra.log
vulkan.log:
	./vulkanCpp > vulkan.log
vulkanAsan.log:
	LSAN_OPTIONS=suppressions=vulkan.asan:print_suppressions=0 ./vulkanAsanCpp > vulkanAsan.log
planer.log:
	/bin/sh -e ./planer.sh > planer.log
spacra.log:
	./spacraHs > spacra.log
spacer.log:
	./spacerLua > spacer.log
sharer.log:
	/bin/sh -e ./sharer.sh > sharer.log

%: %C
	ln -f $< $@
%: %Cpp
	ln -f $< $@
%: %Hs
	ln -f $< $@
%: %Rs
	ln -f $< $@
%: %Lua
	ln -f $< $@
%: %Sw
	ln -f $< $@

%C: %C.o
	$(CXX) -fmax-errors=5 -g -o $@ $(filter %C.o %Cpp.o,$^) ${LIBRARIES} ${LIBRARYPATH}
%AsanC: %AsanC.o
	$(CXX) -fmax-errors=5 -lasan -g -o $@ $(filter %C.o %Cpp.o,$^) ${LIBRARIES} ${LIBRARYPATH}
%Cpp: %Cpp.o
	$(CXX) -fmax-errors=5 -g -o $@ $(filter %C.o %Cpp.o,$^) -std=c++17 -O2 ${LIBRARIES} ${LIBRARYPATH}
%AsanCpp: %AsanCpp.o
	$(CXX) -fmax-errors=5 -lasan -g -o $@ $(filter %C.o %Cpp.o,$^) -std=c++17 -O2 ${LIBRARIES} ${LIBRARYPATH}
%Hs: %.hs
	$(GHC) -o $@ $(filter %.hs %C.o %Cpp.o,$^) -v0 ${LIBRARIES} ${LIBRARYPATH}
	touch $@
%Rs: %.rs
	$(RS) -o $@ $(filter %.rs %C.o %Cpp.o,$^)
%Lua: %.lua
	echo '#!/usr/bin/env lua' > $@ ; echo 'dofile "'$<'"' >> $@ ; chmod +x $@
%Sw: %Sw.o
	$(SWC) -o $@ $< $(filter %C.o %.so %Cpp.o,$^) -lc++ ${LIBRARIES} ${LIBRARYPATH}

ifeq ($(UNAME),Linux)
%.so: %C.o
	$(CXX) -fmax-errors=5 -g -o $@ -shared $(filter %C.o %Cpp.o,$^)
endif
ifeq ($(UNAME),Darwin)
%.so: %C.o
	$(CXX) -fmax-errors=5 -g -o $@ -shared $(filter %C.o %Cpp.o,$^) ${LIBRARIES} ${LIBRARYPATH}
endif

%C.o: %.c
	$(CC) -fmax-errors=5 -g -o $@ -fPIC -D_GNU_SOURCE -c $< ${INCLUDEPATH}
%AsanC.o: %.c
	$(CC) -fmax-errors=5 -g -fsanitize=address -fno-omit-frame-pointer -o $@ -fPIC -D_GNU_SOURCE -c $< ${INCLUDEPATH}
ifeq ($(UNAME),Linux)
%Cpp.o: %.cpp
	$(CXX) -fmax-errors=5 -g -o $@ -c -fPIC $< ${INCLUDEPATH}
%AsanCpp.o: %.cpp
	$(CXX) -fmax-errors=5 -g -fsanitize=address -fno-omit-frame-pointer -o $@ -c -fPIC $< ${INCLUDEPATH}
endif
ifeq ($(UNAME),Darwin)
%Cpp.o: %.cpp
	$(CXX) -fmax-errors=5 -g -o $@ -c -fPIC $< -std=c++11 ${INCLUDEPATH}
%Sw.o: %.sw
	cat $(filter-out $<, $(filter %.sw,$^)) $< | $(SWC) -o $@ -I . -c -
endif

ifeq ($(UNAME),Darwin)
%.metallib: %G.o
	$(GC) -sdk macosx metallib -o $@ $<
%G.o: %.metal
	$(GC) -sdk macosx metal -O2 -std=macos-metal2.2 -o $@ -c $<
%.metal: %.g
	cp $< $@
endif
ifeq ($(UNAME),Linux)
vertex%G:
	$(GC) -fshader-stage=vert -Dvertex$*=main $< -o $@
fragment%G:
	$(GC) -fshader-stage=frag -Dfragment$*=main $< -o $@
endif

%.h: %.gen
	lua `echo $* | sed -e 's/.*\.\(.*\)/\1/'`.gen $@
%.c: %.gen
	lua `echo $* | sed -e 's/.*\.\(.*\)/\1/'`.gen $@
%.cpp: %.gen
	lua `echo $* | sed -e 's/.*\.\(.*\)/\1/'`.gen $@
%.hs: %.gen
	lua `echo $* | sed -e 's/.*\.\(.*\)/\1/'`.gen $@
%.lua: %.gen
	lua `echo $* | sed -e 's/.*\.\(.*\)/\1/'`.gen $@

.PHONY:
clean:
	rm -rf subdir.* stderr.* stdout.*
	rm -f *type.h *type.c *type.hs *type.lua *type.sw
	rm -f *typer.h *typer.c *typer.hs *typer.lua *typer.sw
	rm -f typra facer typer filer planra spacra flatten
	rm -f hole file line metal space share pipe page
	rm -f *C *M *Cpp *Hs *Rs *Lua *Sw *G
	rm -f core.* run out *.err *.out *.log *.tmp *.cp *.ls *.rm
	rm -f *.--; rm -f .*.--; rm -f ..*.--; rm -f ...*.--
	rm -f *.o *.so *.hi *_stub.h
	rm -f *.metal *.metallib *.vsv *.fsv

