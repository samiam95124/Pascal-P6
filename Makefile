################################################################################
#
# Makefile for Pascal-P6
#
# Makes the C-built components: the runtime support libraries, the C
# interpreter (cmach and its flavors) and the test tools. The Pascal-built
# tools (pcom, pgen, pint, pmach, ...) are built with pc; the hostinstall
# target snapshots them, along with everything this makefile builds, into the
# hosts tree.
#
# This is the single makefile for all hosts. It determines the host it is
# running on, the architecture and the bit length, and places each product it
# builds into the matching directory of the hosts tree:
#
#     hosts/<host>/<arch>/<bits>/bin
#     hosts/<host>/<arch>/<bits>/lib
#
# where <host> is linux, bsd, windows or mac, <arch> is x86, arm or riscv,
# and <bits> is bit32 or bit64. Products for the running host are also copied
# to the top of tree bin and libs directories, so it is not necessary to state
# the characteristics of the host. Cross compiled products (the win64 and
# arm64 runtime libraries when built on another host) are placed in the
# directory of the host they run on.
#
# Note the convention used here is that .asm files are assembly files that were
# manually generated and not to be erased, and .s files are assembly files that
# were generated and can be erased.
#
# The C compiler for the running host's products (psystem, main, the Ami
# libraries and the interpreters) is clang, the compiler the LLVM target
# already needs. COMPILER selects gcc instead:
#
#     make COMPILER=gcc
#
# It can also be set in the environment, which is how to select it for a
# whole bin/build, since that runs make more than once: COMPILER=gcc build.
# A host with no clang on its path builds with gcc without being told
# (configure asks for clang, since pc's default mode needs it). The cross
# toolchains (win64, arm64) are not affected.
#
################################################################################

#
# Determine the running host, architecture and bit length. If the OS
# environment variable is set we are on Windows; otherwise uname names a Unix
# variant. uname -m gives the architecture and implies the bit length.
#
ifeq ($(OS),Windows_NT)
    OSTYPE=Windows_NT
    HOST=windows
else
    OSTYPE=$(shell uname)
    ifeq ($(OSTYPE),Linux)
        HOST=linux
    else ifeq ($(OSTYPE),Darwin)
        HOST=mac
    else ifneq ($(findstring BSD,$(OSTYPE)),)
        HOST=bsd
    else
        HOST=linux
    endif
endif

MACHINE=$(shell uname -m)
ifneq ($(filter x86_64 amd64,$(MACHINE)),)
    ARCH=x86
    BITS=bit64
else ifneq ($(filter i386 i486 i586 i686,$(MACHINE)),)
    ARCH=x86
    BITS=bit32
else ifneq ($(filter aarch64 arm64,$(MACHINE)),)
    ARCH=arm
    BITS=bit64
else ifneq ($(findstring armv,$(MACHINE)),)
    ARCH=arm
    BITS=bit32
else ifeq ($(MACHINE),riscv64)
    ARCH=riscv
    BITS=bit64
else ifeq ($(MACHINE),riscv32)
    ARCH=riscv
    BITS=bit32
else
    ARCH=x86
    BITS=bit64
endif

#
# The hosts tree directory for the running host, and the fixed directories
# for the cross compiled runtimes: the win64 runtime runs on windows/x86 and
# the arm64 runtime on linux/arm, wherever they are built.
#
# On glibc hosts (linux) the cell forks into one leaf per minimum glibc
# requirement, glibc<major>.<minor>, because glibc is only backward
# compatible: a product built against an older glibc runs on every newer
# one and on no older one. The leaf a build belongs in is read from the
# products themselves by tools/hostleaf.sh (the newest glibc symbol version
# any of them references), at hostinstall time, once they exist; configure
# restores from the newest leaf not above the running glibc. Other hosts
# use the cell flat. HOSTLEAF is deliberately recursively expanded so it
# is evaluated when hostinstall runs, not when this file is read.
#
HOSTLEAF=$(shell tools/hostleaf.sh $(addprefix bin/,$(HOSTBINS)))
HOSTCELL=hosts/$(HOST)/$(ARCH)/$(BITS)$(if $(HOSTLEAF),/$(HOSTLEAF))
WINCELL=hosts/windows/x86/bit64
ARMCELL=hosts/linux/arm/bit64

#
# The default build target for each host.
#
ifeq ($(HOST),windows)
    HOSTTARGET=win64
else ifeq ($(HOST),mac)
    HOSTTARGET=mac
else
    HOSTTARGET=all
endif

#
# The host C compiler: clang, or gcc with COMPILER=gcc or where there is no
# clang. The two take the same flags; -static-libgcc and -static-libstdc++
# only mean anything to a link, and clang (unlike gcc) warns of them on each
# compile, which -Qunused-arguments silences.
#
COMPILER?=$(if $(shell command -v clang 2>/dev/null),clang,gcc)
ifeq ($(COMPILER),gcc)
CC=gcc
CFLAGS=-static-libgcc -static-libstdc++ -g3 -DWRDSIZ64
else ifeq ($(COMPILER),clang)
CC=clang
CFLAGS=-static-libgcc -static-libstdc++ -g3 -DWRDSIZ64 -Qunused-arguments
else
$(error COMPILER must be gcc or clang, not "$(COMPILER)")
endif
# The Mac's compiler (clang under either name) has no static compiler
# libraries to ask for, and refuses the options.
ifeq ($(HOST),mac)
CFLAGS=-g3 -DWRDSIZ64
endif

#
# Windows x64 toolchain. On a Windows host the native compiler is used, the
# one COMPILER selects (clang, or gcc), as for any other host's own products;
# on any other host the mingw-w64 cross toolchain is used (Ubuntu package
# gcc-mingw-w64-x86-64). The products run on Windows, or under Wine.
#
ifeq ($(OSTYPE),Windows_NT)
WINCC=$(CC)
WINAR=ar
else
WINCC=x86_64-w64-mingw32-gcc
WINAR=x86_64-w64-mingw32-ar
endif
# __USE_MINGW_ANSI_STDIO selects mingw's own C99 compliant printf family
# over the Microsoft C runtime's (2 digit float exponents like glibc, so
# real number output matches the linux build). clang warns of -static on
# each compile, which -Qunused-arguments silences. -fno-addrsig keeps clang
# from adding its address significance section (.llvm_addrsig) to each
# object: the GNU linker does not know it, and after a partial link (-r)
# carries it into the executable as a section at an address the Windows
# loader rejects, so that the program does not start.
WINCFLAGS=-static -g3 -DWRDSIZ64 -D__USE_MINGW_ANSI_STDIO=1
ifeq ($(WINCC),clang)
WINCFLAGS+=-Qunused-arguments -fno-addrsig
endif

#
# arm64 (aarch64 linux) toolchain. On an arm64 host the native gcc is used;
# on any other host the aarch64 cross toolchain is used (Ubuntu package
# gcc-aarch64-linux-gnu). The products run on arm64 linux, or under
# qemu-aarch64 emulation.
#
ifeq ($(shell uname -m),aarch64)
ARMCC=gcc
ARMAR=ar
else
ARMCC=aarch64-linux-gnu-gcc
ARMAR=aarch64-linux-gnu-ar
endif
ARMCFLAGS=-static-libgcc -static-libstdc++ -g3 -DWRDSIZ64

SOURCE=$(PASCALP6)/source
BUILD=$(PASCALP6)/build
LIBS=$(PASCALP6)/libs
AMI=$(PASCALP6)/amitk/linux
AMIWIN=$(PASCALP6)/amitk/windows
AMIINC=$(PASCALP6)/amitk/include
AMILIBC=$(PASCALP6)/amitk/libc
# The amitk (Petit-Ami) submodule carries the C sources for the I/O model
# bindings. Release source archives do not include submodules, so the standard
# build must work without it: the built products (the libs archives, the
# widget object and the bypass stdio object) are committed to this repo, and
# when the amitk sources are absent the rules that compile them are disabled
# and the committed products are used as they are.
AMITK=$(wildcard $(AMI)/services.c)
CPPFLAGS=-P -nostdinc -traditional-cpp
CPPFLAGS64LE=-DWRDSIZ64 -DLENDIAN -DPASCALINE -DNOPRDPRR -DNOHEADER
CPPFLAGS16LE=-DWRDSIZ16 -DLENDIAN -DPASCALINE -DNOPRDPRR -DNOHEADER
CPPFLAGS64BE=-DWRDSIZ64 -DBENDIAN -DPASCALINE -DNOPRDPRR -DNOHEADER
CPPFLAGS16BE=-DWRDSIZ16 -DBENDIAN -DPASCALINE -DNOPRDPRR -DNOHEADER
EXTERNAL=libs

#
# I/O bypass mode.
#
# When STDIO_BYPASS is true (the normal mode), psystem is built to route its
# stdio through the Ami stdio implementation (amitk/libc/stdio.c,
# compiled with -DSTDIO_BYPASS). Because psystem is the single I/O point for all
# Pascaline programs, this makes every write/read pass through the Ami I/O
# override layer (ovr_*/vt_*), so the terminal, graphics and other Ami
# models can hook the program's console I/O. With no model installed the
# override defaults to the real system I/O, so non-model programs are unaffected.
#
# When false, psystem uses the system stdio directly and I/O hooks do not work.
# Both modes are expected to function identically except for I/O hooking.
#
STDIO_BYPASS=true

ifeq ($(STDIO_BYPASS),true)
# Ami's stdio.h does not export the fseek origin constants (its own stdio.c
# gets them from a system header); supply the standard values for psystem.
PSYSTEM_BYPASS=-DSTDIO_BYPASS -I$(AMILIBC) -I$(AMIINC) \
	-DSEEK_SET=0 -DSEEK_CUR=1 -DSEEK_END=2
PSYSTEM_STDIO=$(BUILD)/pgen/psystem_stdio.o
else
PSYSTEM_BYPASS=
PSYSTEM_STDIO=
endif

# The win64 psystem is built against the Ami stdio (amitk/libc/stdio.c), the
# same as native, so its I/O override vectors (ovr_*) are available to the
# terminal/graphics/sound/network models the interpreters host -- the role the
# bypass stdio object plays natively. Windows does NOT set STDIO_BYPASS: the
# Ami stdio is linked in to override the C runtime stdio calls directly (there
# is no libXau-style glibc backdoor to protect against), so psystem.c and the
# stdio object are compiled against Ami's stdio.h without -DSTDIO_BYPASS.
WIN_STDIO_INC=-I$(AMILIBC) -I$(AMIINC) -DSEEK_SET=0 -DSEEK_CUR=1 -DSEEK_END=2
WIN_PSYSTEM_STDIO=$(BUILD)/win64/psystem_stdio.o

#
# The default build is for the current host. all is the standard native
# build; win64 builds the Windows x64 runtime components (cross compiled via
# mingw-w64 on non-Windows hosts) and arm64 the aarch64 linux runtime
# components (cross compiled via the aarch64 toolchain on other hosts). mac
# builds the runtime components of a Mac host, on that host.
#
default: $(HOSTTARGET)

linux64: all

win64: $(LIBS)/win64/psystem.a $(LIBS)/win64/main.o \
	$(WINCELL)/libs/llvm/psystem.a $(LIBS)/win64/services.a \
	$(LIBS)/win64/terminal.a $(LIBS)/win64/windowc.a $(LIBS)/win64/graphics.a \
	source/graph/win64/graphics.a $(LIBS)/win64/gnome_widgets.o \
	$(LIBS)/win64/tests/tcapture.a $(LIBS)/win64/tests/tevent.a \
	$(LIBS)/win64/tests/gcapture.a $(LIBS)/win64/tests/gevent.a \
	$(LIBS)/win64/sound.a $(LIBS)/win64/network.a \
	$(BUILD)/win64/cmach_stdio.o $(BUILD)/win64/cmach_package.o \
	$(BUILD)/win64/cmach_package_min.o \
	$(WINCELL)/bin/cmach.exe

arm64: $(LIBS)/arm64/psystem.a $(LIBS)/arm64/main.o $(LIBS)/arm64/services.a

#
# The Mac host (Apple arm64). The one way to an executable there is the LLVM
# target, so the runtime is the C one that target uses on every machine:
# psystem with the C shim (psystem_mods, psystem_goto, psystem_exc,
# psystem_jmp) and the C program entry. services is the Ami one, which the
# Mac shares with linux (amitk builds its macosx/services.o from
# linux/services.c too), behind the arm64 wrappers. The LLVM target calls a
# library wrapper under the convention of the machine as it is (see the
# arm64_mac option of the LLVM code generator), so the wrappers are the name
# translations of services_wrapper_arm64.asm; a Mach-O object names a C
# symbol with a leading underscore, which is put on the names here.
#
# The products are built in libs/mac and copied to where pc looks for them
# on a host of its own, libs and libs/llvm (bin/pc.ins), from which
# hostinstall takes them to the hosts tree.
#
# psystem runs on the Ami stdio (STDIO_BYPASS above), as on linux, and so
# does services, which is handed its files.
#
# The other libraries have only x86 wrapper files, which are name translations
# too (a jump each), so MACWRAP makes the arm64 Mach-O file from one: the jump
# becomes a branch, the names take the underscore, and the Windows only
# argument shuffles of sound are dropped.
#
# Sound is the Mac model of Ami (CoreMIDI and AudioToolbox); network is the
# linux one, which the Mac shares, against the OpenSSL of Homebrew.
#
MACSERVCPP=$(SERVCPP)
MACCFLAGS=-O2 -g3
MACSNDNETCPP=$(CPPFLAGS64LE) -I$(AMIINC) -I$(LIBS)/source
MACSSL=$(shell brew --prefix openssl@3 2>/dev/null)
MACWRAP=sed -E -e '/^\.ifdef WINDOWS/,/^\.endif/d' \
	-e 's/^([[:space:]]*\.globa?l[[:space:]]+)/\1_/' \
	-e 's/^([A-Za-z_][^[:space:]]*:)/_\1/' \
	-e 's/^([[:space:]]+)jmp([[:space:]]+)([A-Za-z_][^[:space:]]*).*$$/\1b\2_\3/' \
	-e 's/^([[:space:]]+)jmp([[:space:]]+)([0-9][^[:space:]]*).*$$/\1b\2\3/'

mac: $(LIBS)/mac/psystem.a $(LIBS)/mac/psystem_chk.a $(LIBS)/mac/main.o \
	$(LIBS)/mac/services.a \
	$(LIBS)/mac/sound.a $(LIBS)/mac/network.a $(LIBS)/mac/terminal.a \
	$(LIBS)/mac/windowc.a $(LIBS)/mac/graphics.a \
	$(LIBS)/mac/gnome_widgets.o $(LIBS)/mac/tests.done \
	bin/cmach bin/spew \
	$(BUILD)/cmach/cmach_package.o $(BUILD)/cmach/cmach_package_min.o
	mkdir -p $(LIBS)/llvm
	cp $(LIBS)/mac/psystem.a $(LIBS)/mac/services.a $(LIBS)
	cp $(LIBS)/mac/psystem_chk.a $(LIBS)
	cp $(LIBS)/mac/sound.a $(LIBS)/mac/network.a $(LIBS)
	cp $(LIBS)/mac/terminal.a $(LIBS)/mac/windowc.a $(LIBS)
	cp $(LIBS)/mac/graphics.a $(LIBS)/mac/gnome_widgets.o $(LIBS)
	mkdir -p $(PASCALP6)/source/graph
	cp $(LIBS)/mac/graphics_blonde.a $(PASCALP6)/source/graph/graphics.a
	cp $(LIBS)/mac/main.o $(LIBS)
	cp $(LIBS)/mac/main.o $(LIBS)/llvm

$(LIBS)/mac/psystem.a: $(SOURCE)/pgen/psystem.c \
	$(SOURCE)/pgen/psystem_mods.c $(SOURCE)/pgen/psystem_goto.c \
	$(SOURCE)/pgen/psystem_exc.c $(SOURCE)/pgen/psystem_exc.h \
	$(SOURCE)/pgen/psystem_jmp.c $(AMILIBC)/stdio.c
	@echo
	@echo "Building psystem for the mac..."
	@echo
	mkdir -p $(BUILD)/mac $(LIBS)/mac
	$(CC) $(MACCFLAGS) $(CPPFLAGS64LE) $(PSYSTEM_BYPASS) -I$(SOURCE)/pgen \
		-o $(BUILD)/mac/psystem.o -c $(SOURCE)/pgen/psystem.c
	for f in psystem_mods psystem_goto psystem_exc psystem_jmp; do \
		$(CC) $(MACCFLAGS) $(CPPFLAGS64LE) -I$(SOURCE)/pgen \
			-o $(BUILD)/mac/$$f.o -c $(SOURCE)/pgen/$$f.c || exit 1; \
	done
	$(CC) $(MACCFLAGS) $(CPPFLAGS64LE) -DSTDIO_BYPASS -I$(AMILIBC) -I$(AMIINC) \
		-o $(BUILD)/mac/psystem_stdio.o -c $(AMILIBC)/stdio.c
	rm -f $(LIBS)/mac/psystem.a
	ar rc $(LIBS)/mac/psystem.a \
		$(BUILD)/mac/psystem.o $(BUILD)/mac/psystem_mods.o \
		$(BUILD)/mac/psystem_goto.o $(BUILD)/mac/psystem_exc.o \
		$(BUILD)/mac/psystem_jmp.o $(BUILD)/mac/psystem_stdio.o

# psystem with undefined checking (doc/undefined.md), as on linux: psystem.c
# with CHKDEF, and the other modules as psystem.a built them.
$(LIBS)/mac/psystem_chk.a: $(LIBS)/mac/psystem.a
	@echo
	@echo "Building psystem with undefined checking for the mac..."
	@echo
	$(CC) $(MACCFLAGS) $(CPPFLAGS64LE) $(PSYSTEM_BYPASS) -I$(SOURCE)/pgen \
		-DCHKDEF -o $(BUILD)/mac/psystem_chk.o -c $(SOURCE)/pgen/psystem.c
	rm -f $(LIBS)/mac/psystem_chk.a
	ar rc $(LIBS)/mac/psystem_chk.a \
		$(BUILD)/mac/psystem_chk.o $(BUILD)/mac/psystem_mods.o \
		$(BUILD)/mac/psystem_goto.o $(BUILD)/mac/psystem_exc.o \
		$(BUILD)/mac/psystem_jmp.o $(BUILD)/mac/psystem_stdio.o

$(LIBS)/mac/main.o: $(SOURCE)/pgen/main.c
	mkdir -p $(BUILD)/mac $(LIBS)/mac
	$(CC) $(MACCFLAGS) $(CPPFLAGS64LE) -I$(SOURCE)/pgen \
		-o $(LIBS)/mac/main.o -c $(SOURCE)/pgen/main.c

ifneq ($(AMITK),)
$(LIBS)/mac/services.a: $(AMI)/services.c $(PASCALP6)/amitk/utils/config.c \
	$(LIBS)/source/services_wrapper_arm64.asm \
	$(LIBS)/source/services_wrapper.c \
	$(LIBS)/source/services_support.c \
	$(LIBS)/source/support.c \
	$(LIBS)/source/services_wrapper.h \
	$(LIBS)/source/support.h
	@echo
	@echo "Building services for the mac..."
	@echo
	mkdir -p $(BUILD)/mac $(LIBS)/mac
	$(CC) $(MACCFLAGS) $(MACSERVCPP) \
		-o $(BUILD)/mac/support.o -c $(LIBS)/source/support.c
	$(CC) $(MACCFLAGS) $(MACSERVCPP) \
		-o $(BUILD)/mac/services_support.o -c $(LIBS)/source/services_support.c
	sed -E -e 's/^([[:space:]]*\.globa?l[[:space:]]+)/\1_/' \
		-e 's/^([A-Za-z_][^[:space:]]*:)/_\1/' \
		-e 's/^([[:space:]]+b[[:space:]]+)([A-Za-z_])/\1_\2/' \
		$(LIBS)/source/services_wrapper_arm64.asm \
		> $(BUILD)/mac/services_wrapper_mac.s
	$(CC) -o $(BUILD)/mac/services_wrapper_asm.o \
		-c -x assembler $(BUILD)/mac/services_wrapper_mac.s
	$(CC) $(MACCFLAGS) $(MACSERVCPP) \
		-o $(BUILD)/mac/services_wrapper.o -c $(LIBS)/source/services_wrapper.c
	$(CC) $(MACCFLAGS) $(MACSERVCPP) \
		-o $(BUILD)/mac/services.o -c $(AMI)/services.c
	$(CC) $(MACCFLAGS) $(MACSERVCPP) \
		-o $(BUILD)/mac/services_config.o -c $(PASCALP6)/amitk/utils/config.c
	rm -f $(LIBS)/mac/services.a
	ar rc $(LIBS)/mac/services.a $(BUILD)/mac/services_wrapper_asm.o \
		$(BUILD)/mac/services_wrapper.o $(BUILD)/mac/services.o \
		$(BUILD)/mac/services_config.o \
		$(BUILD)/mac/services_support.o $(BUILD)/mac/support.o

$(LIBS)/mac/sound.a: $(PASCALP6)/amitk/macosx/sound.c \
	$(LIBS)/source/sound_wrapper.asm \
	$(LIBS)/source/sound_wrapper.c \
	$(LIBS)/mac/services.a
	@echo
	@echo "Building sound for the mac..."
	@echo
	mkdir -p $(BUILD)/mac $(LIBS)/mac
	$(MACWRAP) $(LIBS)/source/sound_wrapper.asm \
		> $(BUILD)/mac/sound_wrapper_mac.s
	$(CC) -o $(BUILD)/mac/sound_wrapper_asm.o \
		-c -x assembler $(BUILD)/mac/sound_wrapper_mac.s
	$(CC) $(MACCFLAGS) $(MACSNDNETCPP) \
		-o $(BUILD)/mac/sound_wrapper.o -c $(LIBS)/source/sound_wrapper.c
	$(CC) $(MACCFLAGS) $(MACSNDNETCPP) \
		-o $(BUILD)/mac/sound.o -c $(PASCALP6)/amitk/macosx/sound.c
	rm -f $(LIBS)/mac/sound.a
	ar rc $(LIBS)/mac/sound.a $(BUILD)/mac/sound_wrapper_asm.o \
		$(BUILD)/mac/sound_wrapper.o $(BUILD)/mac/sound.o \
		$(BUILD)/mac/support.o

$(LIBS)/mac/network.a: $(AMI)/network.c \
	$(LIBS)/source/network_wrapper.asm \
	$(LIBS)/source/network_wrapper.c \
	$(LIBS)/source/network_support.c \
	$(LIBS)/mac/services.a
	@echo
	@echo "Building network for the mac..."
	@echo
	mkdir -p $(BUILD)/mac $(LIBS)/mac
	$(MACWRAP) $(LIBS)/source/network_wrapper.asm \
		> $(BUILD)/mac/network_wrapper_mac.s
	$(CC) -o $(BUILD)/mac/network_wrapper_asm.o \
		-c -x assembler $(BUILD)/mac/network_wrapper_mac.s
	$(CC) $(MACCFLAGS) $(MACSNDNETCPP) \
		-o $(BUILD)/mac/network_wrapper.o -c $(LIBS)/source/network_wrapper.c
	$(CC) $(MACCFLAGS) $(MACSNDNETCPP) \
		-o $(BUILD)/mac/network_support.o -c $(LIBS)/source/network_support.c
	$(CC) $(MACCFLAGS) $(MACSNDNETCPP) -I$(MACSSL)/include \
		-o $(BUILD)/mac/network.o -c $(AMI)/network.c
	rm -f $(LIBS)/mac/network.a
	ar rc $(LIBS)/mac/network.a $(BUILD)/mac/network_wrapper_asm.o \
		$(BUILD)/mac/network_wrapper.o $(BUILD)/mac/network_support.o \
		$(BUILD)/mac/network.o $(BUILD)/mac/support.o

# Terminal is the linux model of Ami, which the Mac shares, with the Mac's
# event handler (macosx/system_event.c, on kqueue) and joysticks (the HID
# manager of IOKit).
$(LIBS)/mac/terminal.a: $(AMI)/terminal.c \
	$(PASCALP6)/amitk/macosx/system_event.c \
	$(PASCALP6)/amitk/macosx/joystick_hid.c \
	$(LIBS)/source/terminal_wrapper.asm \
	$(LIBS)/source/terminal_wrapper.c \
	$(LIBS)/source/terminal_support.c \
	$(LIBS)/source/support.h \
	$(LIBS)/mac/services.a
	@echo
	@echo "Building terminal for the mac..."
	@echo
	mkdir -p $(BUILD)/mac $(LIBS)/mac
	$(MACWRAP) $(LIBS)/source/terminal_wrapper.asm \
		> $(BUILD)/mac/terminal_wrapper_mac.s
	$(CC) -o $(BUILD)/mac/terminal_wrapper_asm.o \
		-c -x assembler $(BUILD)/mac/terminal_wrapper_mac.s
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/terminal_support.o -c $(LIBS)/source/terminal_support.c
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/terminal_wrapper.o -c $(LIBS)/source/terminal_wrapper.c
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/terminal.o -c $(AMI)/terminal.c
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/term_services.o -c $(AMI)/services.c
	$(CC) $(MACCFLAGS) $(TERMCPP) -I$(AMI) \
		-o $(BUILD)/mac/system_event.o \
		-c $(PASCALP6)/amitk/macosx/system_event.c
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/config.o -c $(PASCALP6)/amitk/utils/config.c
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/joystick_hid.o \
		-c $(PASCALP6)/amitk/macosx/joystick_hid.c
	rm -f $(LIBS)/mac/terminal.a
	ar rc $(LIBS)/mac/terminal.a $(BUILD)/mac/terminal_wrapper_asm.o \
		$(BUILD)/mac/terminal_wrapper.o $(BUILD)/mac/terminal_support.o \
		$(BUILD)/mac/terminal.o $(BUILD)/mac/term_services.o \
		$(BUILD)/mac/system_event.o $(BUILD)/mac/config.o \
		$(BUILD)/mac/joystick_hid.o $(BUILD)/mac/support.o

# windowc, the window manager in character mode, over the terminal model, as
# on linux: one object of the two, so that terminal's names bind within it.
$(LIBS)/mac/windowc.a: $(LIBS)/mac/terminal.a \
	$(PASCALP6)/amitk/portable/windowc.c \
	$(LIBS)/source/windowc_wrapper.asm \
	$(LIBS)/source/windowc_wrapper.c \
	$(LIBS)/source/windowc_support.c \
	$(LIBS)/source/graphics_support.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building windowc for the mac..."
	@echo
	$(MACWRAP) $(LIBS)/source/windowc_wrapper.asm \
		> $(BUILD)/mac/windowc_wrapper_mac.s
	$(CC) -o $(BUILD)/mac/windowc_wrapper_asm.o \
		-c -x assembler $(BUILD)/mac/windowc_wrapper_mac.s
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/windowc_support.o -c $(LIBS)/source/windowc_support.c
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/windowc_wrapper.o -c $(LIBS)/source/windowc_wrapper.c
	$(CC) $(MACCFLAGS) $(TERMCPP) \
		-o $(BUILD)/mac/windowc.o -c $(PASCALP6)/amitk/portable/windowc.c
	ld -r -o $(BUILD)/mac/windowc_terminal.o \
		$(BUILD)/mac/terminal.o $(BUILD)/mac/windowc.o
	ar rc $(LIBS)/mac/windowc.a $(BUILD)/mac/windowc_wrapper_asm.o \
		$(BUILD)/mac/windowc_wrapper.o $(BUILD)/mac/windowc_support.o \
		$(BUILD)/mac/windowc_terminal.o $(BUILD)/mac/term_services.o \
		$(BUILD)/mac/system_event.o $(BUILD)/mac/config.o \
		$(BUILD)/mac/joystick_hid.o $(BUILD)/mac/support.o

# Graphics is the Mac model of Ami: graphics.c over the Cocoa layer of
# graphics_cocoa.m, which is Objective-C under automatic reference counting.
# It keeps its own events and joysticks. The second archive is the same
# without the standard window (NOSTDWIN), for the graphical interpreters; it
# is installed as source/graph/graphics.a.
MACGRAPHCPP=$(CPPFLAGS64LE) -DSTDIO_BYPASS -I$(AMILIBC) -I$(AMIINC) \
	-I$(LIBS)/source -I$(PASCALP6)/amitk/macosx -I$(AMI)
MACGRAPHOBJ=$(BUILD)/mac/graphics_wrapper_asm.o \
	$(BUILD)/mac/graphics_wrapper.o $(BUILD)/mac/graphics_support.o \
	$(BUILD)/mac/graphics_cocoa.o $(BUILD)/mac/graph_services.o \
	$(BUILD)/mac/graph_config.o $(BUILD)/mac/joystick_hid.o \
	$(BUILD)/mac/support.o
$(LIBS)/mac/graphics.a: $(PASCALP6)/amitk/macosx/graphics.c \
	$(PASCALP6)/amitk/macosx/graphics_cocoa.m \
	$(PASCALP6)/amitk/macosx/pa_cocoa.h \
	$(LIBS)/source/graphics_wrapper.asm \
	$(LIBS)/source/graphics_wrapper.c \
	$(LIBS)/source/graphics_support.c \
	$(LIBS)/source/support.h \
	$(LIBS)/mac/terminal.a
	@echo
	@echo "Building graphics for the mac..."
	@echo
	$(MACWRAP) $(LIBS)/source/graphics_wrapper.asm \
		> $(BUILD)/mac/graphics_wrapper_mac.s
	$(CC) -o $(BUILD)/mac/graphics_wrapper_asm.o \
		-c -x assembler $(BUILD)/mac/graphics_wrapper_mac.s
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) \
		-o $(BUILD)/mac/graphics_support.o -c $(LIBS)/source/graphics_support.c
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) \
		-o $(BUILD)/mac/graphics_wrapper.o -c $(LIBS)/source/graphics_wrapper.c
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) \
		-o $(BUILD)/mac/graphics.o -c $(PASCALP6)/amitk/macosx/graphics.c
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) -DNOSTDWIN \
		-o $(BUILD)/mac/graphics_blonde.o \
		-c $(PASCALP6)/amitk/macosx/graphics.c
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) -fobjc-arc \
		-o $(BUILD)/mac/graphics_cocoa.o \
		-c $(PASCALP6)/amitk/macosx/graphics_cocoa.m
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) \
		-o $(BUILD)/mac/graph_services.o -c $(AMI)/services.c
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) \
		-o $(BUILD)/mac/graph_config.o -c $(PASCALP6)/amitk/utils/config.c
	ar rc $(LIBS)/mac/graphics.a $(BUILD)/mac/graphics.o $(MACGRAPHOBJ)
	ar rc $(LIBS)/mac/graphics_blonde.a $(BUILD)/mac/graphics_blonde.o \
		$(MACGRAPHOBJ)

# the widgets, drawn through graphics, as on linux
$(LIBS)/mac/gnome_widgets.o: $(PASCALP6)/amitk/portable/gnome_widgets.c \
	$(PASCALP6)/amitk/portable/plasma_widgets.c \
	$(PASCALP6)/amitk/portable/widget_base.c $(LIBS)/mac/graphics.a
	for f in gnome_widgets plasma_widgets widget_base; do \
		$(CC) $(MACCFLAGS) $(MACGRAPHCPP) -o $(BUILD)/mac/$$f.o \
			-c $(PASCALP6)/amitk/portable/$$f.c || exit 1; \
	done
	ld -r -o $(LIBS)/mac/gnome_widgets.o \
		$(BUILD)/mac/gnome_widgets.o $(BUILD)/mac/plasma_widgets.o \
		$(BUILD)/mac/widget_base.o

# The capture and event libraries of the screen tests. The terminal capture
# of the Mac reads the pane of the tmux session the test runs in, and the
# screen capture reads the window through CoreGraphics.
$(LIBS)/mac/tests.done: $(PASCALP6)/amitk/macosx/terminal_capture.c \
	$(PASCALP6)/amitk/macosx/screen_capture.c \
	$(PASCALP6)/amitk/tests/source/auto_event.c \
	$(wildcard $(LIBS)/tests/support/*) $(LIBS)/mac/graphics.a
	@echo
	@echo "Building the screen test libraries for the mac..."
	@echo
	mkdir -p $(LIBS)/tests
	for f in tcapture tevent gcapture gevent; do \
		$(MACWRAP) $(LIBS)/tests/support/$${f}_wrapper.asm \
			> $(BUILD)/mac/$${f}_wrapper_mac.s || exit 1; \
		$(CC) -o $(BUILD)/mac/$${f}_wrapper_asm.o \
			-c -x assembler $(BUILD)/mac/$${f}_wrapper_mac.s || exit 1; \
		$(CC) $(MACCFLAGS) $(MACGRAPHCPP) -o $(BUILD)/mac/$${f}_wrapper.o \
			-c $(LIBS)/tests/support/$${f}_wrapper.c || exit 1; \
		cp $(LIBS)/tests/support/$$f.pas $(LIBS)/tests/$$f.pas; \
	done
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) -o $(BUILD)/mac/terminal_capture.o \
		-c $(PASCALP6)/amitk/macosx/terminal_capture.c
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) -o $(BUILD)/mac/screen_capture.o \
		-c $(PASCALP6)/amitk/macosx/screen_capture.c
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) -DAUTO_EVENT_TERMINAL \
		-o $(BUILD)/mac/auto_eventt.o \
		-c $(PASCALP6)/amitk/tests/source/auto_event.c
	$(CC) $(MACCFLAGS) $(MACGRAPHCPP) -o $(BUILD)/mac/auto_eventg.o \
		-c $(PASCALP6)/amitk/tests/source/auto_event.c
	ar rc $(LIBS)/tests/tcapture.a $(BUILD)/mac/tcapture_wrapper_asm.o \
		$(BUILD)/mac/tcapture_wrapper.o $(BUILD)/mac/terminal_capture.o
	ar rc $(LIBS)/tests/tevent.a $(BUILD)/mac/tevent_wrapper_asm.o \
		$(BUILD)/mac/tevent_wrapper.o $(BUILD)/mac/auto_eventt.o
	ar rc $(LIBS)/tests/gcapture.a $(BUILD)/mac/gcapture_wrapper_asm.o \
		$(BUILD)/mac/gcapture_wrapper.o $(BUILD)/mac/screen_capture.o
	ar rc $(LIBS)/tests/gevent.a $(BUILD)/mac/gevent_wrapper_asm.o \
		$(BUILD)/mac/gevent_wrapper.o $(BUILD)/mac/auto_eventg.o
	touch $(LIBS)/mac/tests.done
endif

#
# The runtimes of the LLVM target's cross machines: psystem and the program
# entry, built with clang for each target and placed in the llvm directory of
# the machine's hosts tree leaf, where pc's "begin llvm" machine blocks find
# them (bin/pc.ins). The link is static against the target's cross glibc
# (the libc6-dev-*-cross packages), so the products run under qemu-user
# with nothing else installed. regress_qemu builds and runs the conformance
# test on each.
#
# llvmrt(arch,bits,name,wordsize,cc): name is the triple, naming the build
# directory and the report; cc is the clang command for the machine, as pc's
# machine block gives it (bin/pc.ins), without -static.
#
# riscv32 has no Ubuntu cross toolchain: its cc names a prebuilt
# riscv32-ilp32d glibc toolchain from toolchains.bootlin.com installed as
# /opt/riscv32-linux-gnu (its relocate-sdk.sh run after the move), used by
# clang through --gcc-toolchain and --sysroot under the toolchain's own
# triple, so that clang finds its linker.
#
LLVMRT_SRC=$(SOURCE)/pgen/psystem.c $(SOURCE)/pgen/psystem_mods.c \
	$(SOURCE)/pgen/psystem_goto.c $(SOURCE)/pgen/psystem_exc.c \
	$(SOURCE)/pgen/psystem_jmp.c $(SOURCE)/pgen/main.c \
	$(SOURCE)/pgen/psystem_exc.h
RISCV32_TC=/opt/riscv32-linux-gnu
RISCV32_CC=clang --target=riscv32-buildroot-linux-gnu \
	--gcc-toolchain=$(RISCV32_TC) \
	--sysroot=$(RISCV32_TC)/riscv32-buildroot-linux-gnu/sysroot
define LLVMRT
hosts/linux/$(1)/bit$(2)/libs/llvm/psystem.a: $(LLVMRT_SRC)
	@echo
	@echo "Building the LLVM runtime for $(3)..."
	@echo
	mkdir -p $(BUILD)/llvm/$(3) hosts/linux/$(1)/bit$(2)/libs/llvm
	for f in psystem psystem_mods psystem_goto psystem_exc psystem_jmp main; do \
		$(5) -O2 -g3 -DWRDSIZ$(4) -DLENDIAN -DPASCALINE \
			-DNOPRDPRR -DNOHEADER -I$(SOURCE)/pgen \
			-o $(BUILD)/llvm/$(3)/$$$$f.o -c $(SOURCE)/pgen/$$$$f.c || exit 1; \
	done
	rm -f hosts/linux/$(1)/bit$(2)/libs/llvm/psystem.a
	ar rc hosts/linux/$(1)/bit$(2)/libs/llvm/psystem.a \
		$(BUILD)/llvm/$(3)/psystem.o $(BUILD)/llvm/$(3)/psystem_mods.o \
		$(BUILD)/llvm/$(3)/psystem_goto.o $(BUILD)/llvm/$(3)/psystem_exc.o \
		$(BUILD)/llvm/$(3)/psystem_jmp.o
	cp $(BUILD)/llvm/$(3)/main.o hosts/linux/$(1)/bit$(2)/libs/llvm
endef
$(eval $(call LLVMRT,arm,64,aarch64-linux-gnu,64,clang --target=aarch64-linux-gnu))
$(eval $(call LLVMRT,riscv,64,riscv64-linux-gnu,64,clang --target=riscv64-linux-gnu))
$(eval $(call LLVMRT,x86,32,i686-linux-gnu,32,clang --target=i686-linux-gnu))
$(eval $(call LLVMRT,arm,32,arm-linux-gnueabihf,32,clang --target=arm-linux-gnueabihf))
$(eval $(call LLVMRT,riscv,32,riscv32-linux-gnu,32,$(RISCV32_CC)))
llvmrt: hosts/linux/arm/bit64/libs/llvm/psystem.a \
	hosts/linux/riscv/bit64/libs/llvm/psystem.a \
	hosts/linux/x86/bit32/libs/llvm/psystem.a \
	hosts/linux/arm/bit32/libs/llvm/psystem.a \
	hosts/linux/riscv/bit32/libs/llvm/psystem.a

# testviewer is built on a Linux host with the amitk tree (see its rule)
ifeq ($(shell uname -s),Linux)
ifneq ($(wildcard $(PASCALP6)/amitk/linux/testviewer.c),)
TESTVIEWER=bin/testviewer
endif
endif

# psystem with undefined checking is built on a Linux AMD64 host (see its rule)
ifeq ($(shell uname -s),Linux)
ifeq ($(shell uname -m),x86_64)
PSYSTEM_CHK=$(LIBS)/psystem_chk.a
endif
endif

all: bin/cmach bin/spew $(TESTVIEWER) \
	$(LIBS)/psystem.a $(PSYSTEM_CHK) main $(BUILD)/pgen/amd64/main.o $(LIBS)/llvm/main.o \
	$(LIBS)/services.a \
	$(LIBS)/terminal.a $(LIBS)/windowc.a $(LIBS)/graphics.a source/graph/graphics.a \
	$(LIBS)/gnome_widgets.o $(LIBS)/tests/tcapture.a $(LIBS)/tests/tevent.a \
	$(LIBS)/tests/gcapture.a $(LIBS)/tests/gevent.a \
	$(LIBS)/sound.a $(LIBS)/network.a \
	$(BUILD)/cmach/cmach_package.o $(BUILD)/cmach/cmach_package_min.o

################################################################################
#
# Build components
#

################################################################################
#
# Components for compiler and support modules in C
#

#
# Build psystem for AMD64, the Pascaline support library in C.
#
ifneq ($(AMITK),)
$(LIBS)/psystem.a: $(SOURCE)/pgen/psystem.c \
	$(SOURCE)/pgen/psystem_mods.c \
	$(SOURCE)/pgen/psystem_goto.c \
	$(SOURCE)/pgen/psystem_exc.c $(SOURCE)/pgen/psystem_exc.h \
	$(SOURCE)/pgen/psystem_jmp.c \
	$(SOURCE)/pgen/amd64/psystem.asm \
	$(AMILIBC)/stdio.c
	@echo
	@echo "Building psystem..."
	@echo
	mkdir -p $(BUILD)/pgen
	mkdir -p $(BUILD)/pgen/amd64
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) $(PSYSTEM_BYPASS) -o $(BUILD)/pgen/psystem.o \
		-c $(SOURCE)/pgen/psystem.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/pgen/psystem_mods.o \
		-c $(SOURCE)/pgen/psystem_mods.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/pgen/psystem_goto.o \
		-c $(SOURCE)/pgen/psystem_goto.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/pgen/psystem_exc.o \
		-c $(SOURCE)/pgen/psystem_exc.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/pgen/psystem_jmp.o \
		-c $(SOURCE)/pgen/psystem_jmp.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/pgen/amd64/psystem_asm.o \
		-c -x assembler $(SOURCE)/pgen/amd64/psystem.asm
	if [ -n "$(PSYSTEM_STDIO)" ]; then \
		$(CC) $(CFLAGS) $(CPPFLAGS64LE) -DSTDIO_BYPASS -I$(AMILIBC) -I$(AMIINC) \
			-o $(PSYSTEM_STDIO) -c $(AMILIBC)/stdio.c; \
	fi
	rm -f $(LIBS)/psystem.a
	ar rc $(LIBS)/psystem.a $(BUILD)/pgen/psystem.o \
		$(BUILD)/pgen/psystem_mods.o $(BUILD)/pgen/psystem_goto.o \
		$(BUILD)/pgen/psystem_exc.o $(BUILD)/pgen/psystem_jmp.o \
		$(BUILD)/pgen/amd64/psystem_asm.o $(PSYSTEM_STDIO)

#
# psystem with undefined checking (doc/undefined.md). The check replaces the
# heap manager, so it is a compile time option of psystem.c, CHKDEF, and the
# result is a library of its own. The other modules of psystem are the same,
# and are taken as psystem.a built them. Linux only.
#
$(LIBS)/psystem_chk.a: $(LIBS)/psystem.a $(SOURCE)/pgen/amd64/psystem_def.asm
	@echo
	@echo "Building psystem with undefined checking..."
	@echo
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) $(PSYSTEM_BYPASS) -DCHKDEF \
		-o $(BUILD)/pgen/psystem_chk.o -c $(SOURCE)/pgen/psystem.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/pgen/amd64/psystem_def_asm.o \
		-c -x assembler $(SOURCE)/pgen/amd64/psystem_def.asm
	rm -f $(LIBS)/psystem_chk.a
	ar rc $(LIBS)/psystem_chk.a $(BUILD)/pgen/psystem_chk.o \
		$(BUILD)/pgen/psystem_mods.o $(BUILD)/pgen/psystem_goto.o \
		$(BUILD)/pgen/psystem_exc.o $(BUILD)/pgen/psystem_jmp.o \
		$(BUILD)/pgen/amd64/psystem_asm.o \
		$(BUILD)/pgen/amd64/psystem_def_asm.o $(PSYSTEM_STDIO)
endif

#
# Build main for linux, the program entry (source/pgen/main.c): the master
# exception frame and the module chain. One object serves the AMD64 and the
# LLVM targets; it is placed in libs and in libs/llvm (the llvm module path,
# see bin/pc.ins) until the two module paths are folded together. The
# assembly main (main.asm) remains the windows entry.
#
main $(BUILD)/pgen/amd64/main.o: $(SOURCE)/pgen/main.c $(SOURCE)/pgen/psystem_exc.h
	@echo
	@echo "Building main..."
	@echo
	mkdir -p $(BUILD)/pgen
	mkdir -p $(BUILD)/pgen/amd64
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/pgen/amd64/main.o \
		-c $(SOURCE)/pgen/main.c
	cp $(BUILD)/pgen/amd64/main.o $(LIBS)

$(LIBS)/llvm/main.o: $(BUILD)/pgen/amd64/main.o
	mkdir -p $(LIBS)/llvm
	cp $(BUILD)/pgen/amd64/main.o $(LIBS)/llvm

################################################################################
#
# Build the Windows x64 runtime components
#
# These are the components required to link programs generated by pgen in
# Windows calling convention mode (--win64). The hand written assembly
# sources are shared with the linux build; the win64 assembly defines the
# WINDOWS symbol so that ELF only directives are skipped (see main.asm).
#
# psystem uses the C runtime stdio directly (no Ami stdio override), so plain
# batch programs -- including the file-heavy conformance tests -- run under
# Wine exactly as before. Routing psystem's stdio through the Ami Windows stdio
# so the terminal and graphics models can hook the program's console I/O is
# done when the windowed flavors are wired up (it needs runtime reconciliation
# of the file model), not here. The Ami Windows model implementations
# (amitk/windows/*.c) are cross compiled into the terminal/graphics/sound/
# network archives below regardless.
#

#
# Build psystem for win64, the Pascaline support library in C.
#
$(LIBS)/win64/psystem.a: $(SOURCE)/pgen/psystem.c \
	$(SOURCE)/pgen/amd64/psystem.asm \
	$(AMILIBC)/stdio.c
	@echo
	@echo "Building psystem for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) $(WIN_STDIO_INC) \
		-o $(BUILD)/win64/psystem.o -c $(SOURCE)/pgen/psystem.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/psystem_asm.o \
		-c -x assembler $(SOURCE)/pgen/amd64/psystem.asm
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) $(WIN_STDIO_INC) \
		-o $(WIN_PSYSTEM_STDIO) -c $(AMILIBC)/stdio.c
	rm -f $(LIBS)/win64/psystem.a
	$(WINAR) rc $(LIBS)/win64/psystem.a $(BUILD)/win64/psystem.o \
		$(BUILD)/win64/psystem_asm.o $(WIN_PSYSTEM_STDIO)
	mkdir -p $(WINCELL)/libs
	cp $(LIBS)/win64/psystem.a $(WINCELL)/libs

#
# Build main for win64, the program stack startup shim.
#
$(LIBS)/win64/main.o: $(SOURCE)/pgen/amd64/main.asm
	@echo
	@echo "Building main for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/main.o \
		-c -x assembler $(SOURCE)/pgen/amd64/main.asm
	cp $(BUILD)/win64/main.o $(LIBS)/win64
	mkdir -p $(WINCELL)/libs
	cp $(BUILD)/win64/main.o $(WINCELL)/libs

#
# Build the runtime of the LLVM target for win64: psystem with the C shim
# the target needs in place of the assembly (the exception frames, the
# non-local goto, the module chain and the register save and restore), and
# the C program entry. They go to the llvm directory of the windows hosts
# tree cell, where pc's "begin llvm" windows block finds them ahead of the
# cell's own runtime (bin/pc.ins). psystem.c and the Ami stdio are compiled
# as for the win64 psystem above. The other archives of the cell (services,
# terminal, ...) serve both code generators as they are.
#
$(WINCELL)/libs/llvm/psystem.a: $(LLVMRT_SRC) $(AMILIBC)/stdio.c
	@echo
	@echo "Building the LLVM runtime for win64..."
	@echo
	mkdir -p $(BUILD)/win64/llvm $(WINCELL)/libs/llvm
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) $(WIN_STDIO_INC) \
		-o $(BUILD)/win64/llvm/psystem.o -c $(SOURCE)/pgen/psystem.c
	for f in psystem_mods psystem_goto psystem_exc psystem_jmp main; do \
		$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -I$(SOURCE)/pgen \
			-o $(BUILD)/win64/llvm/$$f.o -c $(SOURCE)/pgen/$$f.c || exit 1; \
	done
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) $(WIN_STDIO_INC) \
		-o $(BUILD)/win64/llvm/psystem_stdio.o -c $(AMILIBC)/stdio.c
	rm -f $(WINCELL)/libs/llvm/psystem.a
	$(WINAR) rc $(WINCELL)/libs/llvm/psystem.a \
		$(BUILD)/win64/llvm/psystem.o $(BUILD)/win64/llvm/psystem_mods.o \
		$(BUILD)/win64/llvm/psystem_goto.o $(BUILD)/win64/llvm/psystem_exc.o \
		$(BUILD)/win64/llvm/psystem_jmp.o $(BUILD)/win64/llvm/psystem_stdio.o
	cp $(BUILD)/win64/llvm/main.o $(WINCELL)/libs/llvm

#
# Build services for win64. The Ami services implementation for Windows is
# cross compiled with mingw, along with the wrappers and support (the x86
# name-coining wrapper assembly is convention neutral and assembles for COFF
# as is). Built against the C runtime stdio, matching the win64 psystem's
# stdio world.
#
WINSERVCPP=$(CPPFLAGS64LE) -I$(AMIINC) -I$(LIBS)/source
ifneq ($(AMITK),)
$(LIBS)/win64/services.a: $(PASCALP6)/amitk/windows/services.c \
	$(LIBS)/source/services_wrapper.asm \
	$(LIBS)/source/services_wrapper.c \
	$(LIBS)/source/services_support.c \
	$(LIBS)/source/support.c \
	$(LIBS)/source/services_wrapper.h \
	$(LIBS)/source/support.h
	@echo
	@echo "Building services for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(WINSERVCPP) \
		-o $(BUILD)/win64/support.o -c $(LIBS)/source/support.c
	$(WINCC) $(WINCFLAGS) $(WINSERVCPP) \
		-o $(BUILD)/win64/services_support.o -c $(LIBS)/source/services_support.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/services_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/services_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINSERVCPP) \
		-o $(BUILD)/win64/services_wrapper.o -c $(LIBS)/source/services_wrapper.c
	$(WINCC) $(WINCFLAGS) $(WINSERVCPP) \
		-o $(BUILD)/win64/services.o -c $(PASCALP6)/amitk/windows/services.c
	$(WINCC) $(WINCFLAGS) $(WINSERVCPP) \
		-o $(BUILD)/win64/services_config.o -c $(PASCALP6)/amitk/utils/config.c
	rm -f $(LIBS)/win64/services.a
	$(WINAR) rc $(LIBS)/win64/services.a $(BUILD)/win64/services_wrapper_asm.o \
		$(BUILD)/win64/services_wrapper.o $(BUILD)/win64/services.o \
		$(BUILD)/win64/services_config.o \
		$(BUILD)/win64/services_support.o $(BUILD)/win64/support.o
	mkdir -p $(WINCELL)/libs
	cp $(LIBS)/win64/services.a $(WINCELL)/libs
endif

#
# Build terminal for win64. The Ami terminal model for Windows
# (amitk/windows/terminal.c) drives the Win32 console directly, so unlike the
# linux build it needs no system_event or X11 support object -- the archive is
# the wrappers, the model, its services and the shared support object. Built
# with the stdio bypass so the model hooks the program's console I/O through
# the same Ami stdio psystem uses. Programs that link terminal.a pull in the
# Win32 console/multimedia import libraries (-lgdi32 -lwinmm), added by pc.
#
WINTERMCPP=$(CPPFLAGS64LE) -I$(AMILIBC) -I$(AMIINC) -I$(LIBS)/source
ifneq ($(AMITK),)
$(LIBS)/win64/terminal.a: $(AMIWIN)/terminal.c \
	$(LIBS)/source/terminal_wrapper.asm \
	$(LIBS)/source/terminal_wrapper.c \
	$(LIBS)/source/terminal_support.c \
	$(LIBS)/source/support.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building terminal for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/support.o -c $(LIBS)/source/support.c
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/terminal_support.o -c $(LIBS)/source/terminal_support.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/terminal_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/terminal_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/terminal_wrapper.o -c $(LIBS)/source/terminal_wrapper.c
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/terminal.o -c $(AMIWIN)/terminal.c
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/term_services.o -c $(AMIWIN)/services.c
	rm -f $(LIBS)/win64/terminal.a
	$(WINAR) rc $(LIBS)/win64/terminal.a $(BUILD)/win64/terminal_wrapper_asm.o \
		$(BUILD)/win64/terminal_wrapper.o $(BUILD)/win64/terminal_support.o \
		$(BUILD)/win64/terminal.o $(BUILD)/win64/term_services.o \
		$(BUILD)/win64/support.o
	mkdir -p $(WINCELL)/libs
	cp $(LIBS)/win64/terminal.a $(WINCELL)/libs
endif

#
# Build graphics for win64. The Ami graphics model for Windows
# (amitk/windows/graphics.c) renders through GDI and the common controls, so
# it needs none of the linux build's X11/FreeType/FontConfig include paths or
# link libraries; programs that link graphics.a pull in the Win32 GDI, common
# dialog and multimedia import libraries (-lgdi32 -lcomdlg32 -lwinmm), added by
# pc. Built with the stdio bypass, mirroring terminal.
#
WINGRAPHCPP=$(CPPFLAGS64LE) -I$(AMILIBC) -I$(AMIINC) -I$(LIBS)/source
ifneq ($(AMITK),)
$(LIBS)/win64/graphics.a: $(AMIWIN)/graphics.c \
	$(LIBS)/source/graphics_wrapper.asm \
	$(LIBS)/source/graphics_wrapper.c \
	$(LIBS)/source/graphics_support.c \
	$(LIBS)/source/support.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building graphics for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/support.o -c $(LIBS)/source/support.c
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/graphics_support.o -c $(LIBS)/source/graphics_support.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/graphics_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/graphics_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/graphics_wrapper.o -c $(LIBS)/source/graphics_wrapper.c
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/graphics.o -c $(AMIWIN)/graphics.c
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/graph_services.o -c $(AMIWIN)/services.c
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/graph_config.o -c $(PASCALP6)/amitk/utils/config.c
	rm -f $(LIBS)/win64/graphics.a
	$(WINAR) rc $(LIBS)/win64/graphics.a $(BUILD)/win64/graphics_wrapper_asm.o \
		$(BUILD)/win64/graphics_wrapper.o $(BUILD)/win64/graphics_support.o \
		$(BUILD)/win64/graphics.o $(BUILD)/win64/graph_services.o \
		$(BUILD)/win64/graph_config.o $(BUILD)/win64/support.o
	mkdir -p $(WINCELL)/libs
	cp $(LIBS)/win64/graphics.a $(WINCELL)/libs

#
# The "blonde" win64 graphics archive for the graphics-hosted interpreter
# (pintg/pmachg/cmachg): graphics.c compiled with NOSTDWIN so it does not bind
# stdin/stdout to an automatic main window. All other members are shared with
# the standard archive. Placed in source/graph/win64 so a win64 flavor build's
# module path selects it ahead of libs/win64/graphics.a.
#
source/graph/win64/graphics.a: $(LIBS)/win64/graphics.a
	mkdir -p source/graph/win64
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) -DNOSTDWIN \
		-o $(BUILD)/win64/graphics_blonde.o -c $(AMIWIN)/graphics.c
	rm -f source/graph/win64/graphics.a
	$(WINAR) rc source/graph/win64/graphics.a $(BUILD)/win64/graphics_wrapper_asm.o \
		$(BUILD)/win64/graphics_wrapper.o $(BUILD)/win64/graphics_support.o \
		$(BUILD)/win64/graphics_blonde.o $(BUILD)/win64/graph_services.o \
		$(BUILD)/win64/graph_config.o $(BUILD)/win64/support.o

#
# Gnome widgets for win64, the portable widget set drawn with the graphics API.
# Same role as the native gnome_widgets.o: pc links it as an explicit object in
# windowed programs, with widget_base partially linked in as there.
#
$(LIBS)/win64/gnome_widgets.o: $(PASCALP6)/amitk/portable/gnome_widgets.c \
	$(PASCALP6)/amitk/portable/widget_base.c
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/gnome_widgets.o -c $(PASCALP6)/amitk/portable/gnome_widgets.c
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/widget_base.o -c $(PASCALP6)/amitk/portable/widget_base.c
	$(WINCC) -r -nostdlib -o $(LIBS)/win64/gnome_widgets.o \
		$(BUILD)/win64/gnome_widgets.o $(BUILD)/win64/widget_base.o
	mkdir -p $(WINCELL)/libs
	cp $(LIBS)/win64/gnome_widgets.o $(WINCELL)/libs
endif

#
# Build sound and network for win64. Like the linux build these live in the
# plain C runtime stdio world (no STDIO_BYPASS): the Windows sound model
# (amitk/windows/sound.c) drives the Win32 multimedia MIDI/wave API directly
# and carries no separate synthesizer plugins, and network's connection files
# are bridged at the descriptor level. Programs link the Win32 multimedia and
# Winsock import libraries (-lwinmm -lwsock32), added by pc.
#
WINSNDNETCPP=$(CPPFLAGS64LE) -I$(AMIINC) -I$(LIBS)/source
ifneq ($(AMITK),)
$(LIBS)/win64/sound.a: $(AMIWIN)/sound.c \
	$(LIBS)/source/sound_wrapper.asm \
	$(LIBS)/source/sound_wrapper.c \
	$(LIBS)/source/support.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building sound for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(WINSNDNETCPP) \
		-o $(BUILD)/win64/snd_support.o -c $(LIBS)/source/support.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/sound_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/sound_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINSNDNETCPP) \
		-o $(BUILD)/win64/sound_wrapper.o -c $(LIBS)/source/sound_wrapper.c
	$(WINCC) $(WINCFLAGS) $(WINSNDNETCPP) \
		-o $(BUILD)/win64/sound.o -c $(AMIWIN)/sound.c
	rm -f $(LIBS)/win64/sound.a
	$(WINAR) rc $(LIBS)/win64/sound.a $(BUILD)/win64/sound_wrapper_asm.o \
		$(BUILD)/win64/sound_wrapper.o $(BUILD)/win64/sound.o \
		$(BUILD)/win64/snd_support.o
	mkdir -p $(WINCELL)/libs
	cp $(LIBS)/win64/sound.a $(WINCELL)/libs

$(LIBS)/win64/network.a: $(AMIWIN)/network.c \
	$(LIBS)/source/network_wrapper.asm \
	$(LIBS)/source/network_wrapper.c \
	$(LIBS)/source/network_support.c \
	$(LIBS)/source/support.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building network for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(WINSNDNETCPP) \
		-o $(BUILD)/win64/net_support.o -c $(LIBS)/source/support.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/network_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/network_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINSNDNETCPP) \
		-o $(BUILD)/win64/network_wrapper.o -c $(LIBS)/source/network_wrapper.c
	$(WINCC) $(WINCFLAGS) $(WINSNDNETCPP) \
		-o $(BUILD)/win64/network_support.o -c $(LIBS)/source/network_support.c
	$(WINCC) $(WINCFLAGS) $(WINSNDNETCPP) \
		-o $(BUILD)/win64/network.o -c $(AMIWIN)/network.c
	rm -f $(LIBS)/win64/network.a
	$(WINAR) rc $(LIBS)/win64/network.a $(BUILD)/win64/network_wrapper_asm.o \
		$(BUILD)/win64/network_wrapper.o $(BUILD)/win64/network_support.o \
		$(BUILD)/win64/network.o $(BUILD)/win64/net_support.o
	mkdir -p $(WINCELL)/libs
	cp $(LIBS)/win64/network.a $(WINCELL)/libs
endif

#
# Build cmach for win64, the C intermediate interpreter.
#
# The same source as the native cmach (source/cmach/cmach.c), cross compiled
# with mingw. Built with -DEXTERNALS so it hosts the Ami external models
# (services, sound, network). Unlike the native cmach, it is NOT built with
# -DSTDIO_BYPASS: on Windows the Ami stdio is linked in to override the C
# runtime stdio calls directly (the same reason the win64 psystem does not set
# it -- there is no glibc weak-symbol backdoor to funnel around), so cmach, the
# Ami stdio object, and the model archives all share the one overriding stdio
# world. Building cmach with bypass instead would give it Ami-stdio FILE handles
# that the non-bypass model archives then pass to the C runtime fputs, which
# deadlocks on the foreign FILE lock. Links the win64 external archives with the
# Windows system libraries (winsock, winmm) and OpenSSL for the network model's
# TLS/DTLS. The synth -u anchors the native build carries are ELF/ALSA specific
# and do not apply here. Installed into the windows host tree; configure restores
# it to bin on a windows host.
#
WINCMACHLIBS=$(LIBS)/win64/services.a $(LIBS)/win64/sound.a \
	$(LIBS)/win64/network.a -lssl -lcrypto -lwinmm -lwsock32 -lws2_32 \
	-lcrypt32 -lm -lpthread
ifneq ($(AMITK),)
$(WINCELL)/bin/cmach.exe: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern.inc \
		$(LIBS)/win64/services.a $(LIBS)/win64/sound.a $(LIBS)/win64/network.a
	@echo
	@echo "Building cmach for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(WINCELL)/bin
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) $(WIN_STDIO_INC) \
		-o $(BUILD)/win64/cmach_stdio.o -c $(AMILIBC)/stdio.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -DEXTERNALS $(WIN_STDIO_INC) \
		-o $(WINCELL)/bin/cmach.exe $(SOURCE)/cmach/cmach.c \
		$(BUILD)/win64/cmach_stdio.o $(WINCMACHLIBS)
endif

################################################################################
#
# Build the arm64 (aarch64 linux) runtime components
#
# These are the components required to link programs generated by the arm64
# pgen (plain stack model parameter layout). They are cross compiled with the
# aarch64 toolchain on other hosts, and run on arm64 linux or under
# qemu-aarch64 emulation. The assembly shims are the aarch64 ports in
# source/pgen/arm64.
#

#
# Build psystem for arm64, the Pascaline support library in C.
#
$(LIBS)/arm64/psystem.a: $(SOURCE)/pgen/psystem.c \
	$(SOURCE)/pgen/arm64/psystem.asm
	@echo
	@echo "Building psystem for arm64..."
	@echo
	mkdir -p $(BUILD)/arm64
	mkdir -p $(LIBS)/arm64
	$(ARMCC) $(ARMCFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/arm64/psystem.o \
		-c $(SOURCE)/pgen/psystem.c
	$(ARMCC) $(ARMCFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/arm64/psystem_asm.o \
		-c -x assembler $(SOURCE)/pgen/arm64/psystem.asm
	$(ARMAR) rc $(LIBS)/arm64/psystem.a $(BUILD)/arm64/psystem.o \
		$(BUILD)/arm64/psystem_asm.o
	mkdir -p $(ARMCELL)/libs
	cp $(LIBS)/arm64/psystem.a $(ARMCELL)/libs

#
# Build main for arm64, the program stack startup shim.
#
$(LIBS)/arm64/main.o: $(SOURCE)/pgen/arm64/main.asm
	@echo
	@echo "Building main for arm64..."
	@echo
	mkdir -p $(BUILD)/arm64
	mkdir -p $(LIBS)/arm64
	$(ARMCC) $(ARMCFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/arm64/main.o \
		-c -x assembler $(SOURCE)/pgen/arm64/main.asm
	cp $(BUILD)/arm64/main.o $(LIBS)/arm64
	mkdir -p $(ARMCELL)/libs
	cp $(BUILD)/arm64/main.o $(ARMCELL)/libs

#
# Build services for arm64. The Ami services implementation for linux is
# cross compiled with the aarch64 toolchain, along with the wrappers and
# support; the name-coining wrapper assembly is the aarch64 twin
# (services_wrapper_arm64.asm). Built without the Ami stdio bypass, matching
# the arm64 psystem's stdio world.
#
ARMSERVCPP=$(CPPFLAGS64LE) -I$(AMIINC) -I$(LIBS)/source
ifneq ($(AMITK),)
$(LIBS)/arm64/services.a: $(AMI)/services.c \
	$(LIBS)/source/services_wrapper_arm64.asm \
	$(LIBS)/source/services_wrapper.c \
	$(LIBS)/source/services_support.c \
	$(LIBS)/source/support.c \
	$(LIBS)/source/services_wrapper.h \
	$(LIBS)/source/support.h
	@echo
	@echo "Building services for arm64..."
	@echo
	mkdir -p $(BUILD)/arm64
	mkdir -p $(LIBS)/arm64
	$(ARMCC) $(ARMCFLAGS) $(ARMSERVCPP) \
		-o $(BUILD)/arm64/support.o -c $(LIBS)/source/support.c
	$(ARMCC) $(ARMCFLAGS) $(ARMSERVCPP) \
		-o $(BUILD)/arm64/services_support.o -c $(LIBS)/source/services_support.c
	$(ARMCC) $(ARMCFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/arm64/services_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/services_wrapper_arm64.asm
	$(ARMCC) $(ARMCFLAGS) $(ARMSERVCPP) \
		-o $(BUILD)/arm64/services_wrapper.o -c $(LIBS)/source/services_wrapper.c
	$(ARMCC) $(ARMCFLAGS) $(ARMSERVCPP) \
		-o $(BUILD)/arm64/services.o -c $(AMI)/services.c
	$(ARMCC) $(ARMCFLAGS) $(ARMSERVCPP) \
		-o $(BUILD)/arm64/services_config.o -c $(PASCALP6)/amitk/utils/config.c
	rm -f $(LIBS)/arm64/services.a
	$(ARMAR) rc $(LIBS)/arm64/services.a $(BUILD)/arm64/services_wrapper_asm.o \
		$(BUILD)/arm64/services_wrapper.o $(BUILD)/arm64/services.o \
		$(BUILD)/arm64/services_config.o \
		$(BUILD)/arm64/services_support.o $(BUILD)/arm64/support.o
	mkdir -p $(ARMCELL)/libs
	cp $(LIBS)/arm64/services.a $(ARMCELL)/libs
endif

################################################################################
#
# User accessable libraries in C
#

#
# Services
#
# Common Pascaline/C support, shared by services, terminal and graphics. Holds
# the Pascaline<->C string conversions and the Pascaline call/event-thunk
# machinery that do not depend on any one binding's module header. Built once
# and bundled into each binding archive. It uses no FILE/Ami internals, so
# a single object serves all three (bypass and non-bypass) archives.
#
$(BUILD)/libs/support.o: $(LIBS)/source/support.c \
	$(LIBS)/source/support.h
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -I$(LIBS)/source \
		-o $(BUILD)/libs/support.o -c $(LIBS)/source/support.c

#
# Services is built from components since it is an external C library in
# Ami. The result is an archive services.a.
#
# Built with -DSTDIO_BYPASS and the Ami libc include path, the same as terminal
# and graphics: psystem (the I/O point) runs in bypass mode, so the FILE* it
# hands to a wrapper is an Ami-stdio FILE. The services file routines (writetime,
# writedate, ...) must use the matching Ami stdio, or they would dereference that
# FILE as a system FILE and crash.
#
SERVCPP=$(CPPFLAGS64LE) -DSTDIO_BYPASS -I$(AMILIBC) -I$(AMIINC) -I$(LIBS)/source
ifneq ($(AMITK),)
$(LIBS)/services.a: $(AMI)/services.c $(PASCALP6)/amitk/utils/config.c \
	$(LIBS)/source/services_wrapper.asm \
	$(LIBS)/source/services_wrapper.c \
	$(LIBS)/source/services_support.c \
	$(LIBS)/source/services_wrapper.h \
	$(LIBS)/source/support.h \
	$(BUILD)/libs/support.o
	@echo
	@echo "Building services..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(SERVCPP) \
		-o $(BUILD)/libs/services_support.o -c $(LIBS)/source/services_support.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/services_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/services_wrapper.asm
	$(CC) $(CFLAGS) $(SERVCPP) \
		-o $(BUILD)/libs/services_wrapper.o -c $(LIBS)/source/services_wrapper.c
	$(CC) $(CFLAGS) $(SERVCPP) \
		-o $(BUILD)/libs/services.o -c $(AMI)/services.c
	$(CC) $(CFLAGS) $(SERVCPP) \
		-o $(BUILD)/libs/services_config.o -c $(PASCALP6)/amitk/utils/config.c
	rm -f $(LIBS)/services.a
	ar rc $(LIBS)/services.a $(BUILD)/libs/services_wrapper_asm.o \
		$(BUILD)/libs/services_wrapper.o $(BUILD)/libs/services.o \
		$(BUILD)/libs/services_config.o \
		$(BUILD)/libs/services_support.o $(BUILD)/libs/support.o
endif

#
# Terminal
#
# Terminal is built from components since it is an external C library in
# Ami. The result is an archive terminal.a.
#
# The Ami terminal model intercepts console I/O via the libc override
# vectors (ovr_*) supplied by Ami's own stdio (libc/stdio.c). All the
# Ami sources and the wrappers are therefore built with -DSTDIO_BYPASS
# and the Ami libc include path, so stdio calls route through that
# implementation rather than the system libc, and no patched glibc is needed.
# The bundled base modules (services, config, system_event, option, stdio) are
# the console-model dependencies pulled in by terminal.c.
#
TERMCPP=$(CPPFLAGS64LE) -DSTDIO_BYPASS -I$(AMILIBC) -I$(AMIINC) -I$(LIBS)/source
ifneq ($(AMITK),)
$(LIBS)/terminal.a: $(AMI)/terminal.c \
	$(LIBS)/source/terminal_wrapper.asm \
	$(LIBS)/source/terminal_wrapper.c \
	$(LIBS)/source/terminal_support.c \
	$(LIBS)/source/support.h \
	$(BUILD)/libs/support.o
	@echo
	@echo "Building terminal..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/terminal_support.o -c $(LIBS)/source/terminal_support.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/terminal_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/terminal_wrapper.asm
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/terminal_wrapper.o -c $(LIBS)/source/terminal_wrapper.c
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/terminal.o -c $(AMI)/terminal.c
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/term_services.o -c $(AMI)/services.c
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/system_event.o -c $(AMI)/system_event.c
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/config.o -c $(PASCALP6)/amitk/utils/config.c
	rm -f $(LIBS)/terminal.a
	ar rc $(LIBS)/terminal.a $(BUILD)/libs/terminal_wrapper_asm.o \
		$(BUILD)/libs/terminal_wrapper.o $(BUILD)/libs/terminal_support.o \
		$(BUILD)/libs/terminal.o $(BUILD)/libs/term_services.o \
		$(BUILD)/libs/system_event.o $(BUILD)/libs/config.o \
		$(BUILD)/libs/support.o
endif

#
# Windowc
#
# The terminal with the character mode window manager, windowc
# (amitk/portable/windowc.c), over it: the terminal surface divided into
# windows, with the widget set drawn in characters. Its C interface is
# terminalw.h. The archive is terminal.a's own members with windowc.c and the
# windowc wrappers in place of the terminal wrappers; a program uses the
# windowc module in place of terminal, not beside it.
#
# windowc.c registers itself over the terminal from a constructor, so it is
# linked with terminal.c into one object: the member that anchors the terminal
# then brings the manager with it whatever the program calls.
#
# The interface and the wrappers are generated from the graphics binding, of
# which they are a subset, by tools/wincgen/gen.py; the support is the graphics
# support compiled without the graphical coordinates (windowc_support.c).
#
ifneq ($(AMITK),)
$(LIBS)/windowc.a: $(LIBS)/terminal.a \
	$(PASCALP6)/amitk/portable/windowc.c \
	$(LIBS)/source/windowc_wrapper.asm \
	$(LIBS)/source/windowc_wrapper.c \
	$(LIBS)/source/windowc_support.c \
	$(LIBS)/source/graphics_support.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building windowc..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/windowc_support.o -c $(LIBS)/source/windowc_support.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/windowc_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/windowc_wrapper.asm
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/windowc_wrapper.o -c $(LIBS)/source/windowc_wrapper.c
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/windowc.o -c $(PASCALP6)/amitk/portable/windowc.c
	$(CC) $(CFLAGS) -r -nostdlib -o $(BUILD)/libs/windowc_terminal.o \
		$(BUILD)/libs/terminal.o $(BUILD)/libs/windowc.o
	rm -f $(LIBS)/windowc.a
	ar rc $(LIBS)/windowc.a $(BUILD)/libs/windowc_wrapper_asm.o \
		$(BUILD)/libs/windowc_wrapper.o $(BUILD)/libs/windowc_support.o \
		$(BUILD)/libs/windowc_terminal.o $(BUILD)/libs/term_services.o \
		$(BUILD)/libs/system_event.o $(BUILD)/libs/config.o \
		$(BUILD)/libs/support.o
endif

#
# Test support, for the library tests
#
# What the screen tests of the libraries link beside the library under test
# (see bin/testscreenprog), each an Ami test module with a Pascaline interface.
# They are linked with the test programs only, and so live with them: the
# sources are in libs/tests/support, and the archives and the copies of the
# interfaces pc finds beside a test are in libs/tests.
#
# tcapture  The terminal screen capture module (amitk/linux/terminal_capture.c):
#           the tests of the terminal and windowc libraries record the screens
#           of an automatic run through it.
# tevent    The automatic event module (amitk/tests/source/auto_event.c), built
#           for the terminal library: it feeds a test the events of a file.
# gcapture  The screen picture capture module (amitk/linux/screen_capture.c):
#           the tests of the graphics library record their screens as PNGs.
# gevent    The automatic event module again, built for the graphics library.
#
ifneq ($(AMITK),)
$(LIBS)/tests/tcapture.a: $(AMI)/terminal_capture.c \
	$(LIBS)/tests/support/tcapture.pas \
	$(LIBS)/tests/support/tcapture_wrapper.asm \
	$(LIBS)/tests/support/tcapture_wrapper.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building tcapture..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/tcapture_wrapper.o -c $(LIBS)/tests/support/tcapture_wrapper.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/tcapture_wrapper_asm.o \
		-c -x assembler $(LIBS)/tests/support/tcapture_wrapper.asm
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/terminal_capture.o -c $(AMI)/terminal_capture.c
	rm -f $(LIBS)/tests/tcapture.a
	ar rc $(LIBS)/tests/tcapture.a $(BUILD)/libs/tcapture_wrapper_asm.o \
		$(BUILD)/libs/tcapture_wrapper.o $(BUILD)/libs/terminal_capture.o
	cp $(LIBS)/tests/support/tcapture.pas $(LIBS)/tests/tcapture.pas

$(LIBS)/tests/tevent.a: $(PASCALP6)/amitk/tests/source/auto_event.c \
	$(LIBS)/tests/support/tevent.pas \
	$(LIBS)/tests/support/tevent_wrapper.asm \
	$(LIBS)/tests/support/tevent_wrapper.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building tevent..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(TERMCPP) \
		-o $(BUILD)/libs/tevent_wrapper.o -c $(LIBS)/tests/support/tevent_wrapper.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/tevent_wrapper_asm.o \
		-c -x assembler $(LIBS)/tests/support/tevent_wrapper.asm
	$(CC) $(CFLAGS) $(TERMCPP) -DAUTO_EVENT_TERMINAL \
		-o $(BUILD)/libs/auto_eventt.o -c $(PASCALP6)/amitk/tests/source/auto_event.c
	rm -f $(LIBS)/tests/tevent.a
	ar rc $(LIBS)/tests/tevent.a $(BUILD)/libs/tevent_wrapper_asm.o \
		$(BUILD)/libs/tevent_wrapper.o $(BUILD)/libs/auto_eventt.o
	cp $(LIBS)/tests/support/tevent.pas $(LIBS)/tests/tevent.pas

$(LIBS)/tests/gcapture.a: $(AMI)/screen_capture.c \
	$(LIBS)/tests/support/gcapture.pas \
	$(LIBS)/tests/support/gcapture_wrapper.asm \
	$(LIBS)/tests/support/gcapture_wrapper.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building gcapture..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/gcapture_wrapper.o -c $(LIBS)/tests/support/gcapture_wrapper.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/gcapture_wrapper_asm.o \
		-c -x assembler $(LIBS)/tests/support/gcapture_wrapper.asm
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/screen_capture.o -c $(AMI)/screen_capture.c
	rm -f $(LIBS)/tests/gcapture.a
	ar rc $(LIBS)/tests/gcapture.a $(BUILD)/libs/gcapture_wrapper_asm.o \
		$(BUILD)/libs/gcapture_wrapper.o $(BUILD)/libs/screen_capture.o
	cp $(LIBS)/tests/support/gcapture.pas $(LIBS)/tests/gcapture.pas

$(LIBS)/tests/gevent.a: $(PASCALP6)/amitk/tests/source/auto_event.c \
	$(LIBS)/tests/support/gevent.pas \
	$(LIBS)/tests/support/gevent_wrapper.asm \
	$(LIBS)/tests/support/gevent_wrapper.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building gevent..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/gevent_wrapper.o -c $(LIBS)/tests/support/gevent_wrapper.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/gevent_wrapper_asm.o \
		-c -x assembler $(LIBS)/tests/support/gevent_wrapper.asm
	$(CC) $(CFLAGS) $(GRAPHCPP) -I$(AMI) \
		-o $(BUILD)/libs/auto_eventg.o -c $(PASCALP6)/amitk/tests/source/auto_event.c
	rm -f $(LIBS)/tests/gevent.a
	ar rc $(LIBS)/tests/gevent.a $(BUILD)/libs/gevent_wrapper_asm.o \
		$(BUILD)/libs/gevent_wrapper.o $(BUILD)/libs/auto_eventg.o
	cp $(LIBS)/tests/support/gevent.pas $(LIBS)/tests/gevent.pas
endif

#
# Windowc for win64: the character mode window manager over the Windows
# terminal model (amitk/windows/terminal.c), built as the native windowc.a is
# (see Windowc above): windowc.c linked with terminal.c into one object, with
# the windowc wrappers and support in place of the terminal ones.
#
ifneq ($(AMITK),)
$(LIBS)/win64/windowc.a: $(LIBS)/win64/terminal.a \
	$(PASCALP6)/amitk/portable/windowc.c \
	$(LIBS)/source/windowc_wrapper.asm \
	$(LIBS)/source/windowc_wrapper.c \
	$(LIBS)/source/windowc_support.c \
	$(LIBS)/source/graphics_support.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building windowc for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/windowc_support.o -c $(LIBS)/source/windowc_support.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/windowc_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/windowc_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/windowc_wrapper.o -c $(LIBS)/source/windowc_wrapper.c
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/windowc.o -c $(PASCALP6)/amitk/portable/windowc.c
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/windowc_config.o -c $(PASCALP6)/amitk/utils/config.c
	$(WINCC) -r -nostdlib -o $(BUILD)/win64/windowc_terminal.o \
		$(BUILD)/win64/terminal.o $(BUILD)/win64/windowc.o
	rm -f $(LIBS)/win64/windowc.a
	$(WINAR) rc $(LIBS)/win64/windowc.a $(BUILD)/win64/windowc_wrapper_asm.o \
		$(BUILD)/win64/windowc_wrapper.o $(BUILD)/win64/windowc_support.o \
		$(BUILD)/win64/windowc_terminal.o $(BUILD)/win64/term_services.o \
		$(BUILD)/win64/windowc_config.o $(BUILD)/win64/support.o
	mkdir -p $(WINCELL)/libs
	cp $(LIBS)/win64/windowc.a $(WINCELL)/libs

#
# Test support for win64 (see Test support above). The capture module is the
# Windows one (amitk/windows/terminal_capture.c), which reads the console's
# screen buffer; the event module is the same source. The picture capture
# (amitk/windows/screen_capture.c) writes PNGs, and pc knows nothing of the
# PNG library on Windows, so what the module uses of libpng and zlib is linked
# into its object, and the archive stands alone. The archives go to
# libs/win64/tests. On a Windows host they are the native ones, so they are
# also placed in libs/tests, where pc finds them beside the tests.
#
ifeq ($(OSTYPE),Windows_NT)
WINTESTINST=cp $@ $(LIBS)/tests
else
WINTESTINST=@true
endif

$(LIBS)/win64/tests/tcapture.a: $(AMIWIN)/terminal_capture.c \
	$(LIBS)/tests/support/tcapture.pas \
	$(LIBS)/tests/support/tcapture_wrapper.asm \
	$(LIBS)/tests/support/tcapture_wrapper.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building tcapture for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64/tests
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/tcapture_wrapper.o -c $(LIBS)/tests/support/tcapture_wrapper.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/tcapture_wrapper_asm.o \
		-c -x assembler $(LIBS)/tests/support/tcapture_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/terminal_capture.o -c $(AMIWIN)/terminal_capture.c
	rm -f $(LIBS)/win64/tests/tcapture.a
	$(WINAR) rc $(LIBS)/win64/tests/tcapture.a $(BUILD)/win64/tcapture_wrapper_asm.o \
		$(BUILD)/win64/tcapture_wrapper.o $(BUILD)/win64/terminal_capture.o
	cp $(LIBS)/tests/support/tcapture.pas $(LIBS)/tests/tcapture.pas
	$(WINTESTINST)

$(LIBS)/win64/tests/tevent.a: $(PASCALP6)/amitk/tests/source/auto_event.c \
	$(LIBS)/tests/support/tevent.pas \
	$(LIBS)/tests/support/tevent_wrapper.asm \
	$(LIBS)/tests/support/tevent_wrapper.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building tevent for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64/tests
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) \
		-o $(BUILD)/win64/tevent_wrapper.o -c $(LIBS)/tests/support/tevent_wrapper.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/tevent_wrapper_asm.o \
		-c -x assembler $(LIBS)/tests/support/tevent_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINTERMCPP) -DAUTO_EVENT_TERMINAL \
		-o $(BUILD)/win64/auto_eventt.o -c $(PASCALP6)/amitk/tests/source/auto_event.c
	rm -f $(LIBS)/win64/tests/tevent.a
	$(WINAR) rc $(LIBS)/win64/tests/tevent.a $(BUILD)/win64/tevent_wrapper_asm.o \
		$(BUILD)/win64/tevent_wrapper.o $(BUILD)/win64/auto_eventt.o
	cp $(LIBS)/tests/support/tevent.pas $(LIBS)/tests/tevent.pas
	$(WINTESTINST)

$(LIBS)/win64/tests/gcapture.a: $(AMIWIN)/screen_capture.c \
	$(LIBS)/tests/support/gcapture.pas \
	$(LIBS)/tests/support/gcapture_wrapper.asm \
	$(LIBS)/tests/support/gcapture_wrapper.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building gcapture for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64/tests
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/gcapture_wrapper.o -c $(LIBS)/tests/support/gcapture_wrapper.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/gcapture_wrapper_asm.o \
		-c -x assembler $(LIBS)/tests/support/gcapture_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/screen_capture.o -c $(AMIWIN)/screen_capture.c
	$(WINCC) -static -r -nostdlib -o $(BUILD)/win64/screen_capture_png.o \
		$(BUILD)/win64/screen_capture.o -lpng16 -lz
	rm -f $(LIBS)/win64/tests/gcapture.a
	$(WINAR) rc $(LIBS)/win64/tests/gcapture.a $(BUILD)/win64/gcapture_wrapper_asm.o \
		$(BUILD)/win64/gcapture_wrapper.o $(BUILD)/win64/screen_capture_png.o
	cp $(LIBS)/tests/support/gcapture.pas $(LIBS)/tests/gcapture.pas
	$(WINTESTINST)

$(LIBS)/win64/tests/gevent.a: $(PASCALP6)/amitk/tests/source/auto_event.c \
	$(LIBS)/tests/support/gevent.pas \
	$(LIBS)/tests/support/gevent_wrapper.asm \
	$(LIBS)/tests/support/gevent_wrapper.c \
	$(LIBS)/source/support.h
	@echo
	@echo "Building gevent for win64..."
	@echo
	mkdir -p $(BUILD)/win64
	mkdir -p $(LIBS)/win64/tests
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) \
		-o $(BUILD)/win64/gevent_wrapper.o -c $(LIBS)/tests/support/gevent_wrapper.c
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -Wa,--defsym,WINDOWS=1 \
		-o $(BUILD)/win64/gevent_wrapper_asm.o \
		-c -x assembler $(LIBS)/tests/support/gevent_wrapper.asm
	$(WINCC) $(WINCFLAGS) $(WINGRAPHCPP) -I$(AMIWIN) \
		-o $(BUILD)/win64/auto_eventg.o -c $(PASCALP6)/amitk/tests/source/auto_event.c
	rm -f $(LIBS)/win64/tests/gevent.a
	$(WINAR) rc $(LIBS)/win64/tests/gevent.a $(BUILD)/win64/gevent_wrapper_asm.o \
		$(BUILD)/win64/gevent_wrapper.o $(BUILD)/win64/auto_eventg.o
	cp $(LIBS)/tests/support/gevent.pas $(LIBS)/tests/gevent.pas
	$(WINTESTINST)
endif

#
# Graphics
#
# Graphics is a superset of terminal (text surface + graphical surface +
# windowing + widgets). It is built from components into an archive graphics.a,
# the same way as terminal.a but with graphics.c and its font dependencies.
# graphics.c renders through X11/FreeType/FontConfig, so it is compiled with
# those include paths and programs that use graphics.a must link
# -lXtst -lX11 -lfreetype -lfontconfig (in addition to the usual -lm -lpthread).
# The X11 backend lives in amitk/linux/x11 and finds the shared linux headers
# through -I$(AMI).
#
GRAPHCFG=$(shell pkg-config --cflags freetype2 fontconfig)
GRAPHCPP=$(CPPFLAGS64LE) -DSTDIO_BYPASS -I$(AMILIBC) -I$(AMIINC) -I$(LIBS)/source \
	$(GRAPHCFG)
ifneq ($(AMITK),)
$(LIBS)/graphics.a: $(AMI)/x11/graphics.c \
	$(LIBS)/source/graphics_wrapper.asm \
	$(LIBS)/source/graphics_wrapper.c \
	$(LIBS)/source/graphics_support.c \
	$(LIBS)/source/support.h \
	$(BUILD)/libs/support.o
	@echo
	@echo "Building graphics..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/graphics_support.o -c $(LIBS)/source/graphics_support.c
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/graphics_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/graphics_wrapper.asm
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/graphics_wrapper.o -c $(LIBS)/source/graphics_wrapper.c
	$(CC) $(CFLAGS) $(GRAPHCPP) -I$(AMI) \
		-o $(BUILD)/libs/graphics.o -c $(AMI)/x11/graphics.c
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/graph_services.o -c $(AMI)/services.c
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/graph_system_event.o -c $(AMI)/system_event.c
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/graph_config.o -c $(PASCALP6)/amitk/utils/config.c
	rm -f $(LIBS)/graphics.a
	ar rc $(LIBS)/graphics.a $(BUILD)/libs/graphics_wrapper_asm.o \
		$(BUILD)/libs/graphics_wrapper.o $(BUILD)/libs/graphics_support.o \
		$(BUILD)/libs/graphics.o $(BUILD)/libs/graph_services.o \
		$(BUILD)/libs/graph_system_event.o $(BUILD)/libs/graph_config.o \
		$(BUILD)/libs/support.o

#
# The "blonde" graphics archive for the graphics-hosted interpreter (pintg):
# graphics.c compiled with NOSTDWIN, which skips binding stdin/stdout to an
# automatic main window. The model does nothing until an openwin call, so the
# interpreter keeps its own console and gives the interpreted program a
# window. All other members are shared with the standard archive. Placed in
# source/graph so the interpreter's flavor module path selects it ahead of
# libs/graphics.a.
#
source/graph/graphics.a: $(LIBS)/graphics.a
	mkdir -p source/graph
	$(CC) $(CFLAGS) $(GRAPHCPP) -I$(AMI) -DNOSTDWIN \
		-o $(BUILD)/libs/graphics_blonde.o -c $(AMI)/x11/graphics.c
	rm -f source/graph/graphics.a
	ar rc source/graph/graphics.a $(BUILD)/libs/graphics_wrapper_asm.o \
		$(BUILD)/libs/graphics_wrapper.o $(BUILD)/libs/graphics_support.o \
		$(BUILD)/libs/graphics_blonde.o $(BUILD)/libs/graph_services.o \
		$(BUILD)/libs/graph_system_event.o $(BUILD)/libs/graph_config.o \
		$(BUILD)/libs/support.o

#
# Gnome widgets, the portable widget set drawn with the graphics API. It
# overrides the graphics widget stubs from a constructor and exports no
# symbols, so it cannot be pulled from an archive by an undefined reference;
# pc links it as an explicit object in windowed programs. Built with the same
# flags as graphics.o (STDIO_BYPASS: it prints to Ami-stdio FILEs).
#
# Plasma widgets, the same set in the Plasma look, is partially linked into
# the same object: each package installs itself from its constructor, and
# stands down for the other by the desktop the program finds itself on
# (XDG_CURRENT_DESKTOP). With only the Gnome package linked, a program on
# Plasma has no widgets at all, and stops at its first widget call.
#
# widget_base, the common support under the widget packages, is partially
# linked into the same object. pc places gnome_widgets.o after graphics.a on
# the link line, so an archive member it needed would already be passed over.
#
$(LIBS)/gnome_widgets.o: $(PASCALP6)/amitk/portable/gnome_widgets.c \
	$(PASCALP6)/amitk/portable/plasma_widgets.c \
	$(PASCALP6)/amitk/portable/widget_base.c
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/gnome_widgets.o -c $(PASCALP6)/amitk/portable/gnome_widgets.c
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/plasma_widgets.o -c $(PASCALP6)/amitk/portable/plasma_widgets.c
	$(CC) $(CFLAGS) $(GRAPHCPP) \
		-o $(BUILD)/libs/widget_base.o -c $(PASCALP6)/amitk/portable/widget_base.c
	$(CC) -r -nostdlib -o $(LIBS)/gnome_widgets.o \
		$(BUILD)/libs/gnome_widgets.o $(BUILD)/libs/plasma_widgets.o \
		$(BUILD)/libs/widget_base.o
endif

#
# Sound and network bindings. Unlike the I/O models, these live in the plain
# glibc stdio world (no STDIO_BYPASS): sound's API carries no files at all,
# and network's connection files are bridged into the Pascaline runtime at
# the descriptor level (network_support.c). Both archives bundle support.o
# for the string conversions, which are stdio-free and safe in either world.
# Sound bundles both synthesizer plugins (dump and fluidsynth). Sound reads
# its settings from the configuration file, so its archive also bundles
# config and the services config needs (as terminal and graphics do), built
# for the Ami stdio like services.a: a program that uses sound alone links
# no services.a. The static
# libasound and libfluidsynth are locally built and installed in
# /usr/local/lib by tools/staticdeps/build.sh (the distribution carries only
# their shared libraries); network's libssl/libcrypto ship with the
# distribution. pc adds the per-library link closures.
#
SNDNETCPP=$(CPPFLAGS64LE) -I$(AMIINC) -I$(LIBS)/source

ifneq ($(AMITK),)
$(LIBS)/sound.a: $(AMI)/sound.c $(AMI)/dumpsynthplug.c $(AMI)/fluidsynthplug.c \
	$(AMI)/services.c $(PASCALP6)/amitk/utils/config.c \
	$(LIBS)/source/sound_wrapper.asm \
	$(LIBS)/source/sound_wrapper.c \
	$(BUILD)/libs/support.o
	@echo
	@echo "Building sound..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/sound_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/sound_wrapper.asm
	$(CC) $(CFLAGS) $(SNDNETCPP) \
		-o $(BUILD)/libs/sound_wrapper.o -c $(LIBS)/source/sound_wrapper.c
	$(CC) $(CFLAGS) $(SNDNETCPP) \
		-o $(BUILD)/libs/sound.o -c $(AMI)/sound.c
	$(CC) $(CFLAGS) $(SNDNETCPP) \
		-o $(BUILD)/libs/dumpsynthplug.o -c $(AMI)/dumpsynthplug.c
	$(CC) $(CFLAGS) $(SNDNETCPP) \
		-o $(BUILD)/libs/fluidsynthplug.o -c $(AMI)/fluidsynthplug.c
	$(CC) $(CFLAGS) $(SERVCPP) \
		-o $(BUILD)/libs/sound_services.o -c $(AMI)/services.c
	$(CC) $(CFLAGS) $(SERVCPP) \
		-o $(BUILD)/libs/sound_config.o -c $(PASCALP6)/amitk/utils/config.c
	rm -f $(LIBS)/sound.a
	ar rc $(LIBS)/sound.a $(BUILD)/libs/sound_wrapper_asm.o \
		$(BUILD)/libs/sound_wrapper.o $(BUILD)/libs/sound.o \
		$(BUILD)/libs/dumpsynthplug.o $(BUILD)/libs/fluidsynthplug.o \
		$(BUILD)/libs/sound_services.o $(BUILD)/libs/sound_config.o \
		$(BUILD)/libs/support.o

$(LIBS)/network.a: $(AMI)/network.c \
	$(LIBS)/source/network_wrapper.asm \
	$(LIBS)/source/network_wrapper.c \
	$(LIBS)/source/network_support.c \
	$(BUILD)/libs/support.o
	@echo
	@echo "Building network..."
	@echo
	mkdir -p $(BUILD)/libs
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) -o $(BUILD)/libs/network_wrapper_asm.o \
		-c -x assembler $(LIBS)/source/network_wrapper.asm
	$(CC) $(CFLAGS) $(SNDNETCPP) \
		-o $(BUILD)/libs/network_wrapper.o -c $(LIBS)/source/network_wrapper.c
	$(CC) $(CFLAGS) $(SNDNETCPP) \
		-o $(BUILD)/libs/network_support.o -c $(LIBS)/source/network_support.c
	$(CC) $(CFLAGS) $(SNDNETCPP) \
		-o $(BUILD)/libs/network.o -c $(AMI)/network.c
	rm -f $(LIBS)/network.a
	ar rc $(LIBS)/network.a $(BUILD)/libs/network_wrapper_asm.o \
		$(BUILD)/libs/network_wrapper.o $(BUILD)/libs/network_support.o \
		$(BUILD)/libs/network.o $(BUILD)/libs/support.o
endif

#
# Without the amitk sources (release/source archives), the archives and
# objects above are used as committed. A missing one means the tree is
# incomplete (a git checkout without the products, or a truncated archive).
#
ifeq ($(AMITK),)
$(LIBS)/psystem.a $(LIBS)/services.a $(LIBS)/terminal.a $(LIBS)/windowc.a $(LIBS)/graphics.a \
source/graph/graphics.a $(LIBS)/gnome_widgets.o $(LIBS)/sound.a $(LIBS)/network.a \
$(LIBS)/tests/tcapture.a $(LIBS)/tests/tevent.a \
$(LIBS)/tests/gcapture.a $(LIBS)/tests/gevent.a:
	@test -f "$@" || { \
	  echo "*** Error: $@ is missing and the amitk (Petit-Ami) sources are not"; \
	  echo "*** present to build it. Releases ship these prebuilt; a git checkout"; \
	  echo "*** needs the amitk submodule (git submodule update --init)."; \
	  exit 1; }
endif

################################################################################
#
# Build programs in C
#

#
# Build cmach, an intermediate interpreter written in C.
#
# cmach is built with -DEXTERNALS so it hosts the Ami external models (services,
# sound and network -- the same external executor pint and pmach carry, emitted
# as C in source/cmach/extern.inc by tools/extgen/gencexec.py). Machine decks
# that call the external libraries therefore run under cmach. The native
# archives and their system-library closure are linked in; services.a routes its
# file I/O through the STDIO_BYPASS bridge cmach implements (psystem_libcrdfil/
# psystem_libcatcfil), backed by the ami stdio in psystem_stdio.o (produced by
# the psystem.a build).
#
# cmach is compiled through the Ami bypass stdio (-DSTDIO_BYPASS -I$(AMILIBC), so
# <stdio.h> resolves to amitk/libc/stdio.h), the same stdio world pmach's psystem
# is built in. This makes cmach's file table hold Ami-stdio files, so the model
# bindings -- which open connections as Ami files (network_support.c stdio_fdopen)
# and write through the Ami stdio -- interoperate with cmach exactly as they do
# with pmach. SEEK_* are supplied because the Ami stdio.h does not export them.
CMACHEXT=-DEXTERNALS -DSTDIO_BYPASS -I$(AMILIBC) -I$(AMIINC) \
	-DSEEK_SET=0 -DSEEK_CUR=1 -DSEEK_END=2
# The fluidsynth and dump synth backends self-register from constructors in
# sound.a's fluidsynthplug.o / dumpsynthplug.o. Nothing references their symbols,
# so an archive link drops both members (pc links the sound module's objects
# directly, so its constructors always run). Without them opensynthout finds no
# software synth and falls back to the raw ALSA sequencer -> no audio. Force both
# members in with -u (whole-archiving sound.a would instead duplicate the
# support.o that services.a already pulls).
CMACHSYNTH=-Wl,-u,getparamfluid -Wl,-u,getparamdump
# libasound links whole-archive (mirroring pc/pc.pas): ALSA's device plugins
# resolve through a registry populated by per-member constructors, so a member
# nothing references statically (e.g. the virtual rawmidi plugin) would be left
# out of the link and lose its registration -> "_snd_rawmidi_virtual_open is not
# defined inside [builtin]" at runtime.
# OpenSSL links statically (#661), so the linux interpreters do not depend on
# the OpenSSL soname of the host they run on: tools/openssllink.sh gives the
# static archives with the dependency set this host's OpenSSL needs (or, with
# a warning, the shared libraries if the static link cannot be made). It is
# expanded where used, so only the linux links run it.
SSLLIBS=$(shell CC=$(CC) $(PASCALP6)/tools/openssllink.sh)
CMACHEXTLIBS=$(CMACHSYNTH) $(LIBS)/services.a $(LIBS)/sound.a $(LIBS)/network.a $(PSYSTEM_STDIO) \
	$(SSLLIBS) -Wl,--whole-archive -lasound -Wl,--no-whole-archive -L/usr/local/lib -lfluidsynth -lglib-2.0 -lpcre2-8 -lstdc++ -lpthread -ldl -lm
CMACHDEPS=$(LIBS)/services.a $(LIBS)/sound.a $(LIBS)/network.a $(LIBS)/psystem.a
# A Mac host links its own archives (see the mac target): the sound model is
# the one of the system frameworks, with no synthesizer plugins to anchor.
ifeq ($(HOST),mac)
CMACHDEPS=$(LIBS)/mac/services.a $(LIBS)/mac/sound.a $(LIBS)/mac/network.a \
	$(LIBS)/mac/psystem.a
CMACHEXTLIBS=$(LIBS)/mac/services.a $(LIBS)/mac/sound.a $(LIBS)/mac/network.a \
	$(BUILD)/mac/psystem_stdio.o $(SSLLIBS) -framework CoreMIDI \
	-framework AudioToolbox -framework CoreFoundation -lpthread -lm
endif

cmach: bin/cmach
bin/cmach: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern.inc $(CMACHDEPS)
	@echo
	@echo "Building cmach..."
	@echo
	mkdir -p $(BUILD)
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) $(CMACHEXT) -o $(BUILD)/cmach64le \
		$(SOURCE)/cmach/cmach.c $(CMACHEXTLIBS)
	cp $(BUILD)/cmach64le $(PASCALP6)/bin/cmach

# Package-mode cmach objects: cmach.c compiled -DPACKAGE. The per-program deck is
# now a separate program_code.o that pc links against (rather than #included into
# cmach's store[]), so these are prebuilt once and shipped -- package mode needs
# no cmach source. Two builds mirror pc's two package paths: cmach_package.o hosts
# the Ami externals like the standalone cmach; cmach_package_min.o is the minimal
# glibc build for programs that use no externals.
$(BUILD)/cmach/cmach_package.o: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern.inc
	mkdir -p $(BUILD)/cmach
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) $(CMACHEXT) -DPACKAGE -DGPC=0 \
		-o $(BUILD)/cmach/cmach_package.o -c $(SOURCE)/cmach/cmach.c

$(BUILD)/cmach/cmach_package_min.o: $(SOURCE)/cmach/cmach.c
	mkdir -p $(BUILD)/cmach
	$(CC) $(CFLAGS) -DPACKAGE -DGPC=0 \
		-o $(BUILD)/cmach/cmach_package_min.o -c $(SOURCE)/cmach/cmach.c

# Windows x64 package objects. The same two builds as the native pair above,
# compiled with the win64 toolchain and the Ami non-bypass stdio (WIN_STDIO_INC),
# exactly as the standalone win64 cmach.exe is built -- so a windows package
# hosts file I/O identically to the tested cmach.exe. pc links these against the
# per-program deck plus cmach_stdio.o (the shared Ami stdio object below).
# cmach_package.o carries -DEXTERNALS (services/sound/network); the _min build
# omits it for programs that use no externals.
$(BUILD)/win64/cmach_stdio.o: $(AMILIBC)/stdio.c
	mkdir -p $(BUILD)/win64
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) $(WIN_STDIO_INC) \
		-o $(BUILD)/win64/cmach_stdio.o -c $(AMILIBC)/stdio.c

$(BUILD)/win64/cmach_package.o: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern.inc
	mkdir -p $(BUILD)/win64
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -DEXTERNALS $(WIN_STDIO_INC) -DPACKAGE -DGPC=0 \
		-o $(BUILD)/win64/cmach_package.o -c $(SOURCE)/cmach/cmach.c

$(BUILD)/win64/cmach_package_min.o: $(SOURCE)/cmach/cmach.c
	mkdir -p $(BUILD)/win64
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) $(WIN_STDIO_INC) -DPACKAGE -DGPC=0 \
		-o $(BUILD)/win64/cmach_package_min.o -c $(SOURCE)/cmach/cmach.c

# cmacht and cmachg are the terminal and graphics flavors of cmach, mirroring
# pmacht/pmachg: the same cmach.c built with -DTERMINAL / -DGRAPHICS so it hosts
# the terminal / graphics model too (the flavor selects extern_term.inc /
# extern_graph.inc). The flavor's native archive (terminal.a / graphics.a)
# replaces nothing -- it is added; graphics.a is the "blonde" archive that
# provides the terminal core too, so the graphics flavor links graphics.a (not
# terminal.a -- they share the ami_* core and cannot co-link).
cmacht: bin/cmacht
ifeq ($(HOST),windows)
# Windows host: build like the standalone win64 cmach.exe (the Ami
# non-bypass stdio and the win64 external archives), adding the terminal
# flavor: -DTERMINAL and the win64 terminal archive, which draws through
# GDI and uses the winmm joystick/timer calls (both in the lib set).
bin/cmacht: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern_term.inc \
		$(LIBS)/win64/services.a $(LIBS)/win64/terminal.a $(LIBS)/win64/sound.a \
		$(LIBS)/win64/network.a $(BUILD)/win64/cmach_stdio.o
	@echo
	@echo "Building cmacht (terminal flavor) for win64..."
	@echo
	mkdir -p $(WINCELL)/bin
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -DEXTERNALS -DTERMINAL $(WIN_STDIO_INC) \
		-o $(BUILD)/win64/cmacht.exe $(SOURCE)/cmach/cmach.c \
		$(BUILD)/win64/cmach_stdio.o \
		$(LIBS)/win64/terminal.a $(WINCMACHLIBS) -lgdi32
	cp $(BUILD)/win64/cmacht.exe $(PASCALP6)/bin/cmacht
	cp $(BUILD)/win64/cmacht.exe $(WINCELL)/bin/cmacht.exe
else ifeq ($(HOST),mac)
# Mac host: the Mac's archives (see the mac target) and frameworks. services
# is terminal's own copy, so services.a follows it for what is left.
bin/cmacht: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern_term.inc \
		$(CMACHDEPS) $(LIBS)/mac/terminal.a
	@echo
	@echo "Building cmacht (terminal flavor) for the mac..."
	@echo
	mkdir -p $(BUILD)
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) $(CMACHEXT) -DTERMINAL -o $(BUILD)/cmacht64le \
		$(SOURCE)/cmach/cmach.c $(LIBS)/mac/terminal.a $(CMACHEXTLIBS) \
		-framework IOKit
	cp $(BUILD)/cmacht64le $(PASCALP6)/bin/cmacht
else
bin/cmacht: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern_term.inc \
		$(LIBS)/services.a $(LIBS)/terminal.a $(LIBS)/sound.a $(LIBS)/network.a \
		$(LIBS)/psystem.a
	@echo
	@echo "Building cmacht (terminal flavor)..."
	@echo
	mkdir -p $(BUILD)
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) $(CMACHEXT) -DTERMINAL -o $(BUILD)/cmacht64le \
		$(SOURCE)/cmach/cmach.c $(CMACHSYNTH) \
		$(LIBS)/services.a $(LIBS)/terminal.a $(LIBS)/sound.a $(LIBS)/network.a \
		$(PSYSTEM_STDIO) $(SSLLIBS) -Wl,--whole-archive -lasound -Wl,--no-whole-archive -L/usr/local/lib -lfluidsynth -lglib-2.0 -lpcre2-8 -lstdc++ -lpthread -ldl -lm
	cp $(BUILD)/cmacht64le $(PASCALP6)/bin/cmacht
endif

cmachg: bin/cmachg
# cmachg hosts a graphics window over the interpreted program like pmachg/pintg,
# so it links the "blonde" graphics archive (source/graph/graphics.a, graphics.c
# built -DNOSTDWIN). That archive skips binding stdin/stdout to an automatic main
# window at startup; the interpreter keeps its console and vmhost opens the
# program's window via openwin. The standard libs/graphics.a auto-creates a main
# window at init, which collides with vmhost's openwin and hangs.
ifeq ($(HOST),windows)
# Windows host: like the win64 cmacht above but -DGRAPHICS with the win64
# "blonde" graphics archive (source/graph/win64). The portable widget
# package (gnome_widgets) is not linked on windows (native widgets); GDI
# and the common dialogs take the place of the X11 closure.
bin/cmachg: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern_graph.inc \
		$(LIBS)/win64/services.a source/graph/win64/graphics.a \
		$(LIBS)/win64/sound.a $(LIBS)/win64/network.a $(BUILD)/win64/cmach_stdio.o
	@echo
	@echo "Building cmachg (graphics flavor) for win64..."
	@echo
	mkdir -p $(WINCELL)/bin
	$(WINCC) $(WINCFLAGS) $(CPPFLAGS64LE) -DEXTERNALS -DGRAPHICS $(WIN_STDIO_INC) \
		-o $(BUILD)/win64/cmachg.exe $(SOURCE)/cmach/cmach.c \
		$(BUILD)/win64/cmach_stdio.o \
		source/graph/win64/graphics.a $(WINCMACHLIBS) -lgdi32 -lcomdlg32
	cp $(BUILD)/win64/cmachg.exe $(PASCALP6)/bin/cmachg
	cp $(BUILD)/win64/cmachg.exe $(WINCELL)/bin/cmachg.exe
else ifeq ($(HOST),mac)
# Mac host: the graphics archive without the standard window, the widgets
# and the frameworks of the Mac graphics model.
bin/cmachg: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern_graph.inc \
		$(CMACHDEPS) $(LIBS)/mac/graphics.a $(LIBS)/mac/gnome_widgets.o
	@echo
	@echo "Building cmachg (graphics flavor) for the mac..."
	@echo
	mkdir -p $(BUILD)
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) $(CMACHEXT) -DGRAPHICS -o $(BUILD)/cmachg64le \
		$(SOURCE)/cmach/cmach.c $(LIBS)/mac/graphics_blonde.a \
		$(LIBS)/mac/gnome_widgets.o $(CMACHEXTLIBS) \
		-framework Cocoa -framework CoreGraphics -framework CoreText \
		-framework ImageIO -framework QuartzCore -framework IOKit
	cp $(BUILD)/cmachg64le $(PASCALP6)/bin/cmachg
else
bin/cmachg: $(SOURCE)/cmach/cmach.c $(SOURCE)/cmach/extern_graph.inc \
		$(LIBS)/services.a source/graph/graphics.a $(LIBS)/gnome_widgets.o \
		$(LIBS)/sound.a $(LIBS)/network.a $(LIBS)/psystem.a
	@echo
	@echo "Building cmachg (graphics flavor)..."
	@echo
	mkdir -p $(BUILD)
	$(CC) $(CFLAGS) $(CPPFLAGS64LE) $(CMACHEXT) -DGRAPHICS -o $(BUILD)/cmachg64le \
		$(SOURCE)/cmach/cmach.c $(CMACHSYNTH) \
		-Wl,--start-group \
		$(LIBS)/services.a source/graph/graphics.a $(LIBS)/gnome_widgets.o \
		$(LIBS)/sound.a $(LIBS)/network.a $(PSYSTEM_STDIO) \
		$(SSLLIBS) -Wl,--whole-archive -lasound -Wl,--no-whole-archive -L/usr/local/lib -lfluidsynth -lglib-2.0 -lpcre2-8 -lstdc++ -lpthread -ldl -lm \
		-lfontconfig -lfreetype -lXtst -lXi -lXfixes -lXext -lX11 -lpng -lz -lbz2 \
		-lbrotlidec -lbrotlicommon -lexpat -luuid -lxcb -lXau -lXdmcp \
		-Wl,--end-group
	cp $(BUILD)/cmachg64le $(PASCALP6)/bin/cmachg
endif

#
# Build testviewer, the Ami viewer of test output: it walks the frames of a
# screen test's listing or standard, the text pages of the character tests
# (libs/tests/results/<model>/<test>.lst, libs/tests/compare/<test>.cmp) and
# the PNG streams of the picture tests alike. It is the Linux viewer of the
# amitk tree, which needs only X11 and libpng, built where both that source
# and a Linux host are present (see TESTVIEWER, above the all target).
#
testviewer: bin/testviewer
bin/testviewer: $(PASCALP6)/amitk/linux/testviewer.c
	@echo
	@echo "Building testviewer..."
	@echo
	mkdir -p $(BUILD)
	$(CC) -g3 -o $(BUILD)/testviewer $(PASCALP6)/amitk/linux/testviewer.c \
		-lX11 -lpng
	cp $(BUILD)/testviewer $(PASCALP6)/bin/testviewer

#
# Build spew, an automated test facillity.
#
spew: bin/spew
bin/spew: $(SOURCE)/spew.c
	@echo
	@echo "Building spew..."
	@echo
	mkdir -p $(BUILD)
	$(CC) $(CFLAGS) -o $(BUILD)/spew $(SOURCE)/spew.c
	cp $(BUILD)/spew $(PASCALP6)/bin/spew

#
# Snapshot the working binaries and libraries into the running host's
# directory in the hosts tree. The Pascal-built tools (pcom, pgen, pint and
# friends) are built with pc, not this makefile, so this is how they enter
# the hosts tree; the C-built products are copied as well, giving a complete
# restorable set. This is the only path into the hosts tree: on linux the
# destination is the glibc leaf the finished products belong in (see
# HOSTLEAF), which is only known once they are all built. The configure
# script performs the reverse restore. Run after a clean regression, before
# committing.
#
HOSTBINS=cmach cmacht cmachg dif genobj hashtabr hashtabs parser passym pc \
	pcom pcom32 pgen pgen_amd64 pgen_arm64 pgen_llvm pgen_llvm32 pint pintt pintg \
	pmach pmacht \
	pmachg spew \
	find_getpgm graphics_test netprobe network_test \
	services_test services_test1 sndprobe sound_test strings_test \
	terminal_test widget_test widget_testc window_test window_testc \
	backgammon breakout checkers chess conquest defenders pong
HOSTLIBS=main.o parse.o psystem.a services.a strings.o terminal.a windowc.a graphics.a \
	sound.a network.a gnome_widgets.o
# psystem with undefined checking (psystem_chk.a) is carried where the host
# builds it (see hostinstall)
# the LLVM target's entry object and prebuilt library modules (libs/llvm)
HOSTLLVMLIBS=main.o parse.o strings.o

hostinstall:
	mkdir -p $(HOSTCELL)/bin $(HOSTCELL)/libs $(HOSTCELL)/libs/llvm
	for f in $(HOSTBINS); do cp bin/$$f $(HOSTCELL)/bin; done
	for f in $(HOSTLIBS); do cp libs/$$f $(HOSTCELL)/libs; done
	if [ -f libs/psystem_chk.a ]; then cp libs/psystem_chk.a $(HOSTCELL)/libs; fi
	for f in $(HOSTLLVMLIBS); do \
		if [ -f libs/llvm/$$f ]; then cp libs/llvm/$$f $(HOSTCELL)/libs/llvm; fi; done

#
# Report the detected host characteristics.
#
whathost:
	@echo "host: $(HOST) arch: $(ARCH) bits: $(BITS) leaf: $(HOSTLEAF) -> $(HOSTCELL)"

clean:
	find . -name "*.pint" -type f -delete
	find . -name "*.out" -type f -delete
	find . -name "*.lst" -type f -delete
	find . -name "*.obj" -type f -delete
	find . -name "*.sym" -type f -delete
	find . -name "*.int" -type f -delete
	find . -name "*.dif" -type f -delete
	find . -name "*.err" -type f -delete
	find . -name "*.ecd" -type f -delete
	find . -name "*.tmp" -type f -delete
	find . -name "prd" -type f -delete
	find . -name "prr" -type f -delete
	find . -name "temp" -type f -delete
	find . -name "tmp" -type f -delete
	find . -name "*~" -type f -delete
	find . -name "*.diflst" -type f -delete
	find . -name "*.ecdlst" -type f -delete
	find . -name "*.nocerr" -type f -delete
	find . -name "*.noerr" -type f -delete
	find . -name "*.norerr" -type f -delete
	find . -name "*.p2" -type f -delete
	find . -name "*.p4" -type f -delete
	find . -name "*.p5" -type f -delete
	find . -name "*.p6" -type f -delete
	find . -name "*.p6o" -type f -delete
	find . -name "*.mpp.pas" -type f -delete
	find . -name "*.s" -type f -delete
	find . -name "*.ll" -type f -delete
	
help:
	@echo
	@echo Make targets:
	@echo
	@echo "all           Make all native C-built components (default on unix hosts)."
	@echo
	@echo "win64         Make the Windows x64 runtime components (cross compiled"
	@echo "              via mingw-w64 on non-Windows hosts)."
	@echo
	@echo "arm64         Make the arm64 linux runtime components (cross compiled"
	@echo "              via the aarch64 toolchain on other hosts)."
	@echo
	@echo "cmach         Make cmach, the stand-alone interpreter written in C."
	@echo
	@echo "spew          Make spew, a fault generator test program."
	@echo
	@echo "hostinstall   Snapshot the working bin and libs into the hosts tree"
	@echo "              directory for this host (run after a clean regression)."
	@echo
	@echo "whathost      Report the detected host, architecture and bit length."
	@echo
	@echo "clean         Clean intermediate/temp files from tree."
	@echo
