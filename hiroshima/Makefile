# Cross-compiles with MinGW-w64 (package gcc-mingw-w64-i686).
CC      = i686-w64-mingw32-gcc
# min-pagesize=0: GCC otherwise takes the TEB read at fs:0 for a null pointer.
CFLAGS  = --param=min-pagesize=0 -O2 -Wall -Wextra -Werror -D_WIN32_WINNT=0x0502 -fno-stack-protector -mno-sse
LDFLAGS = -nostdlib -s -Wl,--disable-dynamicbase \
          -Wl,--major-os-version=5,--minor-os-version=2 \
          -Wl,--major-subsystem-version=5,--minor-subsystem-version=2
OUT     = build

all: $(OUT)/xbeload.exe $(OUT)/hello.xbe

$(OUT):
	mkdir -p $@

$(OUT)/libntdllc.a: ntdll.def | $(OUT)
	i686-w64-mingw32-dlltool -d $< -l $@

$(OUT)/hiroshima.dll: hiroshima.c layout.h xboxkrnl_names.h $(OUT)/libntdllc.a | $(OUT)
	$(CC) $(CFLAGS) $(LDFLAGS) -shared -Wl,-e,_DllMain@12 \
	    -Wl,--out-implib,$(OUT)/libhiroshima.a -o $@ $< -lkernel32 -lntdll $(OUT)/libntdllc.a

$(OUT)/xbeload.exe: xbeload.c layout.h $(OUT)/hiroshima.dll
	$(CC) $(CFLAGS) $(LDFLAGS) -mconsole -Wl,-e,_Start@0 -Wl,--image-base=0x10000 \
	    -o $@ $< $(OUT)/libhiroshima.a

$(OUT)/%.xbe: tests/%.c tests/pe2xbe.py | $(OUT)
	$(CC) $(CFLAGS) -nostdlib -s -Wl,--disable-dynamicbase -Wl,-e,_start \
	    -Wl,--image-base=0x10000 -o $(OUT)/$*.pe $<
	python3 tests/pe2xbe.py $(OUT)/$*.pe $@

test: all $(OUT)/missing.xbe $(OUT)/privileged.xbe
	python3 tests/run.py $(OUT)

clean:
	rm -rf $(OUT)

.PHONY: all test clean
