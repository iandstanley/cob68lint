# Makefile for cob68lint (Linux / FreeBSD / macOS)
# Use 'gmake' on FreeBSD or 'make' on Linux/macOS

COBC      ?= cobc
COBCFLAGS ?= -x -std=mvs-strict -O2 -I.
PREFIX    ?= /usr/local
BINDIR     = $(PREFIX)/bin
INSTALL   ?= install

TARGET     = cob68lint
SRCS       = cob68lint.cbl \
             ikfdiag.cbl \
             ikfph1.cbl \
             ikfph2.cbl \
             ikfph3.cbl \
             ikfph4.cbl \
             ikfph5.cbl

CPYS       = ikfcomm.cpy \
             ikferrs.cpy \
             ikfhints.cpy

.PHONY: all install uninstall clean

all: $(TARGET)

$(TARGET): $(SRCS) $(CPYS)
	$(COBC) $(COBCFLAGS) -o $(TARGET) $(SRCS)

install: $(TARGET)
	$(INSTALL) -d $(DESTDIR)$(BINDIR)
	$(INSTALL) -m 0755 $(TARGET) $(DESTDIR)$(BINDIR)/$(TARGET)

uninstall:
	rm -f $(DESTDIR)$(BINDIR)/$(TARGET)

clean:
	rm -f $(TARGET) *.o *.so *.dll *.exe
