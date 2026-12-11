#**************************************************************************
#*                                                                        *
#*                                 OCaml                                  *
#*                                                                        *
#*            Xavier Leroy, projet Cristal, INRIA Rocquencourt            *
#*                                                                        *
#*   Copyright 1999 Institut National de Recherche en Informatique et     *
#*     en Automatique.                                                    *
#*                                                                        *
#*   All rights reserved.  This file is distributed under the terms of    *
#*   the GNU Lesser General Public License version 2.1, with the          *
#*   special exception on linking described in the file LICENSE.          *
#*                                                                        *
#**************************************************************************

# Makefile for the runtime events library

LIBNAME=runtime_events
CLIBNAME=camlruntime_events
CAMLOBJS=runtime_events.cmo
C_SOURCES=runtime_events_consumer.c
HEADERS=caml/runtime_events_consumer.h

include ../Makefile.otherlibs.common
runtime_events.cmo: runtime_events.cmi
runtime_events.cmx: runtime_events.cmi

.PHONY: depend
depend:
	$(OCAMLRUN) $(ROOTDIR)/boot/ocamlc -depend -slash *.mli *.ml > .depend

.PHONY: .depend
include .depend

.PHONY: check
check:
	sed -n -e '/ev_lifecycle;/,/ev_runtime_counter/s/.*\(EV_.*\),.*/\1/p' \
	    <../../runtime/caml/runtime_events.h >tmp-check-events-1
	sed -n -e '/runtime_phase/,/lifecycle/s/.*\(EV_.*\).*/\1/p' \
	    <runtime_events.mli >tmp-check-events-2
	sed -n -e '/runtime_counter/,/runtime_phase/s/.*|.*\(EV_.*\).*/\1/p' \
	    <runtime_events.mli >>tmp-check-events-2
	diff -u tmp-check-events-1 tmp-check-events-2
	rm -f tmp-check-events-1 tmp-check-events-2

clean::
	rm -f tmp-check-events-1 tmp-check-events-2
