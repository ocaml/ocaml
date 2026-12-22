#!/bin/sh
#**************************************************************************
#*                                                                        *
#*                                 OCaml                                  *
#*                                                                        *
#*                             Antonin Decimo                             *
#*                                                                        *
#*   Copyright 2026 Institut National de Recherche en Informatique et     *
#*     en Automatique.                                                    *
#*                                                                        *
#*   All rights reserved.  This file is distributed under the terms of    *
#*   the GNU Lesser General Public License version 2.1, with the          *
#*   special exception on linking described in the file LICENSE.          *
#*                                                                        *
#**************************************************************************

# Run ./configure with the given arguments. If it fails, display the content
# of config.log before exiting with configure's exit status.

status=0
./configure "$@" || status=$?

if [ "$status" -ne 0 ]; then
  # Disable tracing (if any) so that it does not pollute the output
  set +x
  # Output can be a little unpredictable in CI logs: ensure that the fold is
  # definitely on a new line
  echo
  if [ ! -f config.log ]; then
    echo "configure failed with exit status $status (no config.log)"
    exit "$status"
  fi
  lines=$(($(wc -l < config.log)))
  if [ "${GITHUB_ACTIONS:-}" = 'true' ]; then
    header="::group::config.log content ($lines lines)"
    trailer='::endgroup::'
  else
    header="======== config.log content ($lines lines) ========"
    trailer='======== end of config.log ========'
  fi
  echo "$header"
  cat config.log
  echo "$trailer"
  exit "$status"
fi
