#!/bin/sh
# Regenerates doc/en/language/typerules.rst from the Lean model.
#
# usage: lean/gen-doc.sh
#
# The page is written by elaborating lean/docgen/Rules.lean, which reads the
# typing and evaluation rules out of the model. Run this after changing a rule
# and commit the result; CI fails if the checked-in page is out of date.
set -eu
cd "$(dirname "$0")"
lake build HobbesCore
HOBBES_TYPERULES_OUT="$(pwd)/../doc/en/language/typerules.rst" lake env lean docgen/Rules.lean
