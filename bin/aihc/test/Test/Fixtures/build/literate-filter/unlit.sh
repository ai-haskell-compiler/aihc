#!/bin/sh
# GHC runs the unlit program with the arguments: -h LABEL INPUT OUTPUT.
# This program keeps the lines between two "~~~" lines.
# Each other line becomes empty, so the line numbers do not change.
awk '/^~~~/ { inside = !inside; print ""; next } { print (inside ? $0 : "") }' "$3" >"$4"
