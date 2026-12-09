#!/bin/sh
set -eu

conjure validate-solution --essence=model.essence --solution=valid.solution
echo 'Accepted equivalent empty indices'

if error=$(conjure validate-solution --essence=nonempty.essence --solution=valid.solution 2>&1); then
    exit 1
fi
printf '%s\n' "$error" | grep -F 'The indices do not match between the value and the domain.'
