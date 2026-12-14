#!/usr/bin/env bash
# Test what the enumeration model does with subset_of that the Ada and
# Python tests cannot see: the descriptions a subset takes from the
# enumeration it is a subset of, and the models it must refuse.
set -e

# Keep redo target output empty; send all logs to stderr.
exec 1>&2

echo "Testing the descriptions of enumeration subsets..."

# Expect the literal of the enumeration package in the generated
# specification to carry the given description.
expect_description () {
    local spec=$1
    local package=$2
    local literal=$3
    local description=$4
    if sed -n "/^   package $package is/,/^   end $package;/p" "$spec" \
        | grep -Eq "^ +$literal,? +-- $description\$"; then
        echo "  PASS: $package.$literal is described: $description"
    else
        echo "  FAIL: $package.$literal is not described: $description"
        exit 1
    fi
}

redo-ifchange ../build/src/test_enums.ads ../build/src/test_subset_enums.ads
# A literal with no description takes the one it has in the enumeration the
# subset is a subset of, and a literal with one keeps its own:
expect_description ../build/src/test_enums.ads Second_Enum_Subset Yellow "Yellow state."
expect_description ../build/src/test_enums.ads Second_Enum_Subset Off "Off state."
expect_description ../build/src/test_enums.ads Second_Enum_Subset Hola "Hola state, as the subset describes it."
# A subset of a subset takes them from that subset, its own one included:
expect_description ../build/src/test_enums.ads Second_Enum_Subset_Subset Yellow "Yellow state."
expect_description ../build/src/test_enums.ads Second_Enum_Subset_Subset Hola "Hola state, as the subset describes it."
# A subset of an enumeration of another suite takes them the same way:
expect_description ../build/src/test_subset_enums.ads On_Off On "On state."
expect_description ../build/src/test_subset_enums.ads On_Off Off "Off state."

echo "Testing that invalid enumeration subsets do not generate..."

# Build the specification of the named model and expect the generator to
# refuse it with the given text in its message.
expect_failure () {
    local model=$1
    local expected=$2
    local log
    echo "  Building $model (expect failure)..."
    if log=$(cd should_not_build && redo build/src/$model.ads 2>&1); then
        echo "  FAIL: $model generated but should have failed!"
        exit 1
    elif ! echo "$log" | grep -q "$expected"; then
        echo "  FAIL: $model failed without the message '$expected':"
        echo "$log"
        exit 1
    else
        echo "  PASS: $model was refused: $expected"
    fi
}

expect_failure subset_unknown_literal "are not literals of"
expect_failure subset_literal_of_grandparent "are not literals of"
expect_failure subset_literal_value "cannot have a value"
expect_failure subset_first_literal_value "cannot have a value"
expect_failure subset_defined_first "not an enum defined before it"
expect_failure subset_own_suite_name "not an enum defined before it"
expect_failure subset_unknown_suite "No enum model"

echo "Enumeration subset model tests passed."
