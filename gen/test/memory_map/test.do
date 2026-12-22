#!/usr/bin/env bash
# Test that the valid memory maps generate and compile successfully, with their
# items at the expected addresses, and that the invalid memory maps fail.
set -e

# Keep redo target output empty; send all logs to stderr.
exec 1>&2

# Build the object for a memory map (not just source generation) so the
# Compile_Time_Error pragmas are checked.
expect_success() {
    echo "  Building $1 object (expect success)..."
    redo build/obj/Linux_Test/$1.o
    echo "  PASS: $1 object built successfully."
}

# Check that a generated memory map places an item at an address.
expect_address() {
    if grep -q "^   $2_Offset : constant Unsigned_32 := 16#$3#;" build/src/$1.ads; then
        echo "  PASS: $1 places $2 at 0x$3."
    else
        echo "  FAIL: $1 does not place $2 at 0x$3!"
        exit 1
    fi
}

# Check that the layout comment of a generated memory map has a line, given as
# an extended regular expression.
expect_layout() {
    if grep -qE "^   -- +$2\$" build/src/$1.ads; then
        echo "  PASS: $1 layout has '$2'."
    else
        echo "  FAIL: $1 layout does not have '$2'!"
        exit 1
    fi
}

# Build the HTML and LaTeX documentation of a memory map.
expect_docs() {
    echo "  Building $1 documentation (expect success)..."
    redo build/html/$1.html build/tex/$1.tex
    echo "  PASS: $1 documentation built successfully."
}

# Check that a memory map fails to build, and that it fails for the expected reason.
expect_failure() {
    echo "  Building $1 object (expect failure)..."
    if output=$(redo build/obj/Linux_Test/$1.o 2>&1); then
        echo "  FAIL: $1 object built but should have failed!"
        exit 1
    elif echo "$output" | grep -q "$2"; then
        echo "  PASS: $1 correctly failed to build."
    else
        echo "  FAIL: $1 failed to build, but not with the expected error '$2':"
        echo "$output"
        exit 1
    fi
}

echo "Testing memory map generation..."

cd should_build
# A memory map that only names its items lays them out one after another.
expect_success valid_memory_map
expect_address valid_memory_map Full_Width_Record 01000000
expect_address valid_memory_map Full_Width_Nested 01000007

# A memory map that places packed items using alignment and reserved sizes.
expect_success placed_memory_map
expect_address placed_memory_map First 03000000
expect_address placed_memory_map Second 03000008
expect_address placed_memory_map Third 03000018
expect_address placed_memory_map Wide 03000040
expect_address placed_memory_map Unaligned 03000048
expect_address placed_memory_map Final 03000050
expect_layout placed_memory_map "0x03000007 - 0x03000007  \\(alignment gap\\) +1 byte, so that Second starts on a multiple of 4 bytes"
expect_layout placed_memory_map "0x03000008 - 0x03000017  Second +16 bytes reserved, 7 used, 9 unused"
expect_layout placed_memory_map "0x0300001F - 0x0300003F  \\(alignment gap\\) +33 bytes, so that Wide starts on a multiple of 64 bytes"
expect_layout placed_memory_map "Items reserve 221 bytes, and 178 of them are unused. Alignment gaps take 35 bytes, and 0 bytes are free after the last item."
expect_docs placed_memory_map

# A memory map that holds byte arrays.
expect_success byte_array_memory_map
expect_address byte_array_memory_map Raw 05000000
expect_address byte_array_memory_map Single 0500000A
expect_address byte_array_memory_map Sized_By_Constant 0500000C
expect_address byte_array_memory_map Sized_By_Compiler 05000020
expect_layout byte_array_memory_map "0x05000020 - 0x0500002F  Sized_By_Compiler +16 bytes reserved, Compiler_Sized.T'Object_Size / 8 used, which only the compiler knows"
expect_layout byte_array_memory_map "0x05000030 - 0x0500003F  \\(free\\) +16 bytes"
expect_docs byte_array_memory_map
cd ..

cd should_not_build
# Item names and types:
expect_failure duplicate_name_memory_map "cannot contain duplicate item name"
expect_failure not_packed_memory_map "Items must be packed types or"
expect_failure invalid_memory_map "contains bit-constrained fields"
# Byte array lengths:
expect_failure missing_length_memory_map "must specify a 'length'"
expect_failure length_on_packed_memory_map "A 'length' is only allowed"
expect_failure float_length_memory_map "Item length must be an integer or an Ada expression"
expect_failure zero_length_memory_map "Item length must be at least 1 byte"
# Reserved sizes:
expect_failure missing_reserved_size_memory_map "must specify a 'reserved_size'"
expect_failure small_reserved_size_memory_map "is too small to hold type"
expect_failure large_compiler_sized_memory_map "does not fit in the 4 bytes reserved"
# Alignment:
expect_failure map_alignment_not_power_of_two_memory_map "Memory map alignment must be a power of two"
expect_failure alignment_not_power_of_two_memory_map "Item alignment must be a power of two"
# The memory map region:
expect_failure overrun_memory_map "does not fit in the memory map region"
cd ..

echo "Memory map tests passed."
