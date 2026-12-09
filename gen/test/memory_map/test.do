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

# A memory map that places packed items using addresses, alignment, reserved sizes, and padding.
expect_success placed_memory_map
expect_address placed_memory_map First 03000000
expect_address placed_memory_map Second 03000008
expect_address placed_memory_map Third 03000020
expect_address placed_memory_map Early 03000040
expect_address placed_memory_map Pinned 03000080
expect_address placed_memory_map Unaligned 03000088
expect_address placed_memory_map Final 030000F9

# A memory map that holds byte arrays.
expect_success byte_array_memory_map
expect_address byte_array_memory_map Raw 05000000
expect_address byte_array_memory_map Single 0500000A
expect_address byte_array_memory_map Sized_By_Constant 0500000C
expect_address byte_array_memory_map Sized_By_Compiler 05000020
cd ..

cd should_not_build
expect_failure invalid_memory_map "contains bit-constrained fields"
expect_failure overlapping_memory_map "overlaps item"
expect_failure padding_memory_map "is in the padding of item"
expect_failure overrun_memory_map "does not fit in the memory map region"
expect_failure underrun_memory_map "does not fit in the memory map region"
expect_failure padding_overrun_memory_map "Item padding ("
expect_failure misaligned_memory_map "is not a multiple of its alignment"
expect_failure map_alignment_not_power_of_two_memory_map "Memory map alignment must be a power of two"
expect_failure alignment_not_power_of_two_memory_map "Item alignment must be a power of two"
expect_failure small_reserved_size_memory_map "is too small to hold type"
expect_failure not_packed_memory_map "Items must be packed types or"
expect_failure missing_length_memory_map "must specify a 'length'"
expect_failure length_on_packed_memory_map "A 'length' is only allowed"
expect_failure missing_reserved_size_memory_map "must specify a 'reserved_size'"
expect_failure large_byte_array_memory_map "does not fit in the 12 bytes reserved"
expect_failure large_compiler_sized_memory_map "does not fit in the 4 bytes reserved"
expect_failure negative_padding_memory_map "Item padding must not be negative"
expect_failure zero_alignment_memory_map "Item alignment must be a power of two"
expect_failure zero_map_alignment_memory_map "Memory map alignment must be a power of two"
expect_failure float_length_memory_map "Item length must be an integer or an Ada expression"
expect_failure zero_length_memory_map "Item length must be at least 1 byte"
expect_failure zero_reserved_size_memory_map "Item reserved_size must be at least 1 byte"
cd ..

echo "Memory map tests passed."
