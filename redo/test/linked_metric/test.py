#!/usr/bin/env python3

# Unit test for redo/util/linked_metric.py, which finds the subprogram bodies
# that the linker removed from an executable. The first part checks the
# parsing of the line table of an executable against hand written tables. The
# second part builds a small program with unused sections removed, runs
# gnatmetric on its sources, and checks which bodies are found to be linked.
import os
import shutil
import subprocess
import sys
import tempfile

from util import linked_metric


def println(strn=""):
    sys.stderr.write(strn + "\n")


failures = []


def check(name, actual, expected):
    if actual == expected:
        println("PASS: " + name)
    else:
        println("FAIL: " + name)
        println("   expected: " + repr(expected))
        println("   actual:   " + repr(actual))
        failures.append(name)


# A line table as printed by "readelf -W --debug-dump=decodedline". The
# sequence for lines 20 to 22 of example.adb was removed by the linker, so it
# starts at address zero. Its later rows have addresses that are not zero.
line_table = """
Contents of the .debug_line section:

CU: /src/example.adb:
File name                        Line number    Starting address    View    Stmt
example.adb                               10          0x80000000               x
example.adb                               11          0x80000008               x
example.ads                                7          0x80000010               x
example.adb                               12          0x80000014               x
example.adb                                -          0x80000020

example.adb                               20                   0               x
example.adb                               21                 0x8       1       x
example.adb                               22                0x10               x
example.adb                                -                0x18

example.adb                               30          0x80000020               x
example.adb                                -          0x80000030
"""

check(
    "lines of a sequence at address zero are not linked",
    linked_metric.parse_linked_lines(line_table.splitlines()),
    {"example.adb": {10, 11, 12, 30}, "example.ads": {7}},
)
check("no linked lines in an empty line table", linked_metric.parse_linked_lines([]), {})

# A package where Area is called and Perimeter, Double, and Reset are not.
sources = {
    "shapes.ads": """package Shapes is
   type Length is range 0 .. 1000;
   function Area (Width, Height : in Length) return Natural;
   function Perimeter (Width : in Length; Height : in Length) return Natural;
   function Double (Value : in Length) return Natural is (Natural (Value) * 2);
   procedure Reset (Value : out Length);
end Shapes;
""",
    "shapes.adb": """package body Shapes is
   function Area (Width, Height : in Length) return Natural is
   begin
      return Natural (Width) * Natural (Height);
   end Area;

   function Perimeter (Width : in Length; Height : in Length) return Natural is
   begin
      return 2 * (Natural (Width) + Natural (Height));
   end Perimeter;

   procedure Reset (Value : out Length) is
   begin
      Value := 0;
   end Reset;
end Shapes;
""",
    "main.adb": """with Ada.Command_Line;
with Ada.Text_IO;
with Shapes;
procedure Main is
   Side : constant Shapes.Length := Shapes.Length (Ada.Command_Line.Argument_Count + 3);
begin
   Ada.Text_IO.Put_Line (Natural'Image (Shapes.Area (Side, Side)));
end Main;
""",
}


def run(args, cwd):
    result = subprocess.run(args, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode != 0:
        println(" ".join(args) + " failed:")
        println(result.stdout)
        sys.exit(1)


directory = tempfile.mkdtemp()
try:
    for name, text in sources.items():
        with open(os.path.join(directory, name), "w") as f:
            f.write(text)
    elf_file = os.path.join(directory, "main")
    xml_file = os.path.join(directory, "metrics.xml")

    # Put each subprogram in its own section and have the linker remove the
    # sections that are not used, with debug information.
    run(
        ["gnatmake", "-q", "-g", "-ffunction-sections", "-fdata-sections", "main.adb",
         "-largs", "-Wl,--gc-sections"],
        directory,
    )
    run(
        ["gnatmetric", "-q", "--no-text-output", "--generate-xml-output", "--xml-file-name=" + xml_file]
        + sorted(sources),
        directory,
    )

    linked = linked_metric.load_linked_lines(elf_file)
    metrics = {
        os.path.basename(m.source): m for m in linked_metric.load_source_metrics(xml_file, linked)
    }
    check("metrics for each source", sorted(metrics), sorted(sources))

    # Double is the only body in the specification. It has one code line and
    # two of the 11 logical SLOC. The declarations of Perimeter and Reset are
    # still counted.
    spec = metrics["shapes.ads"]
    check(
        "specification metrics",
        (spec.code_lines, spec.not_linked_code_lines, spec.logical_sloc, spec.not_linked_logical_sloc),
        (7, 1, 11, 2),
    )
    check(
        "specification bodies that are not linked",
        spec.not_linked,
        [spec.source + ":5: Double (expression function)"],
    )

    # Perimeter and Reset are four code lines each, and four and three of the
    # 11 logical SLOC.
    body = metrics["shapes.adb"]
    check(
        "body metrics",
        (body.code_lines, body.not_linked_code_lines, body.logical_sloc, body.not_linked_logical_sloc),
        (14, 8, 11, 7),
    )
    check(
        "bodies that are not linked",
        body.not_linked,
        [body.source + ":7: Perimeter (function body)", body.source + ":12: Reset (procedure body)"],
    )
    check("the main procedure is linked", metrics["main.adb"].not_linked, [])

    # An executable without debug information has no line table.
    run(["strip", "--strip-debug", elf_file], directory)
    check("no linked lines without debug information", linked_metric.load_linked_lines(elf_file), {})
    check("no linked lines for a missing file", linked_metric.load_linked_lines(elf_file + ".missing"), {})
finally:
    shutil.rmtree(directory)

if failures:
    println(str(len(failures)) + " check(s) FAILED.")
    sys.exit(1)
println("All checks passed.")
