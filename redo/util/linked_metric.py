import os.path
import xml.etree.ElementTree
from util import shell

# This module finds the subprogram bodies that the linker removed from an
# executable, so that metrics can be reported without them.
#
# It needs two things. The line table in the debug information of the
# executable says which source lines have machine code in it, and the XML
# output of gnatmetric gives the lines and metrics of each subprogram body.
# A body is linked if any of its lines has machine code. Because the line
# table refers to source lines, a generic body is linked if any instance of
# it is.

# The gnatmetric unit kinds that hold code of their own:
body_kinds = (
    "procedure body",
    "function body",
    "expression function",
    "entry body",
    "task body",
)


def parse_linked_lines(decoded_lines):
    """
    Given the lines of output of "readelf -W --debug-dump=decodedline"
    return a dictionary of source file name to the set of its line numbers
    that have machine code in the executable.

    The line table is a list of sequences, each the lines of one section
    of code. The linker keeps the sequence of a section it removed, but
    places it at address zero, so a sequence that starts at address zero
    is not linked.
    """
    linked = {}
    start_of_sequence = True
    sequence_is_linked = False
    for line in decoded_lines:
        # A row is a file name, a line number, an address, and flags.
        fields = line.split()
        if len(fields) < 3:
            continue
        try:
            address = int(fields[2], 0)
        except ValueError:
            continue
        if fields[1] == "-":
            # This row ends the sequence.
            start_of_sequence = True
        elif fields[1].isdigit():
            if start_of_sequence:
                sequence_is_linked = address != 0
                start_of_sequence = False
            if sequence_is_linked:
                linked.setdefault(fields[0], set()).add(int(fields[1]))
    return linked


def load_linked_lines(elf_file):
    """
    Return the source lines that have machine code in the executable. The
    result is empty if the executable has no debug information or cannot
    be read. readelf reads the debug information of an ELF file built for
    any processor, so the native one is used for every build target.
    """
    try:
        status, decoded, _ = shell.try_run_program_capture_output(
            ["readelf", "-W", "--debug-dump=decodedline", elf_file]
        )
    except OSError:
        return {}
    if status != 0:
        return {}
    return parse_linked_lines(decoded.splitlines())


def _metric(element, name):
    metric = element.find("metric[@name='" + name + "']")
    return int(metric.text) if metric is not None else 0


class source_metrics(object):
    """The metrics of a source file, and of its subprogram bodies that were not linked."""
    def __init__(self, source):
        self.source = source
        self.code_lines = 0
        self.logical_sloc = 0
        self.not_linked_code_lines = 0
        self.not_linked_logical_sloc = 0
        # A line of text for each body that was not linked:
        self.not_linked = []


def load_source_metrics(xml_file, linked):
    """
    Given the XML output of gnatmetric and the linked lines of an executable,
    return the metrics of each source file. A body nested inside one that
    was not linked is not looked at, since the metrics of the outer body
    include it.
    """
    def search(metrics, lines, parent):
        for unit in parent.findall("unit"):
            first = int(unit.get("line"))
            last = first + _metric(unit, "all_lines") - 1
            if unit.get("kind") in body_kinds and not any(first <= line <= last for line in lines):
                metrics.not_linked_code_lines += _metric(unit, "code_lines")
                metrics.not_linked_logical_sloc += _metric(unit, "lsloc")
                metrics.not_linked.append(
                    "%s:%d: %s (%s)" % (metrics.source, first, unit.get("name"), unit.get("kind"))
                )
            else:
                search(metrics, lines, unit)

    to_return = []
    for source_file in xml.etree.ElementTree.parse(xml_file).getroot().findall("file"):
        metrics = source_metrics(source_file.get("name"))
        metrics.code_lines = _metric(source_file, "code_lines")
        metrics.logical_sloc = sum(_metric(unit, "lsloc") for unit in source_file.findall("unit"))
        search(metrics, linked.get(os.path.basename(metrics.source), ()), source_file)
        to_return.append(metrics)
    return to_return
