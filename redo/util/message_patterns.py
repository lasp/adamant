import fnmatch
import os
import re
import sys
import xml.etree.ElementTree as ET
from util import filesystem

# This module merges GNAT SAS message pattern files. GNAT SAS accepts a
# single additional patterns file per project. A repository can provide
# patterns for its own code in redo/targets/gnatsas/*MessagePatterns.xml,
# and the analyze rule merges the files of every repository that contributes
# source into the one file GNAT SAS is given. The rules of the file that the
# project names itself apply to every source. The rules of any other file
# are limited to the sources of the repository that holds the file.

_OPEN_TAG = "<Message_Probability_Rules>"
_CLOSE_TAG = "</Message_Probability_Rules>"


def repository_roots(paths):
    """
    Return a dictionary from each path in paths to the root of the git
    repository that holds it, or to None if it is not in a repository.
    """
    roots = {}
    by_directory = {}
    for path in paths:
        directory = os.path.dirname(os.path.abspath(path))
        if directory not in by_directory:
            by_directory[directory] = filesystem.get_git_root(directory)
        roots[path] = by_directory[directory]
    return roots


def find_pattern_files(roots):
    """
    Find the GNAT SAS message pattern files of every repository in roots.
    A repository provides its patterns in
    redo/targets/gnatsas/*MessagePatterns.xml. The file named exactly
    MessagePatterns.xml is a copy of the GNAT SAS default and is not
    included.
    """
    pattern_files = []
    for root in sorted(roots):
        pattern_dir = os.path.join(root, "redo", "targets", "gnatsas")
        if os.path.isdir(pattern_dir):
            for name in sorted(os.listdir(pattern_dir)):
                if name.endswith("MessagePatterns.xml") and name != "MessagePatterns.xml":
                    pattern_files.append(os.path.join(pattern_dir, name))
    return pattern_files


def expand_file_pattern(pattern, pattern_file):
    """
    Return the patterns that pattern, the String_To_Match of a File
    specifier, stands for once each {a,b} alternation is written out. The
    patterns returned only use the wildcards * and ?, which mean the same
    to GNAT SAS and to fnmatch. Anything else is refused, since a pattern
    that is read differently here than by GNAT SAS would leave a rule
    applying to files it should not.
    """
    alternation = re.search(r"\{([^{}]*)\}", pattern)
    if alternation:
        expanded = []
        for alternative in alternation.group(1).split(","):
            expanded.extend(
                expand_file_pattern(
                    pattern[: alternation.start()] + alternative + pattern[alternation.end():],
                    pattern_file,
                )
            )
        return expanded
    assert re.fullmatch(r"[A-Za-z0-9_.*?-]*", pattern), (
        'The File specifier "' + pattern + '" in ' + pattern_file + " cannot be limited to"
        " the files of its repository. Use only file name characters, *, ? and {a,b}."
    )
    return [pattern]


def _is_file_specifier(element):
    return element.tag == "String_Specifier" and element.get("Name_Of_String_Attribute") == "File"


def _is_complemented(element):
    return element.get("Complemented", "NO").upper() == "YES"


def limit_rules_to_repository(rules, repository, other_file_names, pattern_file):
    """
    Limit every rule in rules, the text of a message patterns file, to the
    files of its own repository, and return the rules as text. All sources
    are analyzed from one directory, so the name of a file is the only
    thing that tells GNAT SAS which repository it came from.
    other_file_names names the analyzed files that come from any other
    repository. Each pattern of a rule gets a complemented File specifier
    for each of those files that its own File specifiers match, so it can
    no longer match them. A pattern whose File specifiers match none of
    them is left as written. repository is the name of the repository the
    rules belong to.
    """
    parser = ET.XMLParser(target=ET.TreeBuilder(insert_comments=True))
    try:
        root = ET.fromstring(rules, parser=parser)
    except ET.ParseError as e:
        raise ET.ParseError(pattern_file + " is not well formed XML: " + str(e)) from e
    assert root.tag == "Message_Probability_Rules", (
        pattern_file + " is not a GNAT SAS message patterns file."
    )

    for rule in root.iter("Message_Rule"):
        patterns = rule.findall("Message_Pattern")
        assert patterns, "A rule in " + pattern_file + " has no Message_Pattern."
        for pattern in patterns:
            file_patterns = [
                expand_file_pattern(specifier.get("String_To_Match", ""), pattern_file)
                for specifier in pattern
                if _is_file_specifier(specifier) and not _is_complemented(specifier)
            ]
            # Without a File specifier the rule would need to rule out every
            # file of every other repository.
            assert file_patterns, (
                "Every rule in " + pattern_file + " needs a File specifier, so that it can be"
                " limited to the files of its repository."
            )
            excluded = [
                file_name
                for file_name in other_file_names
                if all(
                    any(fnmatch.fnmatchcase(file_name, alternative) for alternative in alternatives)
                    for alternatives in file_patterns
                )
            ]
            if not excluded:
                continue

            # Say in the merged file what the added specifiers are for, then
            # add them ahead of the specifiers the rule was written with.
            indent = "\n    "
            added = [
                ET.Comment(" The analyze rule added the complemented File specifiers below. "),
                ET.Comment(" This rule belongs to " + repository + " and must only apply to its files. "),
                ET.Comment(" All sources are analyzed from one directory, so a file is only known "),
                ET.Comment(" by its name. Each file named below matches the File specifier of this "),
                ET.Comment(" rule but comes from another repository, so the rule must not match it. "),
            ]
            for file_name in excluded:
                specifier = ET.Element(
                    "String_Specifier",
                    {
                        "Name_Of_String_Attribute": "File",
                        "String_To_Match": file_name,
                        "Complemented": "YES",
                    },
                )
                specifier.text = indent
                added.append(specifier)
            for element in added:
                element.tail = indent
            for index, element in enumerate(added):
                pattern.insert(index, element)
            pattern.text = indent

    # GNAT SAS is given every element with its closing tag written out, as
    # the patterns files are written by hand.
    return "".join(
        ET.tostring(child, encoding="unicode", short_empty_elements=False) for child in root
    ).strip("\n")


def _rules_of(pattern_file):
    """Return the text of pattern_file between its opening and closing tags."""
    with open(pattern_file, "r") as f:
        contents = f.read()
    start = contents.index(_OPEN_TAG) + len(_OPEN_TAG)
    end = contents.rindex(_CLOSE_TAG)
    return contents[start:end].strip("\n")


def merge_pattern_files(pattern_files, global_pattern_file, roots, merged_file):
    """
    Write the rules of every file in pattern_files into merged_file. The
    rules of global_pattern_file, the file the project names itself, are
    copied as they are written and apply to every source. The rules of any
    other file apply only to the sources that come from the repository
    that holds the patterns file. roots maps each analyzed source to the
    root of its repository.
    """
    merged = ['<?xml version="1.0"?>', "", _OPEN_TAG]
    for pattern_file in pattern_files:
        merged.append("")
        if pattern_file == global_pattern_file:
            sys.stderr.write("Using GNAT SAS message patterns from " + pattern_file + "\n")
            merged.append("<!-- Rules from " + pattern_file + " -->")
            merged.append(_rules_of(pattern_file))
        else:
            root = filesystem.get_git_root(os.path.dirname(pattern_file))
            repository = os.path.basename(root)
            sys.stderr.write(
                "Using GNAT SAS message patterns from " + pattern_file
                + ", limited to the files of " + repository + "\n"
            )
            merged.append(
                "<!-- Rules from " + pattern_file + ", limited to the files of " + repository + " -->"
            )
            other_file_names = sorted(
                {os.path.basename(src) for src, src_root in roots.items() if src_root != root}
            )
            with open(pattern_file, "r") as f:
                rules = f.read()
            merged.append(
                limit_rules_to_repository(rules, repository, other_file_names, pattern_file)
            )
    merged.extend(["", _CLOSE_TAG, ""])
    with open(merged_file, "w") as f:
        f.write("\n".join(merged))
