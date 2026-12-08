#!/usr/bin/env python3

# Unit test for redo/util/message_patterns.py: that a GNAT SAS message
# pattern rule of one repository is limited to the files of that repository
# however the rule is written, and that a rule that cannot be limited is
# refused.
import sys
import xml.etree.ElementTree as ET

from util import message_patterns

# Analyzed files that come from another repository than the rules do.
OTHER_FILES = ["component-a-implementation.adb", "test-b.adb", "packed_type.adb"]


def rules(*bodies):
    return (
        '<?xml version="1.0"?>\n<!-- A patterns file. -->\n<Message_Probability_Rules>\n'
        + "\n".join(bodies)
        + "\n</Message_Probability_Rules>\n"
    )


def rule(*specifiers, pattern_tag="<Message_Pattern>"):
    return (
        '<Message_Rule Matching_Probability="SUPPRESSED">\n  ' + pattern_tag + "\n"
        + "\n".join(specifiers)
        + "\n  </Message_Pattern>\n</Message_Rule>"
    )


def specifier(attribute, value, complemented=False):
    return (
        '    <String_Specifier\n      Name_Of_String_Attribute="' + attribute + '"\n'
        '      String_To_Match="' + value + '"'
        + ('\n      Complemented="YES"' if complemented else "")
        + ">\n    </String_Specifier>"
    )


def limit(text):
    return message_patterns.limit_rules_to_repository(text, "my_repo", OTHER_FILES, "my_patterns.xml")


def excluded(text):
    """Return the files that the limited rules were made not to match."""
    limited = ET.fromstring("<Message_Probability_Rules>" + limit(text) + "</Message_Probability_Rules>")
    return [
        s.get("String_To_Match")
        for s in limited.iter("String_Specifier")
        if s.get("Name_Of_String_Attribute") == "File" and s.get("Complemented") == "YES"
    ]


failures = 0


def check(name, actual, expected):
    global failures
    if actual != expected:
        failures += 1
        print("FAILED: " + name + " gave " + str(actual) + ", expected " + str(expected), file=sys.stderr)


def check_refused(name, text):
    global failures
    try:
        limit(text)
    except AssertionError:
        return
    failures += 1
    print("FAILED: " + name + " was not refused", file=sys.stderr)


def run_cases():
    # Alternation is written out before a pattern is compared to a file name.
    check("alternation", message_patterns.expand_file_pattern("{a,b}-*.ad{s,b}", "p"), ["a-*.ads", "a-*.adb", "b-*.ads", "b-*.adb"])
    check("no alternation", message_patterns.expand_file_pattern("component-*.adb", "p"), ["component-*.adb"])

    # A rule is kept from matching each file of another repository that its
    # File specifier matches, and no other.
    check("wildcard", excluded(rules(rule(specifier("File", "component-*.adb")))), ["component-a-implementation.adb"])
    check("alternation in a rule", excluded(rules(rule(specifier("File", "{component,test}-*.adb")))), ["component-a-implementation.adb", "test-b.adb"])
    check("every file", excluded(rules(rule(specifier("File", "*")))), OTHER_FILES)
    check("no file of another repository", excluded(rules(rule(specifier("File", "component-mine.adb")))), [])
    check(
        "two File specifiers",
        excluded(rules(rule(specifier("File", "*.adb"), specifier("File", "test-*")))),
        ["test-b.adb"],
    )

    # A rule that matches no file of another repository is left as written.
    narrow = rule(specifier("Check_Kind", "ASSERTION_CHECK"), specifier("File", "component-mine.adb"))
    check("left as written", limit(rules(narrow)).count("<String_Specifier"), 2)

    # A File specifier that the rule already complements does not narrow
    # what the rule is kept from matching.
    check(
        "complemented by the author",
        excluded(rules(rule(specifier("File", "*.adb"), specifier("File", "test-*", complemented=True)))),
        OTHER_FILES + ["test-*"],
    )

    # The way a rule is spelled does not matter.
    check(
        "space in the pattern tag",
        excluded(rules(rule(specifier("File", "test-*.adb"), pattern_tag="<Message_Pattern >"))),
        ["test-b.adb"],
    )
    single_quoted = specifier("File", "test-*.adb").replace('"', "'")
    check("single quotes", excluded(rules(rule(single_quoted))), ["test-b.adb"])
    check(
        "two patterns in one rule",
        excluded(rules(rule(specifier("File", "test-*.adb")).replace(
            "</Message_Rule>",
            "  <Message_Pattern>\n" + specifier("File", "packed_*.adb") + "\n  </Message_Pattern>\n</Message_Rule>",
        ))),
        ["test-b.adb", "packed_type.adb"],
    )

    # A rule that is commented out is not a rule, and comments are kept.
    commented_out = "<!--\n" + rule(specifier("Check_Kind", "ASSERTION_CHECK")) + "\n-->"
    check("commented out rule", excluded(rules("<!--7-->", commented_out, rule(specifier("File", "test-*.adb")))), ["test-b.adb"])
    check("comments are kept", "<!--7-->" in limit(rules("<!--7-->", narrow)), True)

    # Every element is written with its closing tag, and text that XML
    # escapes is still escaped.
    limited = limit(rules(rule(specifier("File", "test-*.adb"), specifier("Text", "*&lt;= X'Last*"))))
    check("closing tags", "/>" in limited, False)
    check("escaped text", "*&lt;= X'Last*" in limited, True)
    check("explanation", "The analyze rule added the complemented File specifiers below." in limited, True)

    # A rule that cannot be limited is refused.
    check_refused("no File specifier", rules(rule(specifier("Check_Kind", "ASSERTION_CHECK"))))
    check_refused("only a complemented File specifier", rules(rule(specifier("File", "test-*", complemented=True))))
    check_refused("character class", rules(rule(specifier("File", "component-[ab]*.adb"))))
    check_refused("unbalanced brace", rules(rule(specifier("File", "{component-*.adb"))))
    check_refused("no pattern", rules('<Message_Rule Matching_Probability="SUPPRESSED">\n</Message_Rule>'))

    # A patterns file that is not well formed is refused with its name.
    try:
        limit(rules("<Message_Rule>"))
        check("not well formed", "accepted", "refused")
    except ET.ParseError as e:
        check("not well formed names the file", "my_patterns.xml" in str(e), True)

    if failures:
        sys.exit(1)
    print("passed.", file=sys.stderr)


if __name__ == "__main__":
    run_cases()
