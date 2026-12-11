#!/usr/bin/env python3

# Unit test for redo/util/skip.py. The rules.skip module of a project is
# replaced by one made here, redo is replaced by a function that records
# the targets it is asked to run, and the generator database is replaced by
# one that holds the records of two generated sources. No build system
# session is needed.
import io
import os
import shutil
import sys
import tempfile
import types

from util import skip

RECORDS = {}


class generator_database(object):
    def __enter__(self):
        return self

    def __exit__(self, *args):
        return False

    def try_fetch(self, key):
        return RECORDS.get(key)

    def items(self):
        return iter(RECORDS.items())


fake = types.ModuleType("database.generator_database")
fake.generator_database = generator_database
sys.modules["database.generator_database"] = fake

# Keep the messages of the cases out of the test output.
skip.redo.info_print = lambda string: None

root = os.path.realpath(tempfile.mkdtemp())
directory = os.path.join(root, "src", "a", "test")
os.makedirs(directory)
failures = 0
asked = []
started = []


def check(name, passed, detail=""):
    global failures
    if not passed:
        failures += 1
        print("FAILED: " + name + (" -> " + str(detail) if detail else ""), file=sys.stderr)


def set_project_skip(function):
    """
    Make function the skip function of the project, or leave the project
    without a rules.skip module if function is None.
    """
    del asked[:]
    del started[:]
    os.environ.pop("REDO_SKIP_OFF", None)
    if function is None:
        sys.modules["rules.skip"] = None
        return

    def recorded(target_name, target_directory, get_files):
        asked.append((target_name, target_directory, get_files is not None))
        return function(target_name, target_directory, get_files)

    module = types.ModuleType("rules.skip")
    module.skip = recorded
    sys.modules["rules.skip"] = module


def run(target):
    log = io.StringIO()
    reason = skip.run(os.path.join(directory, target), log)
    return reason, log.getvalue()


def write(relative_path, text="x\n"):
    path = os.path.join(root, relative_path)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as f:
        f.write(text)
    return path


def run_cases():
    reason_file = os.path.join(directory, "build", "skip", "test.txt")

    # A project without a rules.skip module:
    set_project_skip(None)
    skip.redo.redo = lambda target, **kwargs: started.append(target)
    check("no module: nothing is skipped", not skip.is_skipped("test", directory))
    check("no module: no reason", skip.get_reason("test", directory) is None)
    reason, log = run("test")
    check("no module: redo is started", reason is None and started == [os.path.join(directory, "test")], (reason, started))
    check("no module: no reason file", not os.path.exists(reason_file))

    # A module that fails to import something is not taken for a missing module:
    def import_fails(name):
        raise ModuleNotFoundError("No module named 'missing'", name="missing")

    import_module = skip.importlib.import_module
    skip.importlib.import_module = import_fails
    try:
        skip.is_skipped("test", directory)
        check("an import error in the module is raised", False)
    except ModuleNotFoundError:
        pass
    finally:
        skip.importlib.import_module = import_module

    # A project that skips the target once it has the files:
    set_project_skip(lambda target_name, target_directory, get_files: get_files and "Nothing changed.")
    check("skipped by the target", skip.is_skipped("test", directory))
    check("the target is asked with the files", asked == [("test", directory, True)], asked)
    check("the reason is recorded", skip.get_reason("test", directory) == "Nothing changed.")
    check("the reason file is written", os.path.isfile(reason_file))
    check("another target has no reason", skip.get_reason("analyze", directory) is None)

    # redo test_all asks first without the files, then starts the target, which asks again:
    set_project_skip(lambda target_name, target_directory, get_files: get_files and "Nothing changed.")
    skip.redo.redo = lambda target, **kwargs: started.append(target) or skip.is_skipped("test", directory)
    reason, log = run("test")
    check("run: the target is started and reports the reason", reason == "Nothing changed." and len(started) == 1, (reason, started))
    check("run: asked without the files, then with them", [a[2] for a in asked] == [False, True], asked)

    # A project that skips before redo is started:
    set_project_skip(lambda target_name, target_directory, get_files: "Nothing in the directory changed.")
    reason, log = run("style")
    check("run: skipped without starting redo", reason == "Nothing in the directory changed." and started == [], (reason, started))
    check("run: the reason is in the log", "Nothing in the directory changed." in log, log)
    check("run: the reason is recorded", skip.get_reason("style", directory) == "Nothing in the directory changed.")

    # A project that runs the target:
    set_project_skip(lambda target_name, target_directory, get_files: None)
    skip.redo.redo = lambda target, **kwargs: started.append(target)
    check("a reason from an earlier run is still recorded", os.path.isfile(reason_file))
    reason, log = run("test")
    check("run: not skipped", reason is None and len(started) == 1, (reason, started))
    check("run: the earlier reason is removed", not os.path.exists(reason_file))
    check("not skipped", not skip.is_skipped("style", directory))
    check("the reason of the other target is removed", skip.get_reason("style", directory) is None)

    # Skipping turned off:
    set_project_skip(lambda target_name, target_directory, get_files: "Nothing changed.")
    check("skipped", skip.is_skipped("test", directory))
    with skip.turned_off():
        check("turned off: REDO_SKIP_OFF is set", os.environ.get("REDO_SKIP_OFF"))
        check("turned off: not skipped", not skip.is_skipped("test", directory))
        check("turned off: no reason", skip.get_reason("test", directory) is None)
        with skip.turned_off():
            pass
        check("turned off: still off after a nested with", os.environ.get("REDO_SKIP_OFF"))
    check("turned back on", "REDO_SKIP_OFF" not in os.environ and skip.is_skipped("test", directory))
    check("turned off: the project was not asked", len(asked) == 2, asked)

    # The files a target is built from:
    generator = write("gen/generators/fake_gen.py", """
class fake_gen:
    def depends_on(self, input_file):
        return DEPENDS.get(input_file, [])


DEPENDS = {}
""")
    sys.path.insert(0, os.path.dirname(generator))
    import fake_gen

    a = os.path.join(root, "src", "a")
    b = os.path.join(root, "src", "b")
    hand_written = [os.path.join(directory, "test.adb"), os.path.join(a, "a.ads"), os.path.join(a, "a.adb")]
    a_generated = os.path.join(a, "build", "src", "a_rec.ads")
    b_generated = os.path.join(b, "build", "src", "b_rec.ads")
    a_model = os.path.join(a, "a.record.yaml")
    b_model = os.path.join(b, "b.record.yaml")
    c_model = os.path.join(root, "src", "c", "c.record.yaml")
    b_generated_model = os.path.join(b, "build", "yaml", "b.record.yaml")
    RECORDS.update({
        a_generated: ("fake_gen", "fake_gen", generator, a_model),
        b_generated: ("fake_gen", "fake_gen", generator, b_generated_model),
        b_generated_model: ("fake_gen", "fake_gen", generator, b_model),
    })
    fake_gen.DEPENDS[a_model] = [c_model]

    files = skip.get_files_built_from(directory, hand_written)
    check("hand written sources are built from themselves", files == sorted(hand_written), files)
    files = skip.get_files_built_from(directory, hand_written + [a_generated])
    check(
        "a generated source adds its input file, its generator and what the generator depends on",
        files == sorted(hand_written + [a_generated, a_model, generator, c_model]), files
    )
    files = skip.get_files_built_from(directory, [b_generated])
    check(
        "an input file that is generated is followed to its own input file",
        files == sorted([b_generated, b_generated_model, b_model, generator]), files
    )

    files = skip.get_generator_files()
    check("the input files and generators in the generator database", files == sorted([a_model, b_generated_model, b_model, generator]), files)

    # The target passes its files on to the project:
    passed_on = []
    set_project_skip(lambda target_name, target_directory, get_files: passed_on.extend(get_files()))
    skip.is_skipped("analyze", directory, hand_written + [a_generated])
    check("the project gets the files of the target", passed_on == sorted(hand_written + [a_generated, a_model, generator, c_model]), passed_on)

    shutil.rmtree(root, ignore_errors=True)
    if failures:
        sys.exit(1)
    print("passed.", file=sys.stderr)


if __name__ == "__main__":
    run_cases()
