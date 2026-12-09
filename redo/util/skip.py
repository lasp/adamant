import contextlib
import importlib
import os
import os.path
import sys

from util import filesystem
from util import redo

# This module lets a project skip the redo targets that test a directory:
# redo test, redo coverage, redo analyze and redo style. Each of those build
# rules calls is_skipped before it does its work. redo test_all,
# coverage_all, analyze_all and style_all start those targets with run, and
# report a directory that was skipped as SKIPPED.
#
# The project decides what is skipped. It provides a module named
# rules.skip, which is a skip.py file in a redo/rules directory on the
# python path, with one function:
#
#   def skip(target_name, directory, get_files):
#
# target_name is "test", "coverage", "analyze" or "style", and directory is
# the directory the target tests. The function returns a sentence that says
# why the target is skipped, or None to run it.
#
# get_files is a function without arguments that returns every file the
# target is built from, as get_files_built_from does below. Calling it
# builds the sources that are generated. get_files is None when the project
# is asked before redo is started for the directory. Returning None then
# starts the target, which asks again with get_files.
#
# A target is built from an Ada source, from the input file of a generator
# or from a generator only if get_files lists it. get_generator_files below
# returns those input files and generators, for a skip function that treats
# files of other kinds differently.
#
# Nothing is skipped without a rules.skip module, or while the REDO_SKIP_OFF
# environment variable is set.

_files_generated_from_source = {}


def _get_project_skip():
    """
    Return the skip function of the rules.skip module. Return None if there
    is no such module or REDO_SKIP_OFF is set.
    """
    if os.environ.get("REDO_SKIP_OFF"):
        return None
    try:
        module = importlib.import_module("rules.skip")
    except ModuleNotFoundError as e:
        if e.name != "rules.skip":
            raise
        return None
    return module.skip


def _get_reason_file(target_name, directory):
    return os.path.join(directory, "build", "skip", target_name + ".txt")


def _record(target_name, directory, reason):
    """
    Write the reason a target is skipped to its reason file, or remove the
    file if reason is None.
    """
    reason_file = _get_reason_file(target_name, directory)
    if reason:
        filesystem.safe_makedir(os.path.dirname(reason_file))
        with open(reason_file, "w") as f:
            f.write(reason + "\n")
    elif os.path.isfile(reason_file):
        os.remove(reason_file)


def _get_sources_built_in(directory):
    """
    Return the sources that the objects of a directory are compiled from,
    and every source those depend on, bodies included. The sources that are
    generated are built first.
    """
    from database.redo_target_database import redo_target_database
    from database.source_database import source_database
    from rules import build_object
    from util import ada

    build_directory = os.path.join(directory, "build")
    with redo_target_database() as db:
        try:
            targets = db.get_targets_for_directory(directory)
        except KeyError:
            targets = []
    packages = [
        ada.file_name_to_package_name(os.path.basename(target))
        for target in targets
        if target.endswith(".o") and os.path.dirname(target).startswith(build_directory)
    ]

    with source_database() as db:
        sources = db.try_get_sources(packages)
        redo.redo_ifchange(sources)

        # Search with fast compilation off, which follows bodies as well as specs
        safe_compile = os.environ.get("SAFE_COMPILE")
        os.environ["SAFE_COMPILE"] = "True"
        try:
            sources = sources + build_object._build_all_ada_dependencies(sources, db)
        finally:
            if safe_compile is None:
                del os.environ["SAFE_COMPILE"]
            else:
                os.environ["SAFE_COMPILE"] = safe_compile

    return list(set(sources))


def _get_files_generated_from(sources, generator_db):
    """
    Return the files that the generated sources are built from: the input
    file and the generator of each one, and the dependencies its generator
    reports. A file in that list which is generated itself is followed to
    what it is built from in turn.
    """
    from util import meta

    generated_from = set()
    visited = set()
    to_visit = list(sources)
    while to_visit:
        path = to_visit.pop()
        if path in visited:
            continue
        visited.add(path)
        if path not in _files_generated_from_source:
            built_from = []
            record = generator_db.try_fetch(path)
            if record:
                module_name, class_name, module_file, input_file = record
                module = meta.import_module_from_filename(module_file, module_name)
                dependencies = getattr(module, class_name)().depends_on(input_file) or []
                if isinstance(dependencies, str):
                    dependencies = [dependencies]
                built_from = [input_file, module_file] + list(dependencies)
            _files_generated_from_source[path] = built_from
        generated_from.update(_files_generated_from_source[path])
        to_visit.extend(_files_generated_from_source[path])
    return generated_from


def get_files_built_from(directory, sources=None):
    """
    Return every file that the objects of a directory are built from: the
    sources they are compiled from, every source those depend on, bodies
    included, and for each generated source its input file, its generator
    and the dependencies its generator reports. The sources that are
    generated are built first.

    A build rule that already has the sources of its target passes them as
    sources, and they are used in place of the sources of the directory.
    """
    from database.generator_database import generator_database

    if sources is None:
        sources = _get_sources_built_in(directory)
    with generator_database() as db:
        generated_from = _get_files_generated_from(sources, db)
    return sorted(set(sources) | generated_from)


def get_generator_files():
    """
    Return every input file and every generator in the generator database.
    """
    from database.generator_database import generator_database

    files = set()
    with generator_database() as db:
        for _, (_, _, module_file, input_file) in db.items():
            files.add(module_file)
            files.add(input_file)
    return sorted(files)


def is_skipped(target_name, directory, sources=None):
    """
    Return True if the project skips the redo target target_name in
    directory. A build rule calls this before it does its work. A build
    rule that already has the sources of its target passes them as sources.
    """
    project_skip = _get_project_skip()
    if project_skip is None:
        return False
    reason = project_skip(target_name, directory, lambda: get_files_built_from(directory, sources))
    _record(target_name, directory, reason)
    if reason:
        redo.info_print("Skipped. " + reason)
    return bool(reason)


def run(target, log):
    """
    Run redo on a target that tests a directory, with its output written to
    the open file log. The project is asked first, without the files the
    target is built from, and redo is not started if it skips the target
    then. Return the reason the target was skipped, or None if it ran.
    """
    directory, target_name = os.path.split(target)
    project_skip = _get_project_skip()
    if project_skip is not None:
        reason = project_skip(target_name, directory, None)
        _record(target_name, directory, reason)
        if reason:
            log.write("Skipped. " + reason + "\n")
            return reason
    redo.redo(target, stdout=sys.stderr, stderr=log)
    return get_reason(target_name, directory)


def get_reason(target_name, directory):
    """
    Return the reason the redo target target_name was skipped in directory,
    or None if it ran.
    """
    reason_file = _get_reason_file(target_name, directory)
    if _get_project_skip() is None or not os.path.isfile(reason_file):
        return None
    with open(reason_file, "r") as f:
        return f.read().strip()


@contextlib.contextmanager
def turned_off():
    """
    Run every redo target that is started inside a with statement, whatever
    the project skips.
    """
    previous = os.environ.get("REDO_SKIP_OFF")
    os.environ["REDO_SKIP_OFF"] = "True"
    try:
        yield
    finally:
        if previous is None:
            del os.environ["REDO_SKIP_OFF"]
        else:
            os.environ["REDO_SKIP_OFF"] = previous
