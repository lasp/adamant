from database.redo_target_database import redo_target_database
import os.path
from util import redo
from util import filesystem
from util import shell
from util import model_loader
from util import skip
from base_classes.build_rule_base import build_rule_base
import subprocess
import sys
import re
import glob
import shlex


class build_style(build_rule_base):
    """
    This command is the equivalent of turning on style checking
    and recompiling all objects within the current directory. ie.

    $ export CHECK_STYLE=True
    $ redo object_1.o object_2.o etc.

    Using "redo style" is quicker and more convenient for checking
    that source code meets the style requirements than using the
    environment variable directly.
    """
    @staticmethod
    def _compile_together(objects, output):
        """
        Compile the objects with a single run of the compiler driver, which
        compiles them in parallel, and send everything it prints to output.

        Style violations and warnings do not fail the compile. The compiler
        reports them and carries on, so one run reports them for every
        source, and this returns True.

        Returns False only when a source has an error that stops it from
        compiling. The compiler driver then stops before it has compiled
        every source, so some have not been checked. The caller then
        compiles the objects one at a time, which carries on past a source
        that does not compile and so reports on the rest.
        """
        if not objects:
            return True
        import rules.build_object as build_object

        sys.stderr.flush()
        terminal = os.dup(2)
        os.dup2(output.fileno(), 2)
        try:
            build_object._precompile_objects(objects)
            return True
        except SystemExit:
            return False
        finally:
            sys.stderr.flush()
            os.dup2(terminal, 2)
            os.close(terminal)

    def _build(self, redo_1, redo_2, redo_3):
        # Get targets for this directory:
        directory = os.path.abspath(os.path.dirname(redo_1))
        build_directory = os.path.join(directory, "build")
        style_directory = os.path.join(build_directory, "style")
        prove_directory = os.path.join(build_directory, "prove")
        coverage_directory = os.path.join(build_directory, "coverage")
        py_directory = os.path.join(build_directory, "py")
        resolved_yaml_directory = os.path.join(style_directory, "resolved_yaml")

        # Check if the project skips this directory:
        if skip.is_skipped("style", directory):
            return

        targets = []
        with redo_target_database() as db:
            try:
                targets = db.get_targets_for_directory(directory)
            except KeyError:
                pass

        # Find all the objects that can be built in in this build directory, minus any assertion objects since
        # those are not cross platform, and minus .C packages, since those don't compile for every packed type.
        assertion_obj_reg = re.compile(r".*build/obj/.*\-assertion.o$")
        c_obj_reg = re.compile(r".*build/obj/.*\-c.o$")
        objects = [
            target
            for target in targets
            if os.path.dirname(target).startswith(build_directory)
            and target.endswith(".o")
            and not assertion_obj_reg.match(target)
            and not c_obj_reg.match(target)
        ]

        # Turn on the style checking:
        os.environ["CHECK_STYLE"] = "True"

        # Simply force recompile all the objects in this directory with style checking enabled
        # and we will get nice style check messages. Both output streams of the compile go
        # through tee to the terminal and the temporary log. The rule carries on when the
        # compile fails, since the compiler's messages are what style.log collects.
        #
        # A source that fails to compile is compiled a second time, one object at a time,
        # and the compiler prints its messages both times. The awk program in front of tee
        # passes a compiler message (file:line:...) on only the first time it sees it, and
        # passes every other line on untouched. It flushes after each line so that output
        # still reaches the terminal as it is printed.
        filesystem.safe_makedir(style_directory)
        style_log_file = style_directory + os.sep + "style.log"
        style_log_file_temp = style_directory + os.sep + "style.log.temp"
        print_messages_once = r"awk '!/\.ad[bs]:[0-9]+:/ || !seen[$0]++ { print; fflush() }'"
        tee = subprocess.Popen(
            print_messages_once + " | tee " + shlex.quote(style_log_file_temp),
            shell=True, stdin=subprocess.PIPE, stdout=sys.stderr
        )
        if not self._compile_together(objects, tee.stdin):
            # A source has a compile error, not just style violations. Compile
            # one object at a time to report on the sources not yet checked.
            redo.try_redo(objects, stdout=tee.stdin, stderr=subprocess.STDOUT)
        tee.stdin.close()
        tee.wait()

        # Filter to real diagnostics (file:line:...) only, and drop the benign
        # gcc note that large generated functions can trigger:
        #   "note: variable tracking size limit exceeded ... retrying without"
        # gcc retries without it and compiles fine, so it is informational, not
        # a style issue. Requiring a line number (:[0-9]+:) also excludes gcc's
        # "<file>: In function 'X':" context preambles, which carry no finding.
        if os.path.isfile(style_log_file_temp):
            shell.run_command("cat " + style_log_file_temp + r" | grep -E '^.*\.ad[b,s]:[0-9]+:' | grep -vF 'note: variable tracking size limit exceeded' > " + style_log_file + " | true")
            os.remove(style_log_file_temp)

        # Now we need to check any python that we find:
        objects = [
            target
            for target in targets
            if os.path.dirname(target).startswith(build_directory)
            and (target.endswith(".py") or target.endswith(".yaml"))
        ]
        redo.redo(objects)
        flake_cmd_prefix = "flake8 --ignore=E121,E123,E126,E226,E24,E704,W503,W504,E402,E501 "
        flake_cmd_suffix = " 2>&1 | tee -a " + style_log_file + " 1>&2"
        flake_target = ""
        if glob.glob(directory + os.sep + "*.py"):
            flake_target = "*.py"
        if os.path.isdir(py_directory) and glob.glob(py_directory + os.sep + "*.py"):
            flake_target += " build" + os.sep + "py" + os.sep + "*.py"
        if flake_target:
            flake_cmd = flake_cmd_prefix + flake_target + flake_cmd_suffix
            cwd = os.getcwd()
            os.chdir(directory)
            shell.run_command(flake_cmd)
            os.chdir(cwd)

        # Run codespell check:
        codespell_cwd = directory + os.sep + "*.*"
        codespell_ignore = os.environ["ADAMANT_DIR"] + os.sep + "redo" + os.sep + "codespell" + os.sep + "ignore_list.txt"
        codespell_output = "\" 2>&1 | tee -a " + style_log_file + " 1>&2"
        codespell_build_dir = "*" + os.sep + "build" + os.sep + "obj,*" + os.sep + "build" + os.sep \
            + "bin,*" + os.sep + "build" + os.sep + "*style*"
        codespell_skip = " --skip=\"*" + os.sep + "alire," + codespell_build_dir \
            + ",*.pdf,*.eps,*.svg,*.ali," + style_directory + "," + prove_directory + "," + coverage_directory
        codespell_suffix = " -I " + codespell_ignore + codespell_skip + codespell_output
        shell.run_command("codespell "
                          + codespell_cwd
                          + codespell_suffix)
        shell.run_command("codespell "
                          + build_directory
                          + codespell_suffix)

        def _yaml_lint(filenames=[]):
            """Finally lint any YAML files."""
            cmd = (
                "yamllint -f parsable -c "
                + os.environ["SCHEMAPATH"]
                + "/yaml_lint_config.yaml "
                + " ".join(filenames)
                + flake_cmd_suffix
            )
            shell.run_command(cmd)

        yaml_files = glob.glob(directory + os.sep + "*.yaml")
        yaml_files.extend(glob.glob(directory + os.sep + "build" + os.sep + "yaml" + os.sep + "*.yaml"))
        if yaml_files:
            filesystem.safe_makedir(resolved_yaml_directory)
            # Yaml files may have unresolved Jinja2 templating to be filled in by the config
            # file. To lint these properly we need to resolve them first. Store resolved yamls
            # in build/style/resolved_yaml and then run linter on those:
            self.config = model_loader.load_project_configuration()
            for yaml in yaml_files:
                if not yaml.endswith("configuration.yaml"):
                    resolved_yaml = self.config.render(yaml, template_path=os.sep)
                    with open(os.path.join(resolved_yaml_directory, os.path.basename(yaml)), "w") as f:
                        f.write(resolved_yaml)

            cwd = os.getcwd()
            os.chdir(resolved_yaml_directory)
            resolved_yaml_files = glob.glob("*.yaml")
            if resolved_yaml_files:
                _yaml_lint(resolved_yaml_files)
            os.chdir(cwd)

        sys.stderr.write(
            "Any style messages that appear above have also been written to: "
            + style_log_file
            + "\n"
        )

    # No need to provide these for "redo style"
    # def input_file_regex(self): pass
    # def output_filename(self, input_filename): pass
