from models.exceptions import ModelException, throw_exception_with_lineno
from util import ada
from util import redo_arg
from util import model_loader
from collections import OrderedDict
import os
from models.base import base


class literal(object):
    def __init__(self, name, value=None, description=None):
        self.name = ada.formatType(name)
        self.value = value
        self.description = description

    @classmethod
    @throw_exception_with_lineno
    def from_literal_data(cls, literal_data):
        name = literal_data["name"]
        description = None
        if "description" in literal_data:
            description = literal_data["description"]
        value = None
        if "value" in literal_data:
            value = literal_data["value"]
        return cls(name=name, value=value, description=description)


class enum(object):
    def __init__(self, name, literals=[], description=None, suite=None, subset_of=None):
        self.name = ada.formatType(name)
        self.literals = literals
        self.description = description
        self.suite = suite
        if self.suite:
            self.full_filename = suite.full_filename
        # The enumeration this one takes its literals from, as it is named in
        # the model, or None. The suite resolves it with take_literals_from():
        self.subset_of = ada.formatType(subset_of) if subset_of else None
        # The enumeration model of subset_of:
        self.parent = None
        # The Ada name of the package of subset_of, as this enumeration's
        # package sees it:
        self.parent_package = None
        # The literals of subset_of that this enumeration does not have:
        self.excluded_literals = []

        # Check literals names and make sure they are all unique:
        names = [lit.name for lit in self.literals]
        duplicate_names = set([x for x in names if names.count(x) > 1])
        if duplicate_names:
            raise ModelException(
                "Error encountered duplicate literal names: " + str(duplicate_names)
            )

        # A subset takes its values from the enumeration it is a subset of,
        # so it cannot set any, and has none until the suite resolves it:
        if self.subset_of:
            with_value = [lit.name for lit in self.literals if lit.value is not None]
            if with_value:
                raise ModelException(
                    "Literals "
                    + str(with_value)
                    + " cannot have a value, since the enum is a subset_of '"
                    + self.subset_of
                    + "' and takes its values from there."
                )
            return

        # Check values and make sure they are all unique:
        values = [lit.value for lit in self.literals if lit.value is not None]
        duplicate_values = set([x for x in values if values.count(x) > 1])
        if duplicate_values:
            raise ModelException(
                "Error encountered duplicate literal values: " + str(duplicate_values)
            )

        # Make sure all values are positive:
        for v in values:
            if v < 0:
                raise ModelException(
                    "Literal value '"
                    + str(v)
                    + "' not allowed. All literal values must be >= 0."
                )

        # Any values that are not yet set, lets fill in as the lowest number
        # possible.
        curr_val = 0
        for literal in self.literals:
            while literal.value is None:
                if curr_val not in values:
                    literal.value = curr_val
                    values.append(curr_val)
                curr_val += 1

        # Sort the literals:
        self.literals.sort(key=lambda x: x.value)

    @classmethod
    @throw_exception_with_lineno
    def from_enum_data(cls, enum_data, suite=None):
        name = enum_data["name"]
        description = None
        if "description" in enum_data:
            description = enum_data["description"]
        literals = []
        for literal_data in enum_data["literals"]:
            try:
                literals.append(literal.from_literal_data(literal_data))
            except ModelException as e:
                raise ModelException("Error encountered loading literal: " + str(e))
        subset_of = None
        if "subset_of" in enum_data:
            subset_of = enum_data["subset_of"]
        return cls(
            name=name,
            literals=literals,
            description=description,
            suite=suite,
            subset_of=subset_of,
        )

    def take_literals_from(self, parent, parent_package):
        """
        Resolve this subset against the enumeration it is a subset of: give
        each literal the value of the same literal of the parent, and its
        description unless this one has its own.
        """
        parent_literals = OrderedDict((lit.name, lit) for lit in parent.literals)
        unknown = [lit.name for lit in self.literals if lit.name not in parent_literals]
        if unknown:
            raise ModelException(
                "Literals "
                + str(unknown)
                + " are not literals of '"
                + self.subset_of
                + "', which the enum is a subset_of."
            )
        for lit in self.literals:
            lit.value = parent_literals[lit.name].value
            if lit.description is None:
                lit.description = parent_literals[lit.name].description
        self.literals.sort(key=lambda x: x.value)
        self.parent = parent
        self.parent_package = parent_package
        names = [lit.name for lit in self.literals]
        self.excluded_literals = [
            lit for lit in parent.literals if lit.name not in names
        ]

    def get_path_from(self, path_from):
        """Helper function to get file paths."""
        # Return the following:
        #  relative path to this model file from the provided path
        return os.path.relpath(self.full_filename, path_from)

    def get_src_dir_from(self, path_from):
        # Return the following:
        #  relative source path to this model dir from the provided path
        # ie. This is the same as get_dir_from except that if the result
        # is in a build directory, it returns the root directory where that
        # build directory lives.
        return redo_arg.get_src_dir(self.get_path_from(path_from))


class enums(base):
    """
    This is the object model for a suite of enumerations. It extracts data from an
    input file and stores the data as object member variables.
    """
    immutable_after_load = True

    def __init__(self, filename):
        """
        Initialize the packed type object, ingest data, and check it by
        calling the base class init function.
        """
        # Load the object from the file:
        super(enums, self).__init__(filename, os.environ["SCHEMAPATH"] + "/enums.yaml")

    def load(self):
        """Load record specific data structures with information from YAML file."""
        # Initialize object members:
        self.name = None
        self.description = None
        self.preamble = None
        self.enums = OrderedDict()
        self.includes = []

        # Populate the object with the contents of the
        # file data:
        self.name = ada.formatType(os.path.basename(self.model_name))
        if "description" in self.data:
            self.description = self.data["description"]
        if "preamble" in self.data:
            self.preamble = self.data["preamble"]
        if "with" in self.data and self.data["with"]:
            self.includes = list(self.data["with"])

        # Load the enumerations:
        for enum_data in self.data["enums"]:
            try:
                e = enum.from_enum_data(enum_data, self)
                if e.name in self.enums:
                    raise ModelException(
                        "Enum list cannot contain duplicate enum type name '"
                        + str(e.name)
                        + "'."
                    )
                if e.subset_of:
                    self._resolve_subset(e)
                self.enums[e.name] = e
            except ModelException as e:
                raise ModelException("Error encountered loading enum: " + str(e))

    def _resolve_subset(self, e):
        """
        Have the subset e take its literals from the enumeration it is a
        subset_of: one defined earlier in this suite, named Enum_Name, or
        one of another suite, named Suite_Name.Enum_Name.
        """
        parts = e.subset_of.split(".")
        if len(parts) == 1 and parts[0] in self.enums:
            # The generated package of that enumeration is a sibling of e's
            # and comes before it, so e refers to it by its own name:
            e.take_literals_from(self.enums[parts[0]], parts[0])
        elif len(parts) == 2 and parts[0] != self.name:
            e.take_literals_from(self._load_enum_of(parts[0], parts[1]), e.subset_of)
        else:
            raise ModelException(
                "Enum '"
                + e.name
                + "' is a subset_of '"
                + e.subset_of
                + "', which is not an enum defined before it in this file or"
                + " an enum of another suite named as Suite_Name.Enum_Name."
            )

    def _load_enum_of(self, suite_name, enum_name):
        """
        Return an enumeration of another suite, and have this suite refer to
        that one in the generated Ada and be out of date when it changes.
        """
        suite = model_loader.try_load_model_by_name(suite_name, model_types="enums")
        if not suite:
            raise ModelException(
                "No enum model '" + suite_name + "' could be found."
            )
        if suite.name not in self.includes:
            self.includes.append(suite.name)
        for dep in [suite.full_filename] + suite.get_dependencies():
            if dep not in self.dependencies:
                self.dependencies.append(dep)
        return suite.get_enum_by_name(enum_name)

    def get_enum_by_name(self, name):
        try:
            return self.enums[name]
        except KeyError:
            raise ModelException(
                "No enum '" + str(name) + "' exists in enum suite '" + self.name + "'."
            )
