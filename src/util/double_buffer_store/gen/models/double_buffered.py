from models.base import base
from models.exceptions import ModelException
from models.submodels.variable import datatype
from util import ada
import os


class double_buffered(base):
    """
    This is the object model for a double buffered store. It extracts data from an
    input file and stores the data as object member variables.
    """
    def __init__(self, filename):
        """
        Initialize the double buffered store object, ingest data, and check it by
        calling the base class init function.
        """
        this_file_dir = os.path.dirname(os.path.realpath(__file__))
        schema_dir = os.path.join(this_file_dir, ".." + os.sep + "schemas")
        super(double_buffered, self).__init__(
            filename, schema_dir + os.sep + "double_buffered.yaml"
        )

    def load(self):
        """Load double buffered store data structures with information from YAML file."""
        self.name = ada.formatType(os.path.basename(self.model_name))
        self.description = None
        if "description" in self.data:
            self.description = self.data["description"]

        # The store keeps copies of a packed type, so that the size and layout of what
        # sits in memory are known from the model:
        self.type = self.data["type"]
        stored_type = datatype(name=self.type)
        if not self.type.endswith(".T") or not stored_type.model:
            raise ModelException(
                "Type '"
                + str(self.type)
                + "' is not allowed for a double buffered store. The type must be a big endian packed type, such as 'My_Record.T'."
            )
        self.type_package = stored_type.package
        self.type_model = stored_type.model
        self.dependencies.append(self.type_model.full_filename)
