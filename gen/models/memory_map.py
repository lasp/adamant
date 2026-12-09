from models.exceptions import ModelException, throw_exception_with_lineno
from util import ada
from collections import OrderedDict
import os
from models.base import base
from models.submodels.variable import variable

BYTE_ARRAY_TYPE = "Basic_Types.Byte_Array"


class map_item(variable):
    """A memory map item. This is basically a variable, but with a few added fields."""
    def __init__(self, name, type, address=None, description=None):
        self.address = address
        self.prev_item = None
        super(map_item, self).__init__(
            name=name,
            type=type,
            description=description,
            value=None,
            default_value=None,
        )

        # Make sure the item is a packed type.
        if not (self.is_packed_type and self.type_model):
            raise ModelException(
                "Type '"
                + str(type)
                + "' is not allowed for memory map. Items must be packed types."
            )

        self.size = int(self.type_model.size / 8)

    @classmethod
    @throw_exception_with_lineno
    def from_item_data(cls, item_data):
        name = item_data["name"]
        type = item_data["type"]
        description = None
        if "description" in item_data:
            description = item_data["description"]
        address = None
        if "address" in item_data:
            address = item_data["address"]
        return cls(name=name, type=type, address=address, description=description)


def _is_byte_array(type):
    return ada.formatType(type) == BYTE_ARRAY_TYPE


def _hex(address):
    return "0x%08X" % address


def _is_power_of_two(number):
    return number > 0 and number & (number - 1) == 0


class memory_map_item(variable):
    """
    An item in a memory map, which is a packed type or a byte array. The item
    reserves a number of bytes in the map, and may be followed by padding that
    no other item may use.
    """
    def __init__(
        self,
        name,
        type,
        description=None,
        length=None,
        address=None,
        reserved_size=None,
        padding=None,
        alignment=None,
    ):
        self.address = address
        self.alignment = alignment
        self.padding = padding if padding is not None else 0
        self.prev_item = None
        super(memory_map_item, self).__init__(
            name=name,
            type=type,
            description=description,
            value=None,
            default_value=None,
        )

        self.is_byte_array = _is_byte_array(type)
        self.length = None
        if self.is_byte_array:
            self.type_size = self._load_byte_array_length(length)
        else:
            self.type_size = self._load_packed_type_size(length)

        self.size = self._load_reserved_size(reserved_size)

        if self.padding < 0:
            raise ModelException(
                "Item padding must not be negative, but is: " + str(self.padding)
            )
        if self.alignment is not None and not _is_power_of_two(self.alignment):
            raise ModelException(
                "Item alignment must be a power of two, but is: "
                + str(self.alignment)
            )

    def _load_byte_array_length(self, length):
        """
        Store the length of a byte array as it is written in Ada, and return the
        length in bytes, or None if only the compiler can evaluate it.
        """
        if length is None:
            raise ModelException(
                "A '" + BYTE_ARRAY_TYPE + "' item must specify a 'length'."
            )
        if isinstance(length, float):
            raise ModelException(
                "Item length must be an integer or an Ada expression, but is: "
                + str(length)
            )
        try:
            length = int(str(length), 0)
        except ValueError:
            self.length = str(length).strip()
            if not self.length:
                raise ModelException("Item length must not be empty.")
            return None
        if length < 1:
            raise ModelException(
                "Item length must be at least 1 byte, but is: " + str(length)
            )
        self.length = str(length)
        return length

    def _load_packed_type_size(self, length):
        """Return the size in bytes of the packed type of this item."""
        if not (self.is_packed_type and self.type_model):
            raise ModelException(
                "Type '"
                + str(self.type)
                + "' is not allowed for memory map. Items must be packed types or '"
                + BYTE_ARRAY_TYPE
                + "'."
            )
        if length is not None:
            raise ModelException(
                "A 'length' is only allowed for a '"
                + BYTE_ARRAY_TYPE
                + "' item, but the type is '"
                + str(self.type)
                + "'."
            )
        return int(self.type_model.size / 8)

    def _load_reserved_size(self, reserved_size):
        """Return the number of bytes this item reserves in the memory map."""
        if reserved_size is None:
            if self.type_size is None:
                raise ModelException(
                    "The length '"
                    + self.length
                    + "' is not known to the model, so the item must specify a 'reserved_size'."
                )
            return self.type_size
        if reserved_size < 1:
            raise ModelException(
                "Item reserved_size must be at least 1 byte, but is: "
                + str(reserved_size)
            )
        if self.type_size is not None and reserved_size < self.type_size:
            raise ModelException(
                "Item reserved_size of "
                + str(reserved_size)
                + " bytes is too small to hold type '"
                + str(self.type)
                + "' of size "
                + str(self.type_size)
                + " bytes."
            )
        return reserved_size

    @property
    def end_address(self):
        """The address of the last byte reserved for this item."""
        return self.address + self.size - 1

    @property
    def padding_end_address(self):
        """The address of the last byte that no other item may use."""
        return self.end_address + self.padding

    @classmethod
    @throw_exception_with_lineno
    def from_item_data(cls, item_data):
        return cls(
            name=item_data["name"],
            type=item_data["type"],
            description=item_data.get("description"),
            length=item_data.get("length"),
            address=item_data.get("address"),
            reserved_size=item_data.get("reserved_size"),
            padding=item_data.get("padding"),
            alignment=item_data.get("alignment"),
        )


class memory_map(base):
    """
    This is the object model for a memory map. It extracts data from an
    input file and stores the data as object member variables.
    """
    def __init__(self, filename):
        """
        Initialize the packed type object, ingest data, and check it by
        calling the base class init function.
        """
        # Load the object from the file:
        super(memory_map, self).__init__(
            filename, os.environ["SCHEMAPATH"] + "/memory_map.yaml"
        )

    def load(self):
        """Load record specific data structures with information from YAML file."""
        # Initialize object members:
        self.name = None
        self.description = None
        self.preamble = None
        self.items = OrderedDict()
        self.includes = []

        # Populate the object with the contents of the
        # file data:
        self.start_address = self.data["start_address"]
        self.length = self.data["length"]
        self.last_address = self.start_address + self.length - 1
        self.name = ada.formatType(os.path.basename(self.model_name))
        if "description" in self.data:
            self.description = self.data["description"]
        if "preamble" in self.data:
            self.preamble = self.data["preamble"]
        if "with" in self.data and self.data["with"]:
            self.includes = list(self.data["with"])
        self.alignment = self.data.get("alignment", 1)
        if not _is_power_of_two(self.alignment):
            raise ModelException(
                "Memory map alignment must be a power of two, but is: "
                + str(self.alignment)
            )

        # Load the items in the order they are listed, and assign addresses:
        listed_items = OrderedDict()
        next_free_address = self.start_address
        for item_data in self.data["items"]:
            item = None
            try:
                # Create item from yaml:
                item = memory_map_item.from_item_data(item_data)
                # Make sure item has a unique name:
                if item.name in listed_items:
                    raise ModelException(
                        "Item list cannot contain duplicate item name '"
                        + str(item.name)
                        + "'."
                    )
                self._place(item, next_free_address)
                next_free_address = item.padding_end_address + 1
                # Add item to dictionary:
                listed_items[item.name] = item
            except ModelException as e:
                raise ModelException(
                    "Error encountered loading item: "
                    + str(item if item is not None else item_data["name"])
                    + " - "
                    + str(e)
                )

        self.items = OrderedDict(
            sorted(listed_items.items(), key=lambda item: item[1].address)
        )
        self._check_for_overlap()

        self.num_items = len(self.items)
        self.type_includes = list(
            OrderedDict.fromkeys(
                [f.type_package for f in self.items.values() if f.type_package]
            )
        )
        for item in self.items.values():
            if item.type_model:
                self.dependencies.extend(
                    [item.type_model.full_filename] + item.type_model.get_dependencies()
                )
        self.last_used_address = max(
            item.end_address for item in self.items.values()
        )

    def _place(self, item, next_free_address):
        """
        Give an item without an address the first aligned address at or after
        next_free_address, and make sure the item fits in the memory map.
        """
        if item.address is None:
            alignment = item.alignment if item.alignment is not None else self.alignment
            item.address = -(-next_free_address // alignment) * alignment
        elif item.alignment is not None and item.address % item.alignment != 0:
            raise ModelException(
                "Item address "
                + _hex(item.address)
                + " is not a multiple of its alignment of "
                + str(item.alignment)
                + " bytes."
            )

        region = (
            "the memory map region ("
            + _hex(self.start_address)
            + " - "
            + _hex(self.last_address)
            + ")."
        )
        if item.address < self.start_address or item.end_address > self.last_address:
            raise ModelException(
                "Item ("
                + _hex(item.address)
                + " - "
                + _hex(item.end_address)
                + ") does not fit in "
                + region
            )
        if item.padding_end_address > self.last_address:
            raise ModelException(
                "Item padding ("
                + _hex(item.end_address + 1)
                + " - "
                + _hex(item.padding_end_address)
                + ") does not fit in "
                + region
            )

    def _check_for_overlap(self):
        """
        Link each item to the item before it in address order, and make sure
        that no item starts within that item or its padding.
        """
        prev_item = None
        for item in self.items.values():
            item.prev_item = prev_item
            if prev_item and item.address <= prev_item.padding_end_address:
                this_item = (
                    'Memory map item "'
                    + str(item.name)
                    + '" ('
                    + _hex(item.address)
                    + " - "
                    + _hex(item.end_address)
                    + ") "
                )
                if item.address <= prev_item.end_address:
                    raise ModelException(
                        this_item
                        + 'overlaps item "'
                        + str(prev_item.name)
                        + '" ('
                        + _hex(prev_item.address)
                        + " - "
                        + _hex(prev_item.end_address)
                        + ")."
                    )
                raise ModelException(
                    this_item
                    + 'is in the padding of item "'
                    + str(prev_item.name)
                    + '" ('
                    + _hex(prev_item.end_address + 1)
                    + " - "
                    + _hex(prev_item.padding_end_address)
                    + ")."
                )
            prev_item = item
