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


def _bytes(number):
    return str(number) + (" byte" if number == 1 else " bytes")


def _is_power_of_two(number):
    return number > 0 and number & (number - 1) == 0


class memory_map_item(variable):
    """
    An item in a memory map, which is a packed type or a byte array. The item
    reserves a number of bytes in the map, at least the size of its type, and is
    placed at the first aligned address after the item listed before it.
    """
    def __init__(
        self,
        name,
        type,
        description=None,
        length=None,
        reserved_size=None,
        alignment=None,
    ):
        self.address = None
        self.alignment = alignment
        self.alignment_gap = 0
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
    def unused_reserved_size(self):
        """
        The number of reserved bytes that the type of this item does not use, or
        None if only the compiler knows the size of the type.
        """
        if self.type_size is None:
            return None
        return self.size - self.type_size

    @classmethod
    @throw_exception_with_lineno
    def from_item_data(cls, item_data):
        return cls(
            name=item_data["name"],
            type=item_data["type"],
            description=item_data.get("description"),
            length=item_data.get("length"),
            reserved_size=item_data.get("reserved_size"),
            alignment=item_data.get("alignment"),
        )


class memory_map_span(object):
    """
    A run of bytes in the layout of a memory map: the bytes reserved for an
    item, an alignment gap before an item, or the free bytes after the last item.
    """
    def __init__(self, kind, start_address, end_address, item=None):
        self.kind = kind
        self.start_address = start_address
        self.end_address = end_address
        self.size = end_address - start_address + 1
        self.item = item

    @property
    def is_item(self):
        return self.kind == "item"

    @property
    def is_alignment_gap(self):
        return self.kind == "alignment_gap"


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

        # Place the items one after another, in the order they are listed:
        next_free_address = self.start_address
        prev_item = None
        for item_data in self.data["items"]:
            item = None
            try:
                # Create item from yaml:
                item = memory_map_item.from_item_data(item_data)
                # Make sure item has a unique name:
                if item.name in self.items:
                    raise ModelException(
                        "Item list cannot contain duplicate item name '"
                        + str(item.name)
                        + "'."
                    )
                self._place(item, next_free_address)
                item.prev_item = prev_item
                prev_item = item
                next_free_address = item.end_address + 1
                # Add item to dictionary:
                self.items[item.name] = item
            except ModelException as e:
                raise ModelException(
                    "Error encountered loading item: "
                    + str(item if item is not None else item_data["name"])
                    + " - "
                    + str(e)
                )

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
        self.last_used_address = prev_item.end_address
        self._load_layout()

    def _place(self, item, next_free_address):
        """
        Give an item the first aligned address at or after next_free_address,
        and make sure the item fits in the memory map.
        """
        alignment = item.alignment if item.alignment is not None else self.alignment
        item.address = -(-next_free_address // alignment) * alignment
        item.alignment_gap = item.address - next_free_address
        if item.end_address > self.last_address:
            raise ModelException(
                "Item ("
                + _hex(item.address)
                + " - "
                + _hex(item.end_address)
                + ") does not fit in the memory map region ("
                + _hex(self.start_address)
                + " - "
                + _hex(self.last_address)
                + ")."
            )

    def _load_layout(self):
        """
        Describe every byte of the memory map region, in address order, as a list
        of spans, and total the bytes in each kind of span.
        """
        self.layout = []
        for item in self.items.values():
            if item.alignment_gap:
                self.layout.append(
                    memory_map_span(
                        "alignment_gap",
                        item.address - item.alignment_gap,
                        item.address - 1,
                        item,
                    )
                )
            self.layout.append(
                memory_map_span("item", item.address, item.end_address, item)
            )
        if self.last_used_address < self.last_address:
            self.layout.append(
                memory_map_span("free", self.last_used_address + 1, self.last_address)
            )

        self.reserved_bytes = sum(item.size for item in self.items.values())
        self.unused_reserved_bytes = sum(
            item.unused_reserved_size
            for item in self.items.values()
            if item.unused_reserved_size is not None
        )
        self.compiler_sized_items = [
            item for item in self.items.values() if item.type_size is None
        ]
        self.alignment_gap_bytes = sum(
            item.alignment_gap for item in self.items.values()
        )
        self.free_bytes = self.last_address - self.last_used_address
        self.layout_name_width = max(len(item.name) for item in self.items.values())

        self.layout_totals = (
            "Items reserve "
            + _bytes(self.reserved_bytes)
            + ", and "
            + str(self.unused_reserved_bytes)
            + " of them "
            + ("is" if self.unused_reserved_bytes == 1 else "are")
            + " unused"
        )
        if self.compiler_sized_items:
            count = len(self.compiler_sized_items)
            self.layout_totals += (
                " by the items the model can size ("
                + str(count)
                + (" items" if count > 1 else " item")
                + " sized by the compiler not counted)"
            )
        self.layout_totals += (
            ". Alignment gaps take "
            + _bytes(self.alignment_gap_bytes)
            + ", and "
            + _bytes(self.free_bytes)
            + (" is" if self.free_bytes == 1 else " are")
            + " free after the last item."
        )
