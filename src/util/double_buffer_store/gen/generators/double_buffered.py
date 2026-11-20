import os.path
from base_classes.generator_base import generator_base
from generators.basic import basic_generator, add_basic_generators_to_module
from models import double_buffered

this_file_dir = os.path.dirname(os.path.realpath(__file__))
template_dir = os.path.join(this_file_dir, ".." + os.sep + "templates")

# The package that holds the store for the type:
add_basic_generators_to_module(
    double_buffered.double_buffered,
    ["double_buffered/name.ads", "double_buffered/name.adb"],
    module=globals(),
    template_dir=template_dir,
)


class double_buffered_copy_record_yaml(basic_generator, generator_base):
    """The packed record of one copy of the store."""
    def __init__(self):
        basic_generator.__init__(
            self,
            model_class=double_buffered.double_buffered,
            template_filename="double_buffered/name_copy.record.yaml",
            template_dir=template_dir,
        )


class double_buffered_record_yaml(basic_generator, generator_base):
    """The packed record of the store, which holds both copies."""
    def __init__(self):
        basic_generator.__init__(
            self,
            model_class=double_buffered.double_buffered,
            template_filename="double_buffered/name_record.record.yaml",
            template_dir=template_dir,
        )

    def depends_on(self, input_filename):
        # The store record is made of copy records, so the copy record must exist
        # before anything loads the store record:
        deps = basic_generator.depends_on(self, input_filename)
        deps.append(double_buffered_copy_record_yaml().output_filename(input_filename))
        return deps
