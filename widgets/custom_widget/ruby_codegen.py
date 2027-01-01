"""\
Ruby generator functions for CustomWidget objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen
from .codegen import format_ctor_arguments


class RubyCustomWidgetGenerator(wcodegen.RubyWidgetCodeWriter):
    def get_code(self, widget):
        self.codegen.have_extracode = True
        id_name, id = self.codegen.generate_code_id(widget)
        parent = self.format_parent_access(widget)

        init = []
        if id_name: init.append(id_name)
        arguments = format_ctor_arguments(widget.arguments, parent, id, widget.size)
        # the custom constructor is the complete method, e.g. 'MyModule.create_widget'
        ctor = widget.custom_ctor.strip() or '%s.new' % widget.instance_class
        init.append( '%s = %s(%s)\n' % (self.format_widget_access(widget), ctor, ", ".join(arguments)) )
        init += self.codegen.generate_code_common_properties(widget)
        return init, []


def initialize():
    klass = 'CustomWidget'
    common.class_names[klass] = klass
    common.register('ruby', klass, RubyCustomWidgetGenerator(klass))
