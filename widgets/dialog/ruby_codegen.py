"""\
Ruby generator functions for wxDialog objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyDialogGenerator(wcodegen.RubyWidgetCodeWriter):
    def get_code(self, obj):
        return [], []

    def get_properties_code(self, obj):
        out = []
        if obj.title:
            out.append( 'set_title(%s)\n' % self.codegen.quote_str(obj.title) )
        if obj.icon:
            out.append( '_icon = Wx::Icon.new\n' )
            out.append( '_icon.copy_from_bitmap(%s)\n' % self.generate_code_bitmap(obj.icon) )
            out.append( 'set_icon(_icon)\n' )
        out.extend( self.codegen.generate_code_common_properties(obj) )
        return out

    def get_layout_code(self, obj):
        ret = []
        # set_affirmative_id and set_escape_id, if defined
        if obj.check_prop_truth("affirmative"):
            buttons = obj.find_children(obj.affirmative, "wxButton")
            if buttons: ret.append( "set_affirmative_id(%s.get_id)\n" % self.format_widget_access(buttons[0]) )
        if obj.check_prop_truth("escape"):
            buttons = obj.find_children(obj.escape, "wxButton")
            if buttons: ret.append( "set_escape_id(%s.get_id)\n" % self.format_widget_access(buttons[0]) )

        if ret: ret.append("\n")
        ret.append( 'self.layout\n' )  # with 'self', as there could be a local variable with this name
        if "centered" in obj.properties and obj.centered:
            ret.append( 'self.centre\n' )
        return ret


def initialize():
    klass = 'wxDialog'
    common.class_names['EditDialog'] = klass
    common.register('ruby', klass, RubyDialogGenerator(klass))
