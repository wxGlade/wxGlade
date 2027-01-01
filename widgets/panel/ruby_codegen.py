"""\
Ruby generator functions for wxPanel objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyPanelGenerator(wcodegen.RubyWidgetCodeWriter):
    def get_code(self, panel):
        # this is not called for toplevel panels
        scrollable = panel.scrollable
        id_name, id = self.codegen.generate_code_id(panel)
        parent = self.format_parent_access(panel)
        klass = panel.get_instantiation_class(self.cn, self.cn_class)

        init = []
        if id_name: init.append(id_name)
        if panel.IS_CLASS:
            init.append( '@%s = %s.new(%s, %s)\n' % (panel.name, klass, parent, id) )
            return init, []

        style = panel.properties["style"].get_string_value() or 'wxTAB_TRAVERSAL'
        if scrollable or style != 'wxTAB_TRAVERSAL':
            style = self.cn_f(style)
            style = style and self.tmpl_flags % style
        else:
            style = ''
        init.append( '@%s = %s.new(%s, %s%s)\n' % (panel.name, klass, parent, id, style) )
        init.extend( self.codegen.generate_code_common_properties(panel) )
        if scrollable and panel.check_prop("scroll_rate"):
            init.append( '@%s.set_scroll_rate(%s)\n' % (panel.name, panel.scroll_rate) )
        return init, []

    def get_properties_code(self, obj):
        props_buf = self.codegen.generate_code_common_properties(obj)
        if obj.scrollable and obj.check_prop("scroll_rate"):
            props_buf.append( 'set_scroll_rate(%s)\n' % obj.scroll_rate )
        return props_buf

    def get_layout_code(self, obj):
        # called for toplevel panel
        ret = ['self.layout\n']  # with 'self', as there could be a local variable with this name
        if "centered" in obj.properties and obj.centered:
            ret.append( 'self.centre\n' )
        return ret


def initialize():
    klass = 'wxPanel'
    common.class_names['EditPanel'] = klass
    common.class_names['EditTopLevelPanel'] = klass
    common.class_names['EditScrolledWindow'] = 'wxScrolledWindow'
    common.class_names['EditTopLevelScrolledWindow'] = 'wxScrolledWindow'
    common.register('ruby', klass, RubyPanelGenerator(klass))
    common.register('ruby', 'wxScrolledWindow', RubyPanelGenerator(klass))
