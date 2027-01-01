"""\
Ruby generator functions for wxNotebook objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyNotebookGenerator(wcodegen.RubyWidgetCodeWriter):
    def get_code(self, window):
        self._reset_vars()
        self._prepare_tmpl_content(window)

        id_name, id = self.codegen.generate_code_id(window)
        parent = self.format_parent_access(window)
        klass = window.get_instantiation_class(self.cn, self.cn_class)

        init = []
        if id_name: init.append(id_name)
        if window.IS_CLASS:
            init.append( '@%s = %s.new(%s, %s)\n' % (window.name, klass, parent, id) )
            return init, []

        init.append( '@%s = %s.new(%s, %s%s)\n' % (window.name, klass, parent, id, self.tmpl_dict['style']) )
        init += self.codegen.generate_code_common_properties(window)
        return init, []

    def get_layout_code(self, obj):
        # called for a toplevel class
        return self.codegen.generate_code_common_properties(obj)

    def get_code_per_child(self, obj, child):
        i = obj.children.index(child)
        label = obj.tabs[i][0]
        notebook = self.format_widget_access(obj)  # 'self' or '@notebook'
        if child.IS_SLOT:
            tab_win = "Wx::Panel.new(%s)" % notebook
        else:
            tab_win = '@%s' % child.name
        return ['%s.add_page(%s, %s)\n' % (notebook, tab_win, self.codegen.quote_str(label))]


def initialize():
    klass = 'wxNotebook'
    common.class_names['EditNotebook'] = klass
    common.class_names['NotebookPane'] = 'wxPanel'
    common.register('ruby', klass, RubyNotebookGenerator(klass))
