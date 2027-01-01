"""\
Ruby generator functions for wxSplitterWindow objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubySplitterWindowGenerator(wcodegen.RubyWidgetCodeWriter):
    def _get_split_code(self, obj, obj_access):
        "return the lines to add the window(s)"
        win_1 = obj.window_1
        win_2 = obj.window_2
        orientation = obj.properties['orientation'].get_string_value()

        if win_1 and win_2:
            sash_pos = obj.sash_pos
            if sash_pos!="": sash_pos = ', %s' % sash_pos
            method = 'split_vertically' if orientation=='wxSPLIT_VERTICAL' else 'split_horizontally'
            return ['%s.%s(@%s, @%s%s)\n' % (obj_access, method, win_1, win_2, sash_pos)]

        win = win_1 or win_2
        if not win: return []
        return ['%s.set_split_mode(%s)\n' % (obj_access, self.cn(orientation)),
                '%s.init(@%s)\n' % (obj_access, win)]  # wxRuby3 name for Initialize

    def get_code(self, obj):
        self._reset_vars()
        self._prepare_tmpl_content(obj)

        init = []
        id_name, id = self.codegen.generate_code_id(obj)
        parent = self.tmpl_dict["parent"]
        klass = obj.get_instantiation_class(self.cn, self.cn_class)
        if id_name: init.append(id_name)

        if obj.IS_CLASS:
            init.append( '@%s = %s.new(%s, %s)\n' % (obj.name, klass, parent, id) )
            return init, []

        obj_access = '@%s' % obj.name
        init.append( '%s = %s.new(%s, %s%s)\n' % (obj_access, klass, parent, id, self.tmpl_dict['style']) )
        init.extend( self.codegen.generate_code_common_properties(obj) )
        init.extend( self._get_pane_code(obj, obj_access) )
        return init, self._get_split_code(obj, obj_access)

    def _get_pane_code(self, obj, obj_access):
        ret = []
        if obj.min_pane_size:
            ret.append( '%s.set_minimum_pane_size(%s)\n' % (obj_access, obj.min_pane_size) )
        if obj.properties["sash_gravity"].is_active():
            ret.append( '%s.set_sash_gravity(%s)\n' % (obj_access, obj.sash_gravity) )
        return ret

    def get_properties_code(self, obj):
        # called when the splitter is a class
        return self.codegen.generate_code_common_properties(obj) + self._get_pane_code(obj, 'self')

    def get_layout_code(self, obj):
        # called when the splitter is a class
        return self._get_split_code(obj, 'self')


def initialize():
    klass = 'wxSplitterWindow'
    common.class_names['EditSplitterWindow'] = klass
    common.class_names['SplitterPane'] = 'wxPanel'
    common.register('ruby', klass, RubySplitterWindowGenerator(klass))
