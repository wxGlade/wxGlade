"""\
Ruby generator functions for wxGrid objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyGridGenerator(wcodegen.RubyWidgetCodeWriter):
    def get_code(self, obj):
        id_name, id = self.codegen.generate_code_id(obj)
        parent = self.format_parent_access(obj)
        klass = obj.get_instantiation_class(self.cn, self.cn_class)

        init = []
        if id_name: init.append(id_name)
        init.append( '@%s = %s.new(%s, %s)\n' % (obj.name, klass, parent, id) )
        if not obj.IS_CLASS:  # for a class, the properties are set in the class code
            init += self.get_properties_code(obj)
        return init, []

    def get_properties_code(self, obj):
        codegen = self.codegen
        if not obj.create_grid: return []
        out = []
        name = self.format_widget_access(obj)
        rows_p = obj.properties["rows"]
        cols_p = obj.properties["columns"]
        rows    = rows_p.value
        columns = cols_p.value

        out.append( '%s.create_grid(%s, %s)\n' % (name, len(rows), len(columns)) )
        if obj.check_prop('row_label_size'): out.append( '%s.set_row_label_size(%s)\n' % (name, obj.row_label_size) )
        if obj.check_prop('col_label_size'): out.append( '%s.set_col_label_size(%s)\n' % (name, obj.col_label_size) )

        if obj.check_prop('label_font'): out.append( codegen.generate_code_font(obj, 'label_font', 'SetLabelFont') )
        if obj.check_prop('cell_font'):  out.append( codegen.generate_code_font(obj, 'cell_font', 'SetDefaultCellFont'))

        if not obj.enable_editing:     out.append( '%s.enable_editing(false)\n' % name )
        if not obj.enable_grid_lines:  out.append( '%s.enable_grid_lines(false)\n' % name )
        if not obj.enable_col_resize:  out.append( '%s.enable_drag_col_size(false)\n' % name )
        if not obj.enable_row_resize:  out.append( '%s.enable_drag_row_size(false)\n' % name )
        if not obj.enable_grid_resize: out.append( '%s.enable_drag_grid_size(false)\n' % name )

        if obj.check_prop('lines_color'):
            colour = codegen._string_to_colour(obj.lines_color)
            out.append( '%s.set_grid_line_colour(Wx::Colour.new(%s))\n' % (name, colour) )
        if obj.check_prop('label_bg_color'):
            colour = codegen._string_to_colour(obj.label_bg_color)
            out.append( '%s.set_label_background_colour(Wx::Colour.new(%s))\n' % (name, colour) )

        sel_mode = obj.properties["selection_mode"].get_string_value()
        if sel_mode and sel_mode != 'wxGrid.wxGridSelectCells':
            sel_mode = sel_mode.replace('wxGrid.wx', 'Wx::GRID::Grid::GridSelectionModes::')
            out.append( '%s.set_selection_mode(%s)\n' % (name, sel_mode) )

        # set columns
        for i, (label, size) in enumerate(columns):
            if cols_p._check_label(label, i):
                label = label.replace('\\n', '\n')
                out.append( '%s.set_col_label_value(%s, %s)\n' % (name, i, codegen.quote_str(label)) )
            if size>0:
                out.append( '%s.set_col_size(%s, %s)\n' % (name, i, size) )
        # set rows
        for i, (label, size) in enumerate(rows):
            if rows_p._check_label(label, i):
                label = label.replace('\\n', '\n')
                out.append( '%s.set_row_label_value(%s, %s)\n' % (name, i, codegen.quote_str(label)) )
            if size>0:
                out.append( '%s.set_row_size(%s, %s)\n' % (name, i, size) )

        out.extend( codegen.generate_code_common_properties(obj) )
        return out


def initialize():
    klass = 'wxGrid'
    common.class_names['EditGrid'] = klass
    common.register('ruby', klass, RubyGridGenerator(klass))
