"""\
Ruby generator functions for wxToolBar objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyToolbarGenerator(wcodegen.RubyWidgetCodeWriter):
    def get_properties_code(self, obj):
        out = []
        obj_name = self.format_widget_access(obj)

        if obj.properties["bitmapsize"].is_active():
            w, h = obj.properties["bitmapsize"].get_tuple()
            out.append( '%s.set_tool_bitmap_size(Wx::Size.new(%s, %s))\n' % (obj_name, w, h) )
        if obj.properties["margins"].is_active():
            w, h = obj.properties["margins"].get_tuple()
            out.append( '%s.set_margins(%s, %s)\n' % (obj_name, w, h) )
        if obj.properties["packing"].is_active():
            out.append( '%s.set_tool_packing(%s)\n' % (obj_name, obj.packing) )
        if obj.properties["separation"].is_active():
            out.append( '%s.set_tool_separation(%s)\n' % (obj_name, obj.separation) )
        return out

    def get_init_code(self, obj):
        out = []
        ids = []
        obj_name = self.format_widget_access(obj)
        quote_str = self.codegen.quote_str

        for tool in obj.tools:
            if tool.id == '---':  # item is a separator
                out.append( '%s.add_separator\n' % obj_name )
                continue

            id_access = None  # default: access via tool.get_id
            id_declaration, val = self.codegen.generate_code_id(None, tool.id)
            if not id_declaration and (not val or val == '-1'):
                wid = self.cn('wxID_ANY')
            else:
                if id_declaration: ids.append(id_declaration)
                wid = val
                if val != self.cn('wxID_ANY'): id_access = val

            kinds = ['wxITEM_NORMAL', 'wxITEM_CHECK', 'wxITEM_RADIO']
            try:
                kind = kinds[int(tool.type)]
            except (IndexError, ValueError):
                kind = 'wxITEM_NORMAL'

            bmp1 = self.generate_code_bitmap(tool.bitmap1 or "empty:16,16")
            bmp2 = self.generate_code_bitmap(tool.bitmap2)

            # append and optionally assign the returned tool to a temporary variable
            assignment = ''
            if tool.handler and not id_access:
                assignment = 'tool = '
                id_access = 'tool.get_id'

            out.append( '%s%s.add_tool(%s, %s, %s, %s, %s, %s, %s)\n' %
                        (assignment, obj_name, wid, quote_str(tool.label), bmp1, bmp2, self.cn(kind),
                         quote_str(tool.short_help), quote_str(tool.long_help)) )
            if tool.handler:
                out.append( self.codegen.generate_code_bind(id_access, 'EVT_TOOL', tool.handler) )

        return ids + out

    def get_code(self, obj):
        "generate code for the toolbar of a wxFrame"
        klass = obj.get_instantiation_class(self.cn, self.cn_class)
        style = self.cn_f( obj.properties['style'].get_string_value() )
        if style: style = self.tmpl_flags % style

        code = ['# Tool Bar\n',
                '@%s = %s.new(self, Wx::ID_ANY%s)\n' % (obj.name, klass, style)]
        if not obj.IS_CLASS:  # if it's a class, then the tools will be generated in the class code
            # the size and margins need to be set before the tools are added
            code += self.get_properties_code(obj) + self.get_init_code(obj)
        code.append( 'set_tool_bar(@%s)\n' % obj.name )
        code.append( '@%s.realize\n' % obj.name )
        code.append( '# Tool Bar end\n' )
        return code, []

    def get_layout_code(self, obj):
        return ['%s.realize\n' % self.format_widget_access(obj)]

    def get_event_handlers(self, obj):
        ret = []
        for tool in obj.tools:
            if not tool.handler or tool.handler=="---": continue
            # first item is None -> just generate stub for item.handler, do not bind again
            ret.append( (None, 'EVT_TOOL', tool.handler, 'wxCommandEvent') )
        return ret


def initialize():
    klass = 'wxToolBar'
    common.class_names['EditToolBar'] = klass
    common.register('ruby', klass, RubyToolbarGenerator(klass))
