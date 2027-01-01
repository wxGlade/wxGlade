"""\
Ruby generator functions for wxMenuBar objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyMenubarGenerator(wcodegen.RubyWidgetCodeWriter):
    def get_properties_code(self, obj):
        return []

    def get_init_code(self, obj):
        out = []
        quote_str = self.codegen.quote_str
        id_declarations = []
        obj_name = self.format_widget_access(obj)

        def append_items(menu, items):
            for item in items:
                if item.name == '---':  # item is a separator
                    out.append( '%s.append_separator\n' % menu )
                    continue

                id_access = None  # default: access via item
                id_declaration, val = self.codegen.generate_code_id(None, item.id)
                if not id_declaration and ( not val or val == '-1'):
                    id = self.cn('wxID_ANY')
                else:
                    if id_declaration: id_declarations.append(id_declaration)
                    id = val
                    if val != self.cn('wxID_ANY'): id_access = val

                label = quote_str(item.label)
                help_str = quote_str(item.help_str)
                if item.children:
                    # a submenu
                    if item.name:
                        name = self.codegen.ruby_local(item.name)
                    else:
                        name = '%s_sub' % menu
                    out.append( '%s = Wx::Menu.new\n' % name )
                    append_items(name, item.children)
                    if id_access:
                        # with a user defined ID
                        out.append( '%s.append(Wx::MenuItem.new(%s, %s, %s, %s, Wx::ITEM_NORMAL, %s))\n' %
                                    (menu, menu, id, label, help_str, name) )
                    else:
                        out.append( '%s.append_sub_menu(%s, %s, %s)\n' % (menu, name, label, help_str) )
                    continue

                # append and optionally assign the returned item to a variable
                assignment = ''
                if item.name:
                    assignment = '@%s = ' % item.name
                    if not id_access: id_access = '@%s' % item.name
                elif item.handler and not id_access:
                    assignment = 'item = '
                    id_access = 'item'

                # checkable, radio or normal?
                if item.checkable: item_type = ', Wx::ITEM_CHECK'
                elif item.radio:   item_type = ', Wx::ITEM_RADIO'
                else:              item_type = ''
                out.append( '%s%s.append(%s, %s, %s%s)\n' % (assignment, menu, id, label, help_str, item_type) )

                if item.handler:
                    out.append( self.codegen.generate_code_bind(id_access, 'EVT_MENU', item.handler) )

        for m in obj.menus:
            menu = m.root
            if menu.name: name = '@%s' % menu.name
            else:         name = 'wxglade_tmp_menu'
            out.append( '%s = Wx::Menu.new\n' % name )
            if menu.children:
                append_items(name, menu.children)
            out.append( '%s.append(%s, %s)\n' % (obj_name, name, quote_str(menu.label)) )

        return id_declarations + out

    def get_code(self, obj):
        klass = obj.get_instantiation_class(self.cn, self.cn_class)
        code = [ '# Menu Bar\n', '@%s = %s.new\n' % (obj.name, klass) ]
        if not obj.IS_CLASS:  # if it's a class, then the menus will be generated in the class code
            code.extend( self.get_init_code(obj) )
        code.append( 'set_menu_bar(@%s)\n' % obj.name )
        code.append( '# Menu Bar end\n' )
        return code, []

    def get_event_handlers(self, obj):
        out = []

        def do_get(item):
            if item.handler and item.handler!="---":
                # first item is None -> just generate stub for item.handler, do not bind again
                out.append( (None, 'EVT_MENU', item.handler, 'wxCommandEvent') )
            for c in item.children or []:
                do_get(c)

        for menu in obj.menus:
            do_get(menu.root)
        return out


def initialize():
    klass = 'wxMenuBar'
    common.class_names['EditMenuBar'] = klass
    common.register('ruby', klass, RubyMenubarGenerator(klass))
