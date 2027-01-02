"""\
Ruby code generator; the generated code is for wxRuby3, see https://github.com/mcorino/wxRuby3

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import codecs, os, os.path, re
from codegen import BaseLangCodeWriter, BaseSourceFileContent
import wcodegen, compat


class SourceFileContent(BaseSourceFileContent):

    rec_block_start = re.compile(
        r'^(?P<spaces>\s*)'                     # leading spaces
        r'#\s*'                                 # comment sign
        r'begin\s+wxGlade:\s*'                  # "begin wxGlade:" statement and trailing spaces
        r'(?P<classname>[a-zA-Z_]+\w*)??'       # class or function name (non-greedy)
        r'[.]?'                                 # separator between class and function / block (non-greedy)
        r'(?P<block>\w+)'                       # function / block name
        r'\s*$' )                               # trailing spaces

    rec_block_end = re.compile(
        r'^\s*'                                 # leading spaces
        r'#\s*'                                 # comment sign
        r'end\s+wxGlade'                        # "end wxGlade" statement
        r'\s*$' )                               # trailing spaces

    rec_class_decl = re.compile(
        r'^\s*'                                 # leading spaces, e.g. if inside a module
        r'class\s+(?:\w+::)*([A-Z]\w*)'         # "class <name>" statement
        r'\s*(?:<[^<].*)?(?:#.*)?$' )           # optional base class and comment

    rec_class_end = re.compile(
        r'^\s*#\s*end of class\s+(\w+)\s*$' )   # marker, to be followed by the final "end"

    rec_event_handler = re.compile(
        r'^\s*'                                            # leading spaces
        r'def\s+(?P<handler>[A-Za-z_]+\w*)'                # event handler name
        r'\s*(?:\(.*\))?'                                  # optional function parameters
        r'\s*'                                             # optional spaces
        r'#\s*wxGlade:\s*(?P<class>\w+)\.<event_handler>'  # wxGlade event handler statement with class name
        r'\s*$' )                                          # trailing spaces

    def build_untouched_content(self):
        BaseSourceFileContent.build_untouched_content(self)
        inside_block = False
        inside_comment = False  # inside of =begin ... =end
        tmp_in = self._load_file(self.name)
        out_lines = []
        for line in tmp_in:
            if line.endswith("\r\n"):  # normalize line ending for files on Windows
                line = "%s\n"%line[:-2]

            if inside_block:
                # ignore all the lines inside a wxGlade block
                if self.rec_block_end.match(line):
                    inside_block = False
                continue

            if inside_comment or re.match(r'=begin(\s|$)', line):
                inside_comment = not re.match(r'=end(\s|$)', line)
                out_lines.append(line)
                continue

            result = self.rec_class_decl.match(line)
            if result:
                if not self.class_name:
                    # this is the first class declared in the file: insert the new ones before this
                    out_lines.append('<%swxGlade insert new_classes>' % self.nonce)
                    self.new_classes_inserted = True
                self.class_name = self.format_classname( result.group(1) )
                self.classes.add( self.class_name )  # add the found class to the list of classes of this module
                out_lines.append(line)
                continue

            result = self.rec_block_start.match(line)
            if result:
                # replace the lines inside a wxGlade block with a tag that will be used later by add_class
                which_class = result.group('classname')
                which_block = result.group('block')
                if not which_class:
                    which_class = self.class_name
                else:
                    which_class = self.format_classname(which_class)
                self.spaces[which_class] = result.group('spaces')
                inside_block = True
                if not self.class_name:
                    out_lines.append('<%swxGlade replace %s>' % (self.nonce, which_block))
                else:
                    out_lines.append('<%swxGlade replace %s %s>' % (self.nonce, which_class, which_block))
                continue

            result = self.rec_event_handler.match(line)
            if result:
                which_class = self.format_classname(result.group('class'))
                self.event_handlers.setdefault( which_class, set() ).add( result.group('handler') )

            result = self.rec_class_end.match(line)
            if result:
                # add extra event handlers here...
                # use the name from the marker, as there might be a nested class
                which_class = self.format_classname(result.group(1))
                out_lines.append('<%swxGlade event_handlers %s>' % (self.nonce, which_class))
            out_lines.append(line)

        if not self.new_classes_inserted:
            # if we are here, the previous ``version'' of the file did not  contain any class,
            # so we must add the new_classes tag at the end of the file
            out_lines.append('<%swxGlade insert new_classes>' % self.nonce)

        # set the ``persistent'' content of the file
        self.content = out_lines

    def format_classname(self, class_name):
        "The file contains the valid Ruby name, e.g. 'MyFrame' for 'myFrame'; return the name as used in the project."
        return self.code_writer.class_names.get(class_name, class_name)


class RubyCodeWriter(BaseLangCodeWriter, wcodegen.RubyMixin):
    "Code writer class for writing Ruby code out of the designed GUI elements"

    _code_statements = {'backgroundcolour': "%(objname)s.set_background_colour(%(value)s)\n",
                        'disabled':         "%(objname)s.enable(false)\n",
                        'focused':          "%(objname)s.set_focus\n",
                        'foregroundcolour': "%(objname)s.set_foreground_colour(%(value)s)\n",
                        'hidden':           "%(objname)s.hide\n",
                        'setfont':          "%(objname)s.set_font(%(cnfont)s.new(%(size)s, %(family)s, "
                                            "%(style)s, %(weight)s, %(underlined)s, %(face)s))\n",
                        'tooltip':          "%(objname)s.set_tool_tip(%(tooltip)s)\n",
                        'wxcolour':         "Wx::Colour.new(%(value)s)",
                        'wxnullcolour':     "wxNullColour",
                        'wxsystemcolour':   "Wx::SystemSettings.get_colour(%(value)s)"}

    # The event methods of wxRuby3 that do not have an ID as first argument, as listed for Wx::EvtHandler
    _events_wo_id = set("""
        activate activate_app aui_pane_activated aui_pane_button aui_pane_close aui_pane_maximize aui_pane_minimize
        aui_pane_restore aui_render calculate_layout char char_hook child_focus close context_menu dialup_connected
        dialup_disconnected dpi_changed drop_files end_session enter_window erase_background fullscreen
        grid_cell_changed grid_cell_changing grid_cell_left_click grid_cell_left_dclick grid_cell_right_click
        grid_cell_right_dclick grid_col_auto_size grid_col_move grid_col_size grid_col_sort grid_editor_created
        grid_editor_hidden grid_editor_shown grid_label_left_click grid_label_left_dclick grid_label_right_click
        grid_label_right_dclick grid_range_selected grid_range_selecting grid_row_auto_size grid_row_move grid_row_size
        grid_select_cell grid_tabbing hibernate iconize idle init_dialog joy_button_down joy_button_up joy_move
        joy_zmove joystick_events key_down key_up kill_focus leave_window left_dclick left_down left_up magnify maximize
        menu_close menu_highlight_all menu_open middle_dclick middle_down middle_up motion mouse_aux1_dclick
        mouse_aux1_down mouse_aux1_up mouse_aux2_dclick mouse_aux2_down mouse_aux2_up mouse_events mousewheel move
        move_end move_start moving navigation_key paint query_end_session query_layout_info right_dclick right_down
        right_up scroll scroll_bottom scroll_changed scroll_linedown scroll_lineup scroll_pagedown scroll_pageup
        scroll_thumbrelease scroll_thumbtrack scroll_top scrollwin scrollwin_bottom scrollwin_linedown scrollwin_lineup
        scrollwin_pagedown scrollwin_pageup scrollwin_thumbrelease scrollwin_thumbtrack scrollwin_top set_cursor
        set_focus show size sys_colour_changed taskbar_click taskbar_left_dclick taskbar_left_down taskbar_left_up
        taskbar_move taskbar_right_dclick taskbar_right_down taskbar_right_up window_create window_destroy""".split())

    # The events that have a different name or that are only available under their new name
    _events_renamed = {'calendar_day':           'calendar_sel_changed',
                       'calendar_month':         'calendar_page_changed',
                       'calendar_year':          'calendar_page_changed',
                       'grid_cell_change':       'grid_cell_changed',
                       'grid_range_select':      'grid_range_selected',
                       'searchctrl_cancel_btn':  'search_cancel',
                       'searchctrl_search_btn':  'search',
                       'tree_end_rdrag':         'tree_end_drag'}

    class_separator = '.'

    indent_level_func_body = 2

    language_note = '# To get wxRuby3 visit https://github.com/mcorino/wxRuby3\n' \
                    '#\n'

    name_ctor = 'initialize'

    shebang = '#!/usr/bin/env ruby\n'

    SourceFileContent = SourceFileContent

    import_gettext = "require 'gettext'\ninclude GetText\n"  # a single string, as the order is important

    tmpl_encoding = "# -*- coding: %s -*-\n#\n"
    tmpl_sizeritem = '%s.add(%s, %s, %s, %s)\n'
    tmpl_sizeritem_button = '%s.add_button(%s)\n'
    tmpl_gridbagsizeritem = '%s.add(%s, Wx::GBPosition.new%s, Wx::GBSpan.new%s, %s, %s)\n'
    tmpl_gridbagsizerspacer = '%s.add(%s, %s, Wx::GBPosition.new%s, Wx::GBSpan.new%s, %s, %s)\n'
    tmpl_spacersize = '%s, %s'
    tmpl_style = '%(tab)skwds[:style] = %(style)s\n'
    tmpl_toplevel_style = '%(tab)skwds[:style] = kwds.fetch(:style, 0) | %(style)s\n'
    tmpl_style0 = '%(tab)skwds[:style] = 0\n'
    tmpl_toplevel_style0 = '%(tab)skwds[:style] = kwds.fetch(:style, 0)\n'
    tmpl_appfile = """\
%(overwrite)s\
%(header_lines)s\
%(import_gettext)s\
require_relative '%(top_win_module)s'\n\n"""

    def _init_vars(self):
        BaseLangCodeWriter._init_vars(self)
        self.class_names = {}  # Ruby class name -> class name in the project, if these are different

    def _get_app_template(self, app, top_win):
        'build template string for application'
        klass = app.klass
        if not self.app_name and not klass: return None
        is_dialog = top_win.WX_CLASS=="wxDialog"

        def get_init_code(tab, name):
            # the body of App#on_init; if it returns false, the application will exit
            ret = [tab + name + ' = %(top_win_class)s.new(nil, Wx::ID_ANY, "")']
            if is_dialog:
                return ret + [tab + name + '.show_modal', tab + name + '.destroy', tab + 'false']
            return ret + [tab + 'self.set_top_window(%s)'%name, tab + name + '.show', tab + 'true']

        ret = ['']
        if klass:
            # create application class
            ret += ['class %(klass)s < Wx::App',
                    '%(tab)sdef on_init'
                    ] + get_init_code('%(tab)s%(tab)s', '@%(top_win)s') + [
                    '%(tab)send',
                    '']
            if self._mark_blocks:
                ret.append( '%(tab)s# end of class %(klass)s' )
            ret += ['end', '']

        if self.app_name:
            # instantiate application class or use Wx::App directly
            ret.append( 'if __FILE__ == $0' )
            if self._use_gettext:
                # wxRuby3 requires UTF-8; by default, translations would be returned in the encoding of the locale
                ret.append( '%(tab)sbindtextdomain("%(textdomain)s", output_charset: "UTF-8") '
                            '# replace with the appropriate catalog name\n' )
            if klass:
                ret.append( '%(tab)s%(app_variable)s = %(klass)s.new' )
                ret.append( '%(tab)s%(app_variable)s.run' )
            else:
                ret.append( '%(tab)sWx::App.run do' )
                ret += get_init_code('%(tab)s%(tab)s', '%(top_win_variable)s')
                ret.append( '%(tab)send' )
            ret += ['end', '']
        return '\n'.join(ret)

    def init_lang(self, app):
        # wxRuby3 requires at least wxWidgets 3.2, so the names and styles that are specific to 2.8 can't be used
        self.for_version = max(self.for_version, (3, 0))

        self.header_lines.append("require 'wx'\n")

        # these depend on the indentation
        tab = self.tabs(1)
        self.tmpl_cfunc_end = tab + 'end\n'
        self.tmpl_class_end = '\n' + tab + '%(comment)s end of class %(klass)s\nend\n'
        self.tmpl_class_end_nomarker = 'end\n'

        def collect_class_names(obj):
            if obj.IS_TOPLEVEL or obj.check_prop_truth("class"):
                self.class_names[self.cn_class(obj.klass)] = obj.klass
            for child in obj.get_all_children():
                if not child.IS_SLOT: collect_class_names(child)
        for toplevel in app.children or []:
            collect_class_names(toplevel)

    def add_app(self, app, top_win):
        # add language specific mappings
        self.lang_mapping = {'import_gettext': self.import_gettext if self._use_gettext else ''}
        if self.app_name:
            # local variables can't start with an upper case letter
            self.lang_mapping['app_variable'] = self._format_name(self.app_name)
        if top_win:
            self.lang_mapping['top_win_module'] = self._get_module_name(top_win.klass)
            self.lang_mapping['top_win_variable'] = self._format_name(top_win.name)
        BaseLangCodeWriter.add_app(self, app, top_win)

    def generate_code_ctor(self, code_obj, is_new, tab):
        # generate code for the class constructor, including all children
        code_lines = []
        write = lambda s: code_lines.append(s if s.strip() else '\n')

        builder = self.obj_builders[code_obj.WX_CLASS]
        mycn = getattr(builder, 'cn', self.cn)
        mycn_f = getattr(builder, 'cn_f', self.cn_f)
        fmt_klass = self.cn_class( code_obj.get_prop_value("class", code_obj.WX_CLASS) )

        if self._use_gettext:
            self.classes[code_obj].dependencies.add(self.import_gettext)

        # custom base classes support
        custom_base = None
        if code_obj.check_prop_nodefault('custom_base'):
            custom_base = code_obj.custom_base.strip() or None

        # generate constructor code
        if is_new:
            # Ruby has single inheritance only: the first one is the base class, the others need to be modules
            bases = [b.strip() for b in custom_base.split(',')]  if custom_base else  [mycn(code_obj.WX_CLASS)]
            write('\nclass %s < %s\n' % (fmt_klass, bases[0]))
            for module in bases[1:]:
                write(self.tabs(1) + 'include %s\n' % module)
            if bases[1:]: write('\n')
            write(self.tabs(1) + 'def initialize(*args, **kwds)\n')
        elif custom_base:
            # custom base classes set, but "overwrite existing sources" not set. Issue a warning about this
            self.warning( '%s has custom base classes, but you are not overwriting '
                          'existing sources: please check that the resulting code is correct!' % code_obj.name )

        if self._mark_blocks:
            # constructor begin tag
            write(self.tmpl_block_begin % {'class_separator': self.class_separator, 'comment_sign': self.comment_sign,
                                           'function':self.name_ctor, 'klass':fmt_klass, 'tab':tab} )

        # the optional initial code from the code properties
        if self._check_code_prop(code_obj, "extracode_pre"):
            for l in code_obj.properties["extracode_pre"].get_lines():
                write(tab + l)

        style_p = code_obj.properties.get("style")
        if style_p:
            m_style = mycn_f( style_p.get_string_value() )
            write(self._format_style(m_style, code_obj) % {'style': m_style, 'tab': tab} )

        write(tab + 'super(*args, **kwds)\n')

        # set size here to avoid problems with splitter windows
        if code_obj.check_prop('size'):
            write( tab + self.generate_code_size(code_obj) )
        if code_obj.check_prop('min_size'):
            write( tab + self.generate_code_size(code_obj, code_obj.min_size, "SetMinSize") )

        for l in builder.get_properties_code(code_obj):
            write(tab + l)

        if self._check_code_prop(code_obj, "extraproperties"):
            for l in self.generate_code_extraproperties(code_obj):
                write(tab + l)

        # the initial and final code for the contained elements
        for l in self.classes[code_obj].init:
            write(tab + l)
        if self.classes[code_obj].final:
            write(tab + "\n")
            for l in self.classes[code_obj].final:
                write(tab + l)

        # now check if there is initial and final code for the element itself
        for l in builder.get_init_code(code_obj):
            write(tab + l)

        for l in builder.get_layout_code(code_obj):
            write(tab + l)

        # the optional final code from the code properties
        if self._check_code_prop(code_obj, "extracode_post"):
            for l in code_obj.properties["extracode_post"].get_lines():
                write(tab + l)

        return code_lines

    def format_event_handler(self, handler):
        """Return the event handler to be used as argument for the evt_... methods.
        This may be the name of a method, an expression like 'Wx.get_app.method(:on_exit)' or a Ruby lambda.
        None is returned for a Python lambda."""
        if re.match(r'lambda\b', handler):
            if re.match(r'lambda\s*(\{|do\b)', handler): return handler
            return None
        if "." in handler: return handler
        return ':%s' % handler

    def generate_code_bind(self, obj_access, event, handler):
        """Return the code line to bind an event.

        obj_access: string to access the object or the ID; 'self' for the class itself
        event: name, e.g. 'EVT_BUTTON'
        handler: name of the method or expression or lambda"""
        fmt_handler = self.format_event_handler(handler)
        if fmt_handler is None:
            self.warning( 'Event handler "%s" is not valid for Ruby' % handler )
            return '# WARNING: %s not bound, as the handler is not valid for Ruby: %s\n' % (event, handler)

        if event.startswith('Wx::'): event = event[4:]
        if not event.startswith('EVT_'):
            # user defined event type with a scope, e.g. 'MyModule.EVT_SOMETHING'
            event = event.replace('.', '::')
            if obj_access=='self': obj_access = self.cn('wxID_ANY')
            return 'evt_command(%s, %s, %s)\n' % (obj_access, event, fmt_handler)

        name = event[4:].lower()
        if name.startswith('grid_cmd_'):
            # wxRuby3 has only few of these, but the others can be bound to the grid itself
            name = 'grid_' + name[9:]
        name = self._events_renamed.get(name, name)

        if name in self._events_wo_id:
            # there's no ID, so this needs to be bound to the object itself
            if obj_access=='self': return 'evt_%s(%s)\n' % (name, fmt_handler)
            if fmt_handler.startswith(':'): fmt_handler = 'method(%s)' % fmt_handler
            return '%s.evt_%s(%s)\n' % (obj_access, name, fmt_handler)

        if obj_access=='self': obj_access = self.cn('wxID_ANY')
        return 'evt_%s(%s, %s)\n' % (name, obj_access, fmt_handler)

    def generate_code_event_bind(self, code_obj, tab, event_handlers):
        code_lines = []
        if event_handlers: code_lines.append('\n')
        for obj, event, handler, unused in event_handlers:
            if obj is None: continue  # bound already, the entry is just for creation of the method stub
            code_lines.append( tab + self.generate_code_bind(self.format_generic_access(obj), event, handler) )
        return code_lines

    def generate_code_event_handler(self, code_obj, is_new, tab, prev_src, event_handlers):
        # generate default event handler, calling event.skip
        # Ruby has two indentation levels: first for method declaration, second for method body
        stub = [self.tabs(1), "def %(handler)s(event)"]
        if self._mark_blocks: stub.append("  # wxGlade: %(klass)s.<event_handler>")
        stub.append( """\n%(tab)sputs "Event handler '%(handler)s' not implemented!"\n""" )
        stub.append( '%(tab)sevent.skip\n' )
        stub.append( self.tabs(1) + 'end\n' )
        # separate by an empty line; in an existing file, there is one before the 'end of class' marker already
        if prev_src and not is_new:
            stub.append('\n')
        else:
            stub.insert(0, '\n')
        self.tmpl_func_event_stub = "".join(stub)

        # no method to be created for lambdas and for expressions
        event_handlers = [h for h in event_handlers if (self.format_event_handler(h[2]) or "").startswith(":")]
        return BaseLangCodeWriter.generate_code_event_handler( self, code_obj, is_new, tab, prev_src, event_handlers )

    def generate_code_extraproperties(self, obj):
        objname = self.format_generic_access(obj)
        ret = []
        for name, value in obj.extraproperties:
            method = self.ruby_method( 'Set' + name[0].upper() + name[1:] )
            ret.append( '%s.%s(%s)\n' % (objname, method, value) )
        return ret

    def _format_bool(self, value):
        return 'true' if value else 'false'

    def generate_code_font(self, obj, prop_name="font", method=None):
        stmt = BaseLangCodeWriter.generate_code_font(self, obj, prop_name)
        if method is not None:
            stmt = stmt.replace( '.set_font(', '.%s('%self.ruby_method(method), 1 )
        return stmt

    def _format_id_name(self, name):
        "IDs are constants, so the first letter must be upper case"
        if name.startswith('self.'): return '@' + name[5:]
        if re.match(r'[A-Za-z_]\w*$', name):
            name = name.lstrip('_')
            return name[:1].upper() + name[1:]
        return name

    def generate_code_id(self, obj, id=None):
        if id is None:
            id = obj.window_id
        if not id:
            if obj is not None and obj.check_prop_truth("stockitem"):
                return '', self.cn("wxID_" + obj.stockitem)
            return '', self.cn('wxID_ANY')
        id = str(id)
        tokens = id.split('=', 1)
        if len(tokens) != 2:
            # we assume name is declared elsewhere
            name = self.cn(tokens[0].strip())
            return '', name if name.startswith('Wx::') else self._format_id_name(name)
        name, val = tokens
        name = name.strip()
        val = val.strip()
        if not name:
            return '', self.cn(val)
        if val == '?':
            val = self.cn('wxNewId()')
        else:
            val = self.cn(val)
        name = self._format_id_name(name)
        if re.match(r'[A-Z]\w*$', name):
            # a constant can't be assigned inside of a method, so it needs to be defined like this
            return 'Object.const_set(:%s, %s) unless Object.const_defined?(:%s)\n' % (name, val, name), name
        return '%s = %s\n' % (name, val), name

    def generate_code_size(self, obj, size=None, method=None):
        objname = self.format_generic_access(obj)
        if size is None:
            size = obj.properties["size"].get_string_value()
        use_dialog_units = (size[-1] == 'd')
        if method is None:
            method = 'SetMinSize'  if obj.parent_window  else  'SetSize'
        method = self.ruby_method(method)

        if use_dialog_units:
            return '%s.%s(%s.convert_dialog_to_pixels(Wx::Size.new(%s)))\n' % (objname, method, objname, size[:-1])
        return '%s.%s(Wx::Size.new(%s))\n' % (objname, method, size)

    def _get_encoding_name(self):
        """Ruby would not load a file with an unknown encoding name in the magic comment.

        So Python aliases like UTF8 or LATIN-1 need to be replaced. Except for the cases handled here, Ruby knows the
        names returned by codecs.lookup, if it does support the encoding at all. Ruby ignores the case."""
        name = codecs.lookup(self.app_encoding).name.upper()
        if name.startswith('ISO8859-'):
            return name.replace('ISO8859-', 'ISO-8859-')
        if name.startswith('EUC_'):
            return name.replace('_', '-')  # e.g. EUC-JP
        if name.startswith('MAC-'):
            return name.replace('-', '')  # e.g. MACROMAN
        if name == 'BIG5HKSCS':
            return 'BIG5-HKSCS'
        return name

    def _escape(self, s):
        """Escape a string for use inside of double quotes, except for quotes and backslashes.

        "#{...}", "#@..." and "#$..." would be replaced by Ruby.

        With UTF-8 as file encoding, the string is not modified otherwise. With other encodings, all non-ASCII characters
        are escaped as \\u{...}. This ensures that the resulting string is always UTF-8, as required by wxRuby3."""
        # convert all strings to unicode first
        if not isinstance(s, compat.unicode):
            s = s.decode(self.app_encoding)
        s = re.sub(r'#(?=[{@$])', r'\\#', s)
        if self.app_encoding.upper() not in ('UTF-8', 'UTF8'):
            s = "".join( [c if ord(c)<128 else '\\u{%x}'%ord(c) for c in s] )
        return s

    def _quote_str(self, s, translate=True):
        "see: BaseLangCodeWriter._quote_str for additional details"
        s = self._escape(s)
        if self._use_gettext and translate:
            return '_("%s")' % s
        return '"%s"' % s

    def quote_path(self, s):
        s = s.replace('\\', '\\\\').replace('"', r'\"')
        return '"%s"' % self._escape(s)

    def add_object_format_name(self, name):
        return '#@%s' % name

    def _format_name(self, name):
        return self.ruby_local(name)

    def _format_classattr(self, obj):
        res = BaseLangCodeWriter._format_classattr(self, obj)
        if not res:
            return res
        elif obj.name.startswith('@'):
            return obj.name
        # spacer.name is "<width>, <height>" already
        elif obj.WX_CLASS in ('spacer','sizerslot'):
            return obj.name
        elif self.store_as_attr(obj):
            return '@%s' % obj.name
        return self.ruby_local(obj.name)

    def _get_module_name(self, klass):
        "the name of the file for a class, without extension"
        return klass.replace('::', '_').replace('.', '_')

    def _format_import(self, klass):
        return "require_relative '%s'\n" % self._get_module_name(klass)

    def _get_class_filename(self, klass):
        return os.path.join( self.out_dir, self._get_module_name(klass) + '.rb' )

    def format_generic_access(self, obj):
        ret = self.get_cached(obj, 'attribute_access')
        if ret is not None: return ret
        ret = obj.IS_CLASS and 'self' or self._format_classattr(obj)
        return self.cache(obj, 'attribute_access', ret)


writer = RubyCodeWriter()   # The code writer is an instance of RubyCodeWriter.
language = writer.language  # Language generated by this code generator
