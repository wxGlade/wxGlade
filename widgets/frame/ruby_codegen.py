"""\
Ruby generator functions for wxFrame objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyFrameCodeGenerator(wcodegen.RubyWidgetCodeWriter):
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
        if not obj.check_prop("size") and obj.children and obj.children[0].WX_CLASS=="wxPanel":
            panel = obj.children[0]
            if panel.children and panel.children[0].IS_SIZER:
                # add e.g. 'sizer.fit(self)' if frame has no explicit size and the structure is frame->panel->sizer
                sizer = panel.children[0]
                tmpl = self.codegen.obj_builders[sizer.WX_CLASS].tmpl_Fit
                ret.append( tmpl % {"sizer_name": self.codegen._format_classattr(sizer),
                                    "parent_widget": self.format_widget_access(obj)} )
        ret.append( 'self.layout\n' )  # with 'self', as there could be a local variable with this name
        if "centered" in obj.properties and obj.centered:
            ret.append( 'self.centre\n' )
        return ret


def initialize():
    klass = 'wxFrame'
    common.class_names['EditFrame'] = klass
    common.class_names['EditMDIChildFrame'] = 'wxMDIChildFrame'
    common.register('ruby', klass, RubyFrameCodeGenerator(klass))
    common.register('ruby', 'wxMDIChildFrame', RubyFrameCodeGenerator(klass))
