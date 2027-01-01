"""\
Ruby generator functions for wxListCtrl objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyListCtrlGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s%(style)s%(name_arg)s)\n'

    def get_more_properties_code(self, obj):
        # only for report view: add columns
        styles = obj.properties["style"].value_set
        if not "wxLC_REPORT" in styles or "wxLC_VIRTUAL" in styles: return []
        name = self.format_widget_access(obj)
        return ['%s.append_column(%s, Wx::LIST_FORMAT_LEFT, %d)\n' % (name, self.codegen.quote_str(heading), width)
                for heading, width in obj.properties["columns"].value]


def initialize():
    klass = 'wxListCtrl'
    common.class_names['EditListCtrl'] = klass
    common.register('ruby', klass, RubyListCtrlGenerator(klass))
