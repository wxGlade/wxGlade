"""\
Ruby generator functions for wxDirPickerCtrl objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyDirPickerCtrlGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(path)s, %(message)s%(style)s%(name_arg)s)\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_tmpl_content(self, obj)
        self.tmpl_dict['path'] = self.codegen.quote_str(obj.path)
        self.tmpl_dict['message'] = self.codegen.quote_str(obj.message)


def initialize():
    klass = 'wxDirPickerCtrl'
    common.class_names['EditDirPickerCtrl'] = klass
    common.register('ruby', klass, RubyDirPickerCtrlGenerator(klass))
