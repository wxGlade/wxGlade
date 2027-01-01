"""\
Ruby generator functions for wxFilePickerCtrl objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyFilePickerCtrlGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(path)s, %(message)s, %(wildcard)s' \
           '%(style)s%(name_arg)s)\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_tmpl_content(self, obj)
        self.tmpl_dict['path'] = self.codegen.quote_str(obj.path)
        self.tmpl_dict['message'] = self.codegen.quote_str(obj.message)
        self.tmpl_dict['wildcard'] = self.codegen.quote_str(obj.wildcard)


def initialize():
    klass = 'wxFilePickerCtrl'
    common.class_names['EditFilePickerCtrl'] = klass
    common.register('ruby', klass, RubyFilePickerCtrlGenerator(klass))
