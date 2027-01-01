"""\
Ruby generator functions for wxCalendarCtrl objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyCalendarCtrlGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s%(style)s%(name_arg)s)\n'

    def _prepare_bitmaps(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_bitmaps(self, obj)
        self.has_setdefault = False  # only buttons have a method set_default


def initialize():
    klass = 'wxCalendarCtrl'
    common.class_names['EditCalendarCtrl'] = klass
    common.register('ruby', klass, RubyCalendarCtrlGenerator(klass))
