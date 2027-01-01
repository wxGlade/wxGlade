"""\
Ruby generator functions for wxTimePickerCtrl objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyTimePickerCtrlGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s%(style)s%(name_arg)s)\n'


def initialize():
    klass = 'wxTimePickerCtrl'
    common.class_names['EditTimePickerCtrl'] = klass
    common.register('ruby', klass, RubyTimePickerCtrlGenerator(klass))
