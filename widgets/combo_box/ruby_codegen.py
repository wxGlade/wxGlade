"""\
Ruby generator functions for wxComboBox objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyComboBoxGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, choices: [%(choices)s]%(style)s%(name_arg)s)\n'
    set_default_style = True


def initialize():
    klass = 'wxComboBox'
    common.class_names['EditComboBox'] = klass
    common.register('ruby', klass, RubyComboBoxGenerator(klass))
