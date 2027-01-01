"""\
Ruby generator functions for wxCheckListBox objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyCheckListBoxGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, choices: [%(choices)s]%(style)s%(name_arg)s)\n'


def initialize():
    klass = 'wxCheckListBox'
    common.class_names['EditCheckListBox'] = klass
    common.register('ruby', klass, RubyCheckListBoxGenerator(klass))
