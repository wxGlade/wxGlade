"""\
Ruby generator functions for wxListBox objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyListBoxGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, choices: [%(choices)s]%(style)s%(name_arg)s)\n'


def initialize():
    klass = 'wxListBox'
    common.class_names['EditListBox'] = klass
    common.register('ruby', klass, RubyListBoxGenerator(klass))
