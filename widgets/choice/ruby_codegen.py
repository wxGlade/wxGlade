"""\
Ruby generator functions for wxChoice objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyChoiceGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, choices: [%(choices)s]%(name_arg)s)\n'


def initialize():
    klass = 'wxChoice'
    common.class_names['EditChoice'] = klass
    common.register('ruby', klass, RubyChoiceGenerator(klass))
