"""\
Ruby generator functions for wxRadioButton objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyRadioButtonGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(label)s%(style)s%(name_arg)s)\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_tmpl_content(self, obj)
        self.has_setvalue1 = bool(obj.clicked)


def initialize():
    klass = 'wxRadioButton'
    common.class_names['EditRadioButton'] = klass
    common.register('ruby', klass, RubyRadioButtonGenerator(klass))
