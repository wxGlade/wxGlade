"""\
Ruby generator functions for wxGauge objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyGaugeGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(range)s%(style)s%(name_arg)s)\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_tmpl_content(self, obj)
        self.tmpl_dict['range'] = obj.range


def initialize():
    klass = 'wxGauge'
    common.class_names['EditGauge'] = klass
    common.register('ruby', klass, RubyGaugeGenerator(klass))
