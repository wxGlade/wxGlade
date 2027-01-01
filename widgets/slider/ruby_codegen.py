"""\
Ruby generator functions for wxSlider objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubySliderGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(value)s, %(minValue)s, %(maxValue)s' \
           '%(style)s%(name_arg)s)\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_tmpl_content(self, obj)
        self.tmpl_dict['value'] = obj.value
        self.tmpl_dict['minValue'], self.tmpl_dict['maxValue'] = obj.properties["range"].get_tuple()


def initialize():
    klass = 'wxSlider'
    common.class_names['EditSlider'] = klass
    common.register('ruby', klass, RubySliderGenerator(klass))
