"""\
Ruby generator functions for wxStaticText objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyStaticTextGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(label)s%(style)s%(name_arg)s)\n'

    def get_more_properties_code(self, obj):
        if obj.wrap>0:
            return ['%s.wrap(%d)\n' % (self.format_widget_access(obj), obj.wrap)]
        return []


def initialize():
    klass = 'wxStaticText'
    common.class_names['EditStaticText'] = klass
    common.register('ruby', klass, RubyStaticTextGenerator(klass))
