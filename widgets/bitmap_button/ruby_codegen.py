"""\
Ruby generator functions for wxBitmapButton objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyBitmapButtonGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(bitmap)s%(style)s%(name_arg)s)\n'


def initialize():
    klass = 'wxBitmapButton'
    common.class_names['EditBitmapButton'] = klass
    common.register('ruby', klass, RubyBitmapButtonGenerator(klass))
