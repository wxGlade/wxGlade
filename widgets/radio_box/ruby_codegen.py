"""\
Ruby generator functions for wxRadioBox objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen
from . import radio_box_base


class RubyRadioBoxGenerator(radio_box_base.RadioBoxMixin, wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(label)s, ' \
           'choices: [%(choices)s], major_dimension: %(majorDimension)s%(style)s%(name_arg)s)\n'


def initialize():
    klass = 'wxRadioBox'
    common.class_names['EditRadioBox'] = klass
    common.register('ruby', klass, RubyRadioBoxGenerator(klass))
