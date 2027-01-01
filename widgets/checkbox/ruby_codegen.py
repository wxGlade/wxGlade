"""\
Ruby generator functions for wxCheckBox objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

from . import checkbox_base
import common
import wcodegen


class RubyCheckBoxGenerator(wcodegen.RubyWidgetCodeWriter, checkbox_base.CheckBoxMixin):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(label)s%(style)s%(name_arg)s)\n'
    tmpl_set3statevalue = '%(name)s.set3state_value(%(value_3state)s)\n'  # this is the wxRuby3 name

    def _prepare_tmpl_content(self, obj):
        super(RubyCheckBoxGenerator, self)._prepare_tmpl_content(obj)
        self._prepare_checkbox_content(obj)

    def get_code(self, obj):
        init_lines, final_lines = super(RubyCheckBoxGenerator, self).get_code(obj)
        init_lines.extend( self._get_checkbox_code() )
        return init_lines, final_lines


def initialize():
    klass = 'wxCheckBox'
    common.class_names['EditCheckBox'] = klass
    common.register('ruby', klass, RubyCheckBoxGenerator(klass))
