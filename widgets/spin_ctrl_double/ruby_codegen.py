"""\
Ruby generator functions for wxSpinCtrlDouble objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubySpinCtrlDoubleGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, ' \
           'initial: %(value)s, min: %(minValue)s, max: %(maxValue)s%(style)s%(name_arg)s)\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_tmpl_content(self, obj)
        self.tmpl_dict['value'] = obj.value
        self.tmpl_dict['minValue'], self.tmpl_dict['maxValue'] = obj.properties["range"].get_tuple()

    def get_more_properties_code(self, obj):
        ret = []
        name = self.tmpl_dict['name']
        if obj.properties["increment"].is_active():
            ret.append( '%s.set_increment(%s)\n' % (name, obj.increment) )
        if obj.properties["digits"].is_active():
            ret.append( '%s.set_digits(%s)\n' % (name, obj.digits) )
        return ret


def initialize():
    klass = 'wxSpinCtrlDouble'
    common.class_names['EditSpinCtrlDouble'] = klass
    common.register('ruby', klass, RubySpinCtrlDoubleGenerator(klass))
