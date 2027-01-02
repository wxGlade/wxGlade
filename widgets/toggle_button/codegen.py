"""\
Code generator functions for wxToggleButton objects

@copyright: 2002-2007 Alberto Griggio
@copyright: 2014-2016 Carsten Grohmann
@copyright: 2026 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class PythonToggleButtonGenerator(wcodegen.PythonWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s(%(parent)s, %(id)s, %(label)s%(style)s%(name_arg)s)\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.PythonWidgetCodeWriter._prepare_tmpl_content(self, obj)
        self.has_setvalue1 = bool(obj.value)


class CppToggleButtonGenerator(wcodegen.CppWidgetCodeWriter):
    import_modules = ['<wx/tglbtn.h>']
    tmpl = '%(name)s = new %(klass)s(%(parent)s, %(id)s, %(label)s%(style)s%(name_arg)s);\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.CppWidgetCodeWriter._prepare_tmpl_content(self, obj)
        self.has_setvalue1 = bool(obj.value)


def xrc_code_generator(obj):
    xrcgen = common.code_writers['XRC']

    class ToggleButtonXrcObject(xrcgen.DefaultXrcObject):
        def write_property(self, name, val, output, tabs):
            if name == 'value': name = 'checked'  # the name that the wxToggleButton XRC handler reads
            xrcgen.DefaultXrcObject.write_property(self, name, val, output, tabs)

    return ToggleButtonXrcObject(obj)


def initialize():
    klass = 'wxToggleButton'
    common.class_names['EditToggleButton'] = klass
    common.register('python', klass, PythonToggleButtonGenerator(klass))
    common.register('C++',    klass, CppToggleButtonGenerator(klass))
    common.register('XRC',    klass, xrc_code_generator)
