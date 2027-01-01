"""
Ruby generator functions for the various wxSizers

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""


import common
from .edit_sizers import BaseSizerBuilder, SlotGenerator


class BaseRubySizerBuilder(BaseSizerBuilder):
    "Ruby base class for all sizer code generators"

    language = 'ruby'

    tmpl_SetSizer = '%(parent_widget)s.set_sizer(%(sizer_name)s)\n'
    tmpl_Fit = '%(sizer_name)s.fit(%(parent_widget)s)\n'
    tmpl_Realize = '%(sizer_name)s.realize\n'
    tmpl_SetSizeHints = '%(sizer_name)s.set_size_hints(%(parent_widget)s)\n'

    def _get_wparent(self, obj):
        parent = obj.get_parent_window2(self.codegen)
        if parent.IS_SIZER:
            return '%s.get_static_box' % self.codegen.format_generic_access(parent)
        if parent.IS_CLASS:
            return 'self'
        return '@%s' % parent.name


class RubyBoxSizerBuilder(BaseRubySizerBuilder):
    tmpl = '%(sizer_name)s = %(klass)s.new(%(orient)s)\n'


class RubyStdDialogButtonSizerBuilder(BaseRubySizerBuilder):
    tmpl = '%(sizer_name)s = %(klass)s.new\n'


class RubyWrapSizerBuilder(RubyBoxSizerBuilder):
    pass


class RubyStaticBoxSizerBuilder(BaseRubySizerBuilder):
    tmpl = '%(sizer_name)s = %(klass)s.new(Wx::StaticBox.new(%(parent_widget)s, %(wxIDANY)s, %(label)s), %(orient)s)\n'


class RubyGridSizerBuilder(BaseRubySizerBuilder):
    tmpl = '%(sizer_name)s = %(klass)s.new(%(rows)s, %(cols)s, %(vgap)s, %(hgap)s)\n'


class RubyFlexGridSizerBuilder(RubyGridSizerBuilder):
    tmpl_AddGrowableRow = '%(sizer_name)s.add_growable_row(%(row)s)\n'
    tmpl_AddGrowableCol = '%(sizer_name)s.add_growable_col(%(col)s)\n'
    tmpl_AddGrowableRow_proportion = '%(sizer_name)s.add_growable_row(%(row)s, %(proportion)s)\n'
    tmpl_AddGrowableCol_proportion = '%(sizer_name)s.add_growable_col(%(col)s, %(proportion)s)\n'


class RubyGridBagSizerBuilder(RubyFlexGridSizerBuilder):
    tmpl = '%(sizer_name)s = %(klass)s.new(%(vgap)s, %(hgap)s)\n'


def initialize():
    cn = common.class_names
    cn['EditBoxSizer'] = 'wxBoxSizer'
    cn['EditStdDialogButtonSizer'] = 'wxStdDialogButtonSizer'
    cn['EditWrapSizer'] = 'wxWrapSizer'
    cn['EditStaticBoxSizer'] = 'wxStaticBoxSizer'
    cn['EditGridSizer'] = 'wxGridSizer'
    cn['EditFlexGridSizer'] = 'wxFlexGridSizer'
    cn['EditGridBagSizer'] = 'wxGridBagSizer'

    rubygen = common.code_writers.get("ruby")
    if rubygen:
        awh = rubygen.register_widget_code_generator
        awh('wxBoxSizer', RubyBoxSizerBuilder())
        awh('wxStdDialogButtonSizer', RubyStdDialogButtonSizerBuilder())
        awh('wxWrapSizer', RubyWrapSizerBuilder())
        awh('wxStaticBoxSizer', RubyStaticBoxSizerBuilder())
        awh('wxGridSizer', RubyGridSizerBuilder())
        awh('wxFlexGridSizer', RubyFlexGridSizerBuilder())
        awh('wxGridBagSizer', RubyGridBagSizerBuilder())

    common.register('ruby', "sizerslot", SlotGenerator("ruby"))
