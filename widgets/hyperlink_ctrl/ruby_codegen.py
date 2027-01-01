"""\
Ruby generator functions for wxHyperlinkCtrl objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyHyperlinkCtrlGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(label)s, %(url)s%(style)s%(name_arg)s)\n'

    def _prepare_tmpl_content(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_tmpl_content(self, obj)
        translate = self.codegen._use_gettext and not obj.check_prop_truth("no_gettext")
        self.tmpl_dict['url'] = self.codegen.quote_str(obj.url, translate)


def initialize():
    klass = 'wxHyperlinkCtrl'
    common.class_names['EditHyperlinkCtrl'] = klass
    common.register('ruby', klass, RubyHyperlinkCtrlGenerator(klass))
