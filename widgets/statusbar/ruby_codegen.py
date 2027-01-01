"""\
Ruby generator functions for wxStatusBar objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyStatusBarGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = create_status_bar(%(labels_len)s%(style)s)\n'
    tmpl_flags = ', %s'

    def _prepare_tmpl_content(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_tmpl_content(self, obj)
        labels = [f[0] for f in obj.fields]
        widths = [int(f[1]) for f in obj.fields]

        self.tmpl_dict['labels'] = ', '.join([self.codegen.quote_str(lb) for lb in labels])
        self.tmpl_dict['labels_len'] = len(labels)
        self.tmpl_dict['widths'] = repr(widths)

        append = self.tmpl_props.append
        append( '%(name)s.set_status_widths(%(widths)s)\n' )

        # don't add statusbar fields without labels
        if [lb for lb in labels if lb]:
            append( '%(comment)s statusbar fields\n' )
            append( '[%(labels)s].each_with_index do |text, i|\n' )
            append( '%(tab)s%(name)s.set_status_text(text, i)\n' )
            append( 'end\n' )


def initialize():
    klass = 'wxStatusBar'
    common.class_names['EditStatusBar'] = klass
    common.register('ruby', klass, RubyStatusBarGenerator(klass))
