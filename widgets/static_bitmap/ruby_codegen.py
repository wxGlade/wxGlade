"""\
Ruby generator functions for wxStaticBitmap objects

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen


class RubyStaticBitmapGenerator(wcodegen.RubyWidgetCodeWriter):
    tmpl = '%(name)s = %(klass)s.new(%(parent)s, %(id)s, %(bitmap)s%(style)s%(name_arg)s)\n'
    tmpl_SetBestSize = ''

    def _prepare_bitmaps(self, obj):
        wcodegen.RubyWidgetCodeWriter._prepare_bitmaps(self, obj)
        if not obj.bitmap.strip() and obj.check_prop("size"):
            # overwrite code with sized empty bitmap instead of NULL_BITMAP
            self.tmpl_dict["bitmap"] = self.get_inline_stmt_emptybitmap('empty:%s'%obj.size)


def initialize():
    klass = 'wxStaticBitmap'
    common.class_names['EditStaticBitmap'] = klass
    common.register('ruby', klass, RubyStaticBitmapGenerator(klass))
