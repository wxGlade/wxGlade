"""\
Ruby generator functions for spacers

@copyright: 2027 Dietmar Schwertberger
@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import common
import wcodegen
from . import spacer_base


class RubySpacerGenerator(spacer_base.SpacerMixin, wcodegen.RubyWidgetCodeWriter):
    pass


def initialize():
    klass = 'spacer'
    common.class_names['EditSpacer'] = klass
    common.register('ruby', klass, RubySpacerGenerator(klass))
