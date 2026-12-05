package aoc.common.data

import neotype.Subtype
import neotype.common.NonNegativeInt

type Digit = Digit.Type
object Digit extends Subtype[NonNegativeInt]:
  override inline def validate(input: NonNegativeInt): Boolean | String =
    if input > 9 then "Must be 0-9" else true
