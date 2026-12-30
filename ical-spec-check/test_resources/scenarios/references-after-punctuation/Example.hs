-- [section 1](https://datatracker.ietf.org/doc/html/rfc9991#section-1)
--
-- @
-- A widget MUST have exactly one colour, which is either red or blue.
-- @
--
-- [Erratum 101](https://www.rfc-editor.org/errata/eid101)
--
-- @
-- A widget MUST have exactly one colour, which is either red or green.
-- @
module Example where

data Shape
  = -- | A shape, as in RFC 9992.
    ShapeSquare
  | -- | Not in the grammar.
    ShapeCircle
