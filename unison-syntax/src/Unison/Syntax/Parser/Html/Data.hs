{-# LANGUAGE DeriveAnyClass #-}
-- | Haskell parallel to the future Unison `Html` library.
--
-- These types are only used by the parser. They are deliberately designed to
-- match the intended Unison representation exactly: no annotations, class
-- constraints, or runtime-only information is introduced here.
module Unison.Syntax.Parser.Html.Data where

-- | A parsed HTML fragment: a sequence of sibling nodes.
newtype Fragment code = Fragment [Node code]
  deriving (Eq, Ord, Show, Foldable, Functor, Traversable)

data Node code
  = Element String [Attribute code] [Node code]
  | Text String
  | Comment String
  | Embed code
  deriving (Eq, Ord, Show, Foldable, Functor, Traversable)

-- | A lowercase-canonicalized attribute name (except inside foreign content).
data Attribute code = Attribute String [AttributePart code]
  deriving (Eq, Ord, Show, Foldable, Functor, Traversable)

-- | A piece of an attribute value. Holes may not appear in names or tag
-- structure, but static text and holes may be interleaved within quoted
-- attribute values.
data AttributePart code
  = AttributeText String
  | AttributeEmbed code
  deriving (Eq, Ord, Show, Foldable, Functor, Traversable)
