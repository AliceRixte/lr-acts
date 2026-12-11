--------------------------------------------------------------------------------
-- |
--
-- Module      :  Data.Act.Cyclic
-- Description :  Reexport all operators.
-- Copyright   :  (c) Alice Rixte 2026
-- License     :  BSD 3
-- Maintainer  :  alice.rixte@u-bordeaux.fr
-- Stability   :  unstable
-- Portability :  non-portable (GHC extensions)
--
--  Action and digging operators, reexported for qualified imports.
--
--------------------------------------------------------------------------------

module Data.Act.Operators
  (
  -- * Action operators
    (<>$)
  , ($<>)
  , (+$)
  , ($+)
  , (*$)
  , ($*)
  -- * Torsor operators
  , (.-.)
  , (.~.)
  -- * Digging operators
  -- ** Deep digging
  , (<>$&)
  , (&$<>)
  , (+$&)
  , (&$+)
  , (*$&)
  , (&$*)
  -- ** Shallow digging
  , (<>$.)
  , (.$<>)
  , (<>$..)
  , (..$<>)
  , (<>$...)
  , (...$<>)
  , (+$.)
  , (.$+)
  , (+$..)
  , (..$+)
  , (+$...)
  , (...$+)
  , (*$.)
  , (.$*)
  , (*$..)
  , (..$*)
  , (*$...)
  , (...$*)
  ) where

import Data.Act.Act ((<>$), ($<>), (+$), ($+), (*$), ($*))
import Data.Act.Torsor ((.-.), (.~.))
import Data.Act.Dig
  ( (<>$&)
  , (&$<>)
  , (<>$.)
  , (.$<>)
  , (<>$..)
  , (..$<>)
  , (<>$...)
  , (...$<>)
  , (+$&)
  , (&$+)
  , (+$.)
  , (.$+)
  , (+$..)
  , (..$+)
  , (+$...)
  , (...$+)
  , (*$&)
  , (&$*)
  , (*$.)
  , (.$*)
  , (*$..)
  , (..$*)
  , (*$...)
  , (...$*)
  )
