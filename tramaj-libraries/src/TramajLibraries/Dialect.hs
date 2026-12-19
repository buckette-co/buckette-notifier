-- | The dialect every Haskell host evaluates a buckette template with.
--
-- One definition for control-plane (Monitors previews, @POST
-- \/utils\/render-template@) and the notifier (forwarder templates). The
-- Console's twin is @templateOptions@ in its PureScript frontend; the
-- two change together, or a preview disagrees with what is sent or drawn.
module TramajLibraries.Dialect
  ( templateOptions
  ) where

import Tramaj.Eval (Mode (..), Options (..))

-- | No symbols (concrete mode), and the ten arithmetic builtins bound
-- (@sum@, @product@, @negate@, @inverse@, @quotient@, @floor-quotient@,
-- @modulo@, @floor@, @real@, @round@). A template that binds one of those
-- names itself still shadows the builtin.
templateOptions :: Options
templateOptions = Options {optMode = Concrete, optArithmetic = True}
