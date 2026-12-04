module SpecHook where

import Data.Function
    ( ($) )
import Data.Maybe
    ( Maybe (Just) )
import Test.Hspec
    ( Spec, parallel )
import Test.Hspec.Core.Spec
    ( modifyConfig )
import Test.Hspec.Runner
    ( Config (configPrintSlowItems) )

hook :: Spec -> Spec
hook spec = do
    modifyConfig $ \c -> c {configPrintSlowItems = Just 100}
    parallel spec
