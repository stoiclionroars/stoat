-- | Stoat names -> C names (decisions S017, S018). Every name a program
-- defines gets a prefix in C, so it never clashes with C's own names
-- (@printf@, @main@) or the C runtime. v0 knows only variables of the main
-- module; function, struct, enum and method names join when they arrive.
-- Used only by "Stoat.CodeGenerator".
module Stoat.CNames
  ( cVariableName
  ) where

-- | The C name of a variable of the main module: @age@ -> @stoat_main_age@.
cVariableName :: String -> String
cVariableName name = "stoat_main_" ++ name
