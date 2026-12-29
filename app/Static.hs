module Static (green, yellow, red, reset, cursive, clearScreen,
               header, mainOptions, filterOptions, actionOptions, goodbye) where

import Data.Version (showVersion)
import Paths_repoconductor (version)

green, yellow, red, reset, cursive, clearScreen :: String
green         = "\ESC[32m"
yellow        = "\ESC[33m"
red           = "\ESC[31m"
reset         = "\ESC[0m"
cursive       = "\ESC[3m"
clearScreen   = "\ESC[2J\ESC[H"

header, filterOptions, actionOptions, goodbye :: String
header        = "[RepoConductor] (v" ++ showVersion version ++ ")"
mainOptions :: [String]
mainOptions   = ["(F)ilter", "(A)ction", "(U)pdate", "(T)ag", "(D)etails", "(J)ournal", "(Q)uit"]
filterOptions = "(A)ll, (D)irty, (N)ame, (B)ranch, (T)ag"
actionOptions = "(F)etch, (P)ull, (S)witch, (C)ommit & Push, (L)azygit, (M)anual"
goodbye       = "Thank you for using RepoConductor.\n"
