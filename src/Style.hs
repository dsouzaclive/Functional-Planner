module Style where

cyan, green, red, yellow, grey, reset :: Style
bold, underline :: Style

type Style = String

cyan        = "\ESC[36m"
green       = "\ESC[32m"
red         = "\ESC[31m"
yellow      = "\ESC[33m"
grey        = "\ESC[90m"
bold        = "\ESC[1m"
underline   = "\ESC[4m"
reset       = "\ESC[0m"

setStyle :: Style -> String -> String
setStyle style content = style ++ content ++ reset