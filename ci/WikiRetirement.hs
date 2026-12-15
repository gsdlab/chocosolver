module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import Network.Gitit.Plugin.ClaferWiki.Compiler

check :: String -> Bool -> IO ()
check message ok = unless ok $ fail message

main :: IO ()
main = do
    page <- compileFragments ["a : A", "abstract A", ""]
    check "forward references and empty trailing block" $ renderedOk page && length (renderedFragments page) == 3
    check "cross-block links" $ "href=\"#A\"" `isInfixOf` head (renderedFragments page)
        && "id=\"A\"" `isInfixOf` (renderedFragments page !! 1)
    check "standalone download and CSS" $ "<!DOCTYPE html>" `isInfixOf` renderedDocument page && not (null $ renderedCss page)
    mapM_ (\dot -> renderDot dot >>= check "SVG diagram" . isInfixOf "<svg") [renderedGraph page, renderedCVLGraph page]
    bad <- compileFragments ["A", "[ missing ]", ""]
    check "diagnostic stays in its block" $ not (renderedOk bad) && length (renderedFragments bad) == 3
        && "class=\"error\"" `isInfixOf` (renderedFragments bad !! 1) && null (renderedGraph bad)
    unicode <- compileFragments ["// résumé\na -> string = \"café\"" ]
    check "UTF-8 source survives transport" $ renderedOk unicode && "résumé" `isInfixOf` renderedDocument unicode
    other <- compileFragments ["// λ 😀\nA"]
    check "Unicode is preserved even in diagnostic HTML" $ "λ 😀" `isInfixOf` renderedDocument other
    putStrLn "Wiki adapter uses the packaged Java compiler successfully."
