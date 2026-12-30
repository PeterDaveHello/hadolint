module Hadolint.Rule.DL3020 (rule) where

import Data.Char (isAlphaNum, isAscii)
import Data.Foldable (toList)
import qualified Data.Text as Text
import Hadolint.Rule
import Language.Docker.Syntax

rule :: Rule args
rule = simpleRule code severity message check
  where
    code = "DL3020"
    severity = DLErrorC
    message = "Use COPY instead of ADD for files and folders"

    check (Add (AddArgs srcs _) _) =
      and [isArchive src || isUrl src | SourcePath src <- toList srcs]
    check _ = True
{-# INLINEABLE rule #-}

isArchive :: Text.Text -> Bool
isArchive path =
  or
    ( [ ftype `Text.isSuffixOf` dropQuotes path
        | ftype <- archiveFileFormatExtensions
      ]
    )

isUrl :: Text.Text -> Bool
isUrl path =
  or [proto `Text.isPrefixOf` src | proto <- ["https://", "http://", "ssh://", "git://"]]
    || isScpStyle src
  where
    src = dropQuotes path

-- BuildKit also accepts SSH sources of the form user@host:path.
isScpStyle :: Text.Text -> Bool
isScpStyle src
  | (user, rest) <- Text.span (valid '_') src,
    not (Text.null user),
    Just remote <- Text.stripPrefix "@" rest,
    (host, suffix) <- Text.span (valid '.') remote,
    not (Text.null host),
    Just repo <- Text.stripPrefix ":" suffix = not (Text.null repo)
  | otherwise = False
  where
    valid extra c = (isAscii c && isAlphaNum c) || c == '-' || c == extra
