||| Settings, the config file and the command line.
|||
||| The config file has one `key = value` per line; unknown keys and broken
||| lines are ignored.  Parsing and rendering are pure; only the last
||| section touches the file system.
module LambdaCrawl.App.Config

import Data.List
import Data.List1
import Data.Maybe
import Data.String
import LambdaCrawl.App.Lang
import LambdaCrawl.Render.Theme
import System
import System.Directory
import System.File
import System.Posix.Errno
import System.Posix.Stdio

%default total

public export
record Settings where
  constructor MkSettings
  lang : Lang
  ||| Nothing: decide from `COLORTERM`.
  color : Maybe ColorMode

export
setLang : Lang -> Settings -> Settings
setLang l = { lang := l }

export
setColor : Maybe ColorMode -> Settings -> Settings
setColor c = { color := c }

export
parseColor : String -> Maybe ColorMode
parseColor "truecolor" = Just TrueColor
parseColor "256" = Just Ansi256
parseColor _ = Nothing

export
colorCode : ColorMode -> String
colorCode TrueColor = "truecolor"
colorCode Ansi256 = "256"

export
defaults : Settings
defaults = MkSettings English Nothing

||| Apply the lines of a config file to `s`.
export
parseConfig : String -> Settings -> Settings
parseConfig text s = foldl apply s (lines text)
  where
    apply : Settings -> String -> Settings
    apply s ln =
      case break (== '=') ln of
        (k, v) => case (trim k, trim (pack (drop 1 (unpack v)))) of
          ("lang", v') => maybe s (\l => setLang l s) (parseLang v')
          ("color", v') => maybe s (\c => setColor (Just c) s) (parseColor v')
          _ => s

export
renderConfig : Settings -> String
renderConfig s = "lang = " ++ langCode s.lang ++ "\n" ++ maybe "" (\c => "color = " ++ colorCode c ++ "\n") s.color

-------------------------------------------------------------------------------
-- Command line

public export
record Options where
  constructor MkOptions
  seed : Maybe Bits64
  lang : Maybe Lang
  color : Maybe ColorMode
  ||| Ignore the save and start a new game.
  fresh : Bool

public export
data ArgError = BadSeed String | BadLang String | BadColor String | UnknownArg String

public export
Eq ArgError where
  BadSeed a == BadSeed b = a == b
  BadLang a == BadLang b = a == b
  BadColor a == BadColor b = a == b
  UnknownArg a == UnknownArg b = a == b
  _ == _ = False

public export
Show ArgError where
  show (BadSeed s) = "BadSeed " ++ show s
  show (BadLang s) = "BadLang " ++ show s
  show (BadColor s) = "BadColor " ++ show s
  show (UnknownArg s) = "UnknownArg " ++ show s

export
Eq Options where
  a == b = a.seed == b.seed && a.lang == b.lang && a.color == b.color && a.fresh == b.fresh

export
Show Options where
  show o = "MkOptions " ++ show o.seed ++ " " ++ show o.lang ++ " " ++ show o.color ++ " " ++ show o.fresh

||| `--seed N` fixes the run and, like `--new`, ignores the save.
export
parseArgs : List String -> Either ArgError Options
parseArgs = go (MkOptions Nothing Nothing Nothing False)
  where
    go : Options -> List String -> Either ArgError Options
    go o [] = Right o
    go o ("--seed" :: s :: rest) =
      case parsePositive {a = Integer} s of
        Just n => if n < 18446744073709551616
                     then go ({ seed := Just (cast n), fresh := True } o) rest
                     else Left (BadSeed s)
        Nothing => Left (BadSeed s)
    go o ("--lang" :: l :: rest) =
      maybe (Left (BadLang l)) (\l' => go ({ lang := Just l' } o) rest) (parseLang l)
    go o ("--color" :: c :: rest) =
      maybe (Left (BadColor c)) (\c' => go ({ color := Just c' } o) rest) (parseColor c)
    go o ("--new" :: rest) = go ({ fresh := True } o) rest
    go o ["--seed"] = Left (BadSeed "")
    go o ["--lang"] = Left (BadLang "")
    go o ["--color"] = Left (BadColor "")
    go o (a :: _) = Left (UnknownArg a)

-------------------------------------------------------------------------------
-- Files

||| `$var/lambda-crawl/name`, or `$HOME/fallback/lambda-crawl/name`.
export
appFile : (var, fallback, name : String) -> IO String
appFile var fallback name = do
  base <- getEnv var
  home <- getEnv "HOME"
  let dir = case base of
              Just b => if b == "" then fallbackDir home else b
              Nothing => fallbackDir home
  pure (dir ++ "/lambda-crawl/" ++ name)
  where
    fallbackDir : Maybe String -> String
    fallbackDir home = fromMaybe "." home ++ "/" ++ fallback

export
configFile : IO String
configFile = appFile "XDG_CONFIG_HOME" ".config" "config"

||| Create the directory of `path` and its parents; errors show up when
||| the file is written.
export
makeParents : String -> IO ()
makeParents path =
  let parts = forget (split (== '/') path)
      dirs = drop 1 (inits (take (length parts `minus` 1) parts))
  in for_ dirs $ \ds => ignore (createDir (joinBy "/" ds))

export covering
readSettings : String -> IO Settings
readSettings path = do
  Right text <- readFile path
    | Left _ => pure defaults
  pure (parseConfig text defaults)


export
saveFile : IO String
saveFile = appFile "XDG_DATA_HOME" ".local/share" "save"

||| Write through a temporary file, so an interrupted write leaves the old
||| file whole.
export covering
writeAtomic : (path, contents : String) -> IO (Either String ())
writeAtomic path contents = do
  makeParents path
  let tmp = path ++ ".tmp"
  Right () <- writeFile tmp contents
    | Left e => pure (Left (tmp ++ ": " ++ show e))
  -- writeFile does not report a failed close, so read the file back.
  Right back <- readFile tmp
    | Left e => pure (Left (tmp ++ ": " ++ show e))
  if back /= contents
     then pure (Left (tmp ++ ": short write"))
     else either (\e => Left (path ++ ": " ++ show e)) Right <$> rename tmp path

||| Rewrites the whole file: comments and unknown keys are not kept.
export covering
writeSettings : String -> Settings -> IO (Either String ())
writeSettings path s = writeAtomic path (renderConfig s)

public export
data SaveFile = NoSave | Saved String | Unreadable

||| Only a missing file means there is no save.
export covering
readSave : String -> IO SaveFile
readSave path = do
  r <- readFile path
  pure (case r of
          Right text => Saved text
          Left FileNotFound => NoSave
          Left _ => Unreadable)

||| Keep a save that could not be used as `save.bak`, so it is not lost.
export
moveAside : String -> IO ()
moveAside path = ignore (rename path (path ++ ".bak"))

||| TrueColor when `COLORTERM` says so, else the 256-colour palette.
export
detectColor : IO ColorMode
detectColor = do
  v <- getEnv "COLORTERM"
  pure (if v == Just "truecolor" || v == Just "24bit" then TrueColor else Ansi256)
