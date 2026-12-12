||| The languages of the messages.
module LambdaCrawl.App.Lang

%default total

public export
data Lang = English | Japanese

public export
Eq Lang where
  English == English = True
  Japanese == Japanese = True
  _ == _ = False

public export
Show Lang where
  show English = "English"
  show Japanese = "Japanese"

||| The code used in the config file and by `--lang`.
export
langCode : Lang -> String
langCode English = "en"
langCode Japanese = "ja"

export
parseLang : String -> Maybe Lang
parseLang "en" = Just English
parseLang "ja" = Just Japanese
parseLang _ = Nothing

||| The name of a language in that language, for the options menu.
export
selfName : Lang -> String
selfName English = "English"
selfName Japanese = "日本語"

export
nextLang : Lang -> Lang
nextLang English = Japanese
nextLang Japanese = English
