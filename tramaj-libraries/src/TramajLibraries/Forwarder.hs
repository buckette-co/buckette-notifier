-- | What a forwarder template is given and what it must produce:
-- the context builder, the contents
-- decoder and its limits, the save check, and one starter template per
-- target.
--
-- __Contents only.__ A template evaluates to a value: a string (taken as
-- @{"text": ...}@) or an object of @title@, @text@, @summary@, @fields@ and
-- @links@. The notifier lays the 'Contents' out for its target (escaping
-- every string, keeping its own @allowed_mentions@, dedup key, severity and
-- action), so no template can break a body or ping a channel. Nothing here
-- escapes: the strings are plain text, and escaping is per target.
--
-- __One answer in three places.__ The notifier runs this at ingress and at
-- save time; control-plane serves the samples, starters and limits; the
-- Console runs a PureScript twin of 'forwarderContext' and 'decodeContents'
-- for its live preview. @test\/forwarder-corpus.json@ is what holds them
-- equal: this package's @tramaj-libraries-unit@ and the Console's
-- @spago test@ evaluate the same cases.
--
-- __What is not here__: the 50 ms wall-time budget and the 16 KiB bound on
-- the laid-out body are enforced by the notifier, which owns the layout;
-- they are stated in 'forwarderLimits' so every host reports the same
-- figures. Reading a bucket's title is the host's (each component has its
-- one metadata helper), so 'forwarderContext' takes it
-- as a function.
module TramajLibraries.Forwarder
  ( -- * The context
    ForwarderInfo (..)
  , normaliseConsoleUrl
  , forwarderContext
  , detailsEntries
    -- * The contents
  , Contents (..)
  , Field (..)
  , Link (..)
  , Decoded (..)
  , ContentsError (..)
  , contentsErrorCode
  , decodeContents
    -- * Limits
  , Limits (..)
  , forwarderLimits
    -- * Evaluation and the save check
  , TemplateFailure (..)
  , templateFailureCode
  , templateFailureMessage
  , parseTemplate
  , evaluateContents
  , SaveRefusal (..)
  , saveRefusalMessage
  , checkTemplate
  , missingPath
  , fitSampleToTemplate
    -- * Starters
  , starterTemplates
  , starterTemplate
  , forwarderWorkedExample
  ) where

import Control.DeepSeq (NFData)
import Data.Aeson (KeyValue ((.=)), ToJSON (..), Value (..), object)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Generics (Generic)
import Text.Megaparsec (errorBundlePretty)

import Tramaj.Ast (Program)
import Tramaj.Eval (EvalError (..), Output (..), evalProgramWith)
import Tramaj.Json (fromAeson, toAeson)
import Tramaj.Parser (parseProgram)

import TramajLibraries.Dialect (templateOptions)
import TramajLibraries.Forwarder.Samples (fitSample, sampleFor)
import TramajLibraries.Libraries (templateLibraryTable)

-- ─── The context ────────────────────────────────────────────────────────────

-- | What the context says about the forwarder itself.
data ForwarderInfo = ForwarderInfo
  { fiTarget :: Text
  -- ^ @slack@, @discord@ or @pagerduty@, as the notifier names its targets.
  , fiLabel :: Text
  , fiConsoleUrl :: Maybe Text
  -- ^ Already through 'normaliseConsoleUrl'.
  }
  deriving stock (Show, Eq)

-- | The forwarder's @buckette\/console-url@ metadata as the context holds
-- it: without a trailing @/@, and 'Nothing' unless it is an @https://@ URL
-- (or an @http://@ one on @localhost@ or @127.0.0.1@, for the dev loop) with
-- a host and no whitespace, @<@, @>@ or @|@.
normaliseConsoleUrl :: Text -> Maybe Text
normaliseConsoleUrl raw
  | T.any unsafeUrlChar url = Nothing
  | Just rest <- T.stripPrefix "https://" url, hasHost rest = Just url
  | Just rest <- T.stripPrefix "http://" url, localHost rest = Just url
  | otherwise = Nothing
  where
    url = T.dropWhileEnd (== '/') (T.strip raw)
    hasHost rest = not (T.null (T.takeWhile (\c -> c /= '/' && c /= ':') rest))
    localHost rest =
      let host = T.takeWhile (\c -> c /= '/' && c /= ':') rest
       in host == "localhost" || host == "127.0.0.1"

unsafeUrlChar :: Char -> Bool
unsafeUrlChar c = isSpace c || c == '<' || c == '>' || c == '|'

-- | The context a template is given, from the delivered envelope:
--
-- > { "event": <the envelope minus webhook_metadata and callback_metadata>,
-- >   "bucket": {"id": <bucket_id or null>, "title": <title or null>},
-- >   "forwarder": {"target": ..., "label": ...},
-- >   "console": {"url": <normalised URL or null>},
-- >   "entries": {<path in details>: [{"key": .., "value": ..}, ..]} }
--
-- The second argument reads a title from the envelope's @bucket_metadata@
-- (@Null@ when it has none): the notifier passes @Notifier.Metadata.bucketTitle@.
-- Nothing else enters: no credential, channel id, token or secret.
--
-- @entries@ is what lets a template list a per-dimension map, which
-- tramaj cannot do itself (it has no way to name an object's keys): see
-- 'detailsEntries'.
forwarderContext :: ForwarderInfo -> (Value -> Maybe Text) -> Value -> Value
forwarderContext info titleOf envelope =
  object
    [ "event" .= event
    , "bucket" .= object ["id" .= field "bucket_id", "title" .= titleOf (field "bucket_metadata")]
    , "forwarder" .= object ["target" .= fiTarget info, "label" .= fiLabel info]
    , "console" .= object ["url" .= fiConsoleUrl info]
    , "entries" .= detailsEntries (field "details")
    ]
  where
    event = case envelope of
      Object o -> Object (KeyMap.delete "webhook_metadata" (KeyMap.delete "callback_metadata" o))
      other -> other
    field k = case envelope of
      Object o -> fromMaybe Null (KeyMap.lookup k o)
      _ -> Null

-- | Every object inside the event's @details@, as a list a template can
-- walk: the key is the object's path from @details@, its parts joined by
-- @.@ (@value@, @expiring.carryover@, @projected.dimensions@), and the
-- value its entries, @{"key": k, "value": v}@, in the order of the keys'
-- code points. So @{"value": {"credits": 500}}@ gives
-- @{"value": [{"key": "credits", "value": 500}]}@.
--
-- Arrays are not entered, and neither is an object whose key holds a @.@
-- (it is still an entry of its parent), so that no two objects share a
-- path. Details that are not an object give @{}@. The Console's PureScript
-- twin has a @detailsEntries@ of its own; the corpus holds the two
-- equal.
detailsEntries :: Value -> Value
detailsEntries details = Object (KeyMap.fromList [(Key.fromText p, es) | (p, es) <- go Nothing details])
  where
    go :: Maybe Text -> Value -> [(Text, Value)]
    go here (Object o) =
      let kvs = sortOn fst [(Key.toText k, v) | (k, v) <- KeyMap.toList o]
          self = case here of
            Just p -> [(p, toJSON [object ["key" .= k, "value" .= v] | (k, v) <- kvs])]
            Nothing -> []
          below = concat [go (Just (maybe k (\p -> p <> "." <> k) here)) v | (k, v@(Object _)) <- kvs, not ("." `T.isInfixOf` k)]
       in self <> below
    go _ _ = []

-- ─── The contents ───────────────────────────────────────────────────────────

-- | A message's contents, before a target lays them out. Every string is
-- plain text, already cut to its limit.
data Contents = Contents
  { cTitle :: Maybe Text
  , cText :: Maybe Text
  , cSummary :: Maybe Text
  , cFields :: [Field]
  , cLinks :: [Link]
  -- ^ Only the links that passed the filter.
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

data Field = Field {fieldName :: Text, fieldValue :: Text}
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

data Link = Link {linkLabel :: Text, linkUrl :: Text}
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | The contents, and one line per link that was dropped: the message is
-- still sent, and the notifier records the lines as the forwarder's
-- template warning.
data Decoded = Decoded
  { dContents :: Contents
  , dDroppedLinks :: [Text]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | The JSON the corpus compares, and what a preview route returns: every
-- key present, @null@ for an absent string.
instance ToJSON Contents where
  toJSON c =
    object
      [ "title" .= cTitle c
      , "text" .= cText c
      , "summary" .= cSummary c
      , "fields" .= [object ["name" .= fieldName f, "value" .= fieldValue f] | f <- cFields c]
      , "links" .= [object ["label" .= linkLabel l, "url" .= linkUrl l] | l <- cLinks c]
      ]

instance ToJSON Decoded where
  toJSON d = object ["contents" .= dContents d, "dropped" .= dDroppedLinks d]

-- | Why a template's value is not contents. Each is a mistake in the
-- template's structure, so each is an error rather than a guess.
data ContentsError
  = -- | The template produced a document (an element or fragment).
    ContentsNotAValue
  | -- | Neither a string nor an object: what it was instead.
    ContentsWrongShape Text
  | ContentsUnknownKey Text
  | -- | The path of the value, and what it should have been.
    ContentsWrongType Text Text
  | ContentsTooManyFields Int
  | ContentsTooManyLinks Int
  | -- | None of @title@, @text@ or @summary@ has a non-blank string.
    ContentsNoText
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | The stable code of a 'ContentsError', as the corpus and the Console
-- name it.
contentsErrorCode :: ContentsError -> Text
contentsErrorCode = \case
  ContentsNotAValue -> "not_a_value"
  ContentsWrongShape _ -> "wrong_shape"
  ContentsUnknownKey _ -> "unknown_key"
  ContentsWrongType _ _ -> "wrong_type"
  ContentsTooManyFields _ -> "too_many_fields"
  ContentsTooManyLinks _ -> "too_many_links"
  ContentsNoText -> "no_text"

contentsErrorMessage :: ContentsError -> Text
contentsErrorMessage = \case
  ContentsNotAValue -> "the template produced a document; it must produce a string or an object of title, text, summary, fields and links"
  ContentsWrongShape what -> "the template produced " <> what <> "; it must produce a string or an object of title, text, summary, fields and links"
  ContentsUnknownKey k -> "unknown key " <> tshow k <> "; the keys are title, text, summary, fields and links"
  ContentsWrongType path expected -> path <> " must be " <> expected
  ContentsTooManyFields n -> tshow n <> " fields; at most " <> tshow (lFields forwarderLimits)
  ContentsTooManyLinks n -> tshow n <> " links; at most " <> tshow (lLinks forwarderLimits)
  ContentsNoText -> "none of title, text or summary has any text"

-- | A template's value as 'Contents' (spec, "What a template produces").
--
-- The first argument is the context's @console.url@: an @http://@ link is
-- kept only while that is itself @http://@ (the dev loop). Every other link
-- must be @https://@ with no whitespace, @<@, @>@ or @|@, and at most
-- 'lLinkUrl' characters (a cut URL would be a wrong link, so a long one is
-- dropped rather than cut); a link that is not is dropped with a line in
-- 'dDroppedLinks'. Strings over their limit are cut, ending in @…@; a blank
-- @title@, @text@ or @summary@ is absent.
decodeContents :: Maybe Text -> Value -> Either ContentsError Decoded
decodeContents consoleUrl = \case
  String s -> finish Contents {cTitle = Nothing, cText = Just s, cSummary = Nothing, cFields = [], cLinks = []} []
  Object o -> do
    case [k | k <- map Key.toText (KeyMap.keys o), k `notElem` contentKeys] of
      (k : _) -> Left (ContentsUnknownKey k)
      [] -> pure ()
    title <- optionalString "title" o
    text <- optionalString "text" o
    summary <- optionalString "summary" o
    fields <- optionalArray "fields" o
    links <- optionalArray "links" o
    if length fields > lFields forwarderLimits
      then Left (ContentsTooManyFields (length fields))
      else pure ()
    if length links > lLinks forwarderLimits
      then Left (ContentsTooManyLinks (length links))
      else pure ()
    fields' <- traverse (uncurry decodeField) (zip [0 :: Int ..] fields)
    links' <- traverse (uncurry decodeLink) (zip [0 :: Int ..] links)
    let (kept, dropped) = foldr sortLink ([], []) links'
    finish
      Contents {cTitle = title, cText = text, cSummary = summary, cFields = fields', cLinks = kept}
      dropped
  Null -> Left (ContentsWrongShape "null")
  Bool _ -> Left (ContentsWrongShape "a boolean")
  Number _ -> Left (ContentsWrongShape "a number")
  Array _ -> Left (ContentsWrongShape "an array")
  where
    limits = forwarderLimits
    contentKeys = ["title", "text", "summary", "fields", "links"]

    finish c dropped
      | all blank [cTitle c, cText c, cSummary c] = Left ContentsNoText
      | otherwise =
          Right
            Decoded
              { dContents =
                  c
                    { cTitle = kept (lTitle limits) (cTitle c)
                    , cText = kept (lText limits) (cText c)
                    , cSummary = kept (lSummary limits) (cSummary c)
                    }
              , dDroppedLinks = dropped
              }
    blank = maybe True (T.null . T.strip)
    -- A blank string is absent, so that the target's fallbacks apply (a
    -- blank summary next to a title gives Slack the title as its preview,
    -- not an empty line).
    kept n s = if blank s then Nothing else cut n <$> s

    optionalString k o = case KeyMap.lookup (Key.fromText k) o of
      Nothing -> Right Nothing
      Just (String s) -> Right (Just s)
      Just _ -> Left (ContentsWrongType k "a string")
    optionalArray k o = case KeyMap.lookup (Key.fromText k) o of
      Nothing -> Right []
      Just (Array xs) -> Right (toList xs)
      Just _ -> Left (ContentsWrongType k "an array")

    -- An item is an object of exactly two string keys.
    pair :: Text -> Text -> Text -> Int -> Value -> Either ContentsError (Text, Text)
    pair what a b i = \case
      Object o -> do
        let path = what <> "[" <> tshow i <> "]"
        case [k | k <- map Key.toText (KeyMap.keys o), k /= a, k /= b] of
          (k : _) -> Left (ContentsUnknownKey (path <> "." <> k))
          [] -> pure ()
        x <- stringAt path a o
        y <- stringAt path b o
        pure (x, y)
      _ -> Left (ContentsWrongType (what <> "[" <> tshow i <> "]") ("an object of " <> a <> " and " <> b))
    stringAt path k o = case KeyMap.lookup (Key.fromText k) o of
      Just (String s) -> Right s
      _ -> Left (ContentsWrongType (path <> "." <> k) "a string")

    decodeField i v = do
      (name, value) <- pair "fields" "name" "value" i v
      pure Field {fieldName = cut (lFieldName limits) name, fieldValue = cut (lFieldValue limits) value}

    decodeLink i v = do
      (label, url) <- pair "links" "label" "url" i v
      pure (Link {linkLabel = cut (lLinkLabel limits) label, linkUrl = url})

    sortLink l (kept, dropped) = case linkProblem (linkUrl l) of
      Nothing -> (l : kept, dropped)
      Just why -> (kept, ("link " <> tshow (linkLabel l) <> " dropped: " <> why) : dropped)

    httpAllowed = maybe False ("http://" `T.isPrefixOf`) consoleUrl
    linkProblem url
      | T.length url > lLinkUrl limits = Just ("its URL is over " <> tshow (lLinkUrl limits) <> " characters")
      | T.any unsafeUrlChar url = Just "its URL has whitespace, <, > or |"
      | Just rest <- T.stripPrefix "https://" url, not (T.null rest) = Nothing
      | httpAllowed, Just rest <- T.stripPrefix "http://" url, not (T.null rest) = Nothing
      | otherwise = Just "its URL is not https://"

-- | A string cut to @n@ characters, the last of which is then @…@.
cut :: Int -> Text -> Text
cut n t
  | T.length t <= n = t
  | otherwise = T.take (n - 1) t <> "…"

-- ─── Limits ─────────────────────────────────────────────────────────────────

-- | Every bound a forwarder template meets, in one place so the notifier,
-- control-plane's @GET \/lib\/forwarder-templates@ and the Console's help
-- say the same figures. Characters, except where the name says bytes.
data Limits = Limits
  { lTemplateBytes :: Int
  -- ^ The template's source, UTF-8.
  , lBodyBytes :: Int
  -- ^ The laid-out body (the notifier's to enforce).
  , lEvaluationMillis :: Int
  -- ^ Wall time per evaluation (the notifier's to enforce).
  , lErrorChars :: Int
  -- ^ The longest error a forwarder records.
  , lTitle :: Int
  , lText :: Int
  , lSummary :: Int
  , lFieldName :: Int
  , lFieldValue :: Int
  , lFields :: Int
  , lLinkLabel :: Int
  , lLinkUrl :: Int
  , lLinks :: Int
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON Limits where
  toJSON l =
    object
      [ "templateBytes" .= lTemplateBytes l
      , "bodyBytes" .= lBodyBytes l
      , "evaluationMillis" .= lEvaluationMillis l
      , "errorChars" .= lErrorChars l
      , "title" .= lTitle l
      , "text" .= lText l
      , "summary" .= lSummary l
      , "fieldName" .= lFieldName l
      , "fieldValue" .= lFieldValue l
      , "fields" .= lFields l
      , "linkLabel" .= lLinkLabel l
      , "linkUrl" .= lLinkUrl l
      , "links" .= lLinks l
      ]

forwarderLimits :: Limits
forwarderLimits =
  Limits
    { lTemplateBytes = 16384
    , lBodyBytes = 16384
    , lEvaluationMillis = 50
    , lErrorChars = 500
    , lTitle = 150
    , lText = 3000
    , lSummary = 1024
    , lFieldName = 100
    , lFieldValue = 1000
    , lFields = 10
    , lLinkLabel = 100
    , lLinkUrl = 2000
    , lLinks = 5
    }

-- ─── Evaluation and the save check ──────────────────────────────────────────

-- | Why a template gave no contents.
data TemplateFailure
  = -- | Its size in UTF-8 bytes.
    TemplateTooLarge Int
  | TemplateParseFailed Text
  | -- | The built-in libraries do not parse. Never the template's fault.
    TemplateLibrariesBroken Text
  | TemplateEvalFailed EvalError
  | TemplateContentsInvalid ContentsError
  deriving stock (Show, Eq)

-- | The code the corpus and the Console compare: @too_large@,
-- @ParseError@, @LibrariesBroken@, the 'EvalError' constructor (as
-- control-plane's template corpus names it), or 'contentsErrorCode'.
templateFailureCode :: TemplateFailure -> Text
templateFailureCode = \case
  TemplateTooLarge _ -> "too_large"
  TemplateParseFailed _ -> "ParseError"
  TemplateLibrariesBroken _ -> "LibrariesBroken"
  TemplateEvalFailed e -> T.takeWhile (/= ' ') (tshow e)
  TemplateContentsInvalid e -> contentsErrorCode e

-- | What a person reads, at most 'lErrorChars' characters: the parser's
-- message (line and column), the evaluator's, or the decoder's naming the
-- key.
templateFailureMessage :: TemplateFailure -> Text
templateFailureMessage f = cut (lErrorChars forwarderLimits) $ case f of
  TemplateTooLarge n -> "the template is " <> tshow n <> " bytes; at most " <> tshow (lTemplateBytes forwarderLimits)
  TemplateParseFailed m -> m
  TemplateLibrariesBroken m -> "the built-in libraries are broken: " <> m
  TemplateEvalFailed e -> tshow e
  TemplateContentsInvalid e -> contentsErrorMessage e

-- | A template's source, checked for size and parsed.
parseTemplate :: Text -> Either TemplateFailure Program
parseTemplate source
  | size > lTemplateBytes forwarderLimits = Left (TemplateTooLarge size)
  | otherwise = either (Left . TemplateParseFailed . T.pack . errorBundlePretty) Right (parseProgram source)
  where
    size = BS.length (TE.encodeUtf8 source)

-- | A parsed template evaluated against a context built by
-- 'forwarderContext', in 'templateOptions' with every library of
-- "TramajLibraries.Libraries" importable, and decoded. The link rule reads
-- the context's own @console.url@.
--
-- Pure and total; the time budget is the caller's (the notifier wraps this
-- in @timeout@ around @evaluate . force@ of the laid-out body, which is why
-- the results are 'NFData').
evaluateContents :: Program -> Value -> Either TemplateFailure Decoded
evaluateContents program ctx = do
  table <- either (Left . TemplateLibrariesBroken . T.intercalate "; ") Right templateLibraryTable
  output <- either (Left . TemplateEvalFailed) Right (evalProgramWith templateOptions table (fromAeson ctx) program)
  case output of
    ONode _ -> Left (TemplateContentsInvalid ContentsNotAValue)
    OValue v -> either (Left . TemplateContentsInvalid) Right (decodeContents consoleUrl (toAeson v))
  where
    consoleUrl = case ctx of
      Object o
        | Just (Object c) <- KeyMap.lookup "console" o
        , Just (String u) <- KeyMap.lookup "url" c ->
            Just u
      _ -> Nothing

-- | Why a template was refused at save time, and on which sample.
data SaveRefusal = SaveRefusal
  { srEvent :: Maybe Text
  -- ^ The sample's event, for a failure on one; 'Nothing' for size or parse.
  , srFailure :: TemplateFailure
  }
  deriving stock (Show, Eq)

saveRefusalMessage :: SaveRefusal -> Text
saveRefusalMessage r = case srEvent r of
  Nothing -> templateFailureMessage (srFailure r)
  Just ev -> "on the sample " <> ev <> ": " <> templateFailureMessage (srFailure r)

-- | The save check: the template is at most 'lTemplateBytes', parses, and
-- evaluates to valid contents on the sample of every event in the list that
-- has one (the forwarder's effective events, which the notifier knows: its
-- default set when the list is empty), each sample fitted to the
-- dimensions the template reads ('fitSampleToTemplate'). The first
-- failure, in the list's order, is the refusal. A dropped link is not a
-- refusal.
checkTemplate :: ForwarderInfo -> (Value -> Maybe Text) -> [Text] -> Text -> Either SaveRefusal Program
checkTemplate info titleOf events source = do
  program <- either (Left . SaveRefusal Nothing) Right (parseTemplate source)
  mapM_ (checkOne program) [(ev, sample) | ev <- events, Just sample <- [sampleFor ev]]
  pure program
  where
    checkOne program (ev, sample) =
      let (_, _, outcome) = fitSample (evaluateContents program . forwarderContext info titleOf) missingPath sample
       in either (Left . SaveRefusal (Just ev)) (const (Right ())) outcome

-- | The path a failure says is missing, for 'fitSample'.
missingPath :: TemplateFailure -> Maybe [Text]
missingPath (TemplateEvalFailed (PathNotFound path)) = Just path
missingPath _ = Nothing

-- | A sample envelope as a template is checked and previewed on: given the
-- dimensions the template reads and the sample does not count
-- ("TramajLibraries.Forwarder.Samples.fitSample"), with the names added.
-- A template that does not parse leaves it as it is. Never for a live
-- event.
fitSampleToTemplate :: ForwarderInfo -> (Value -> Maybe Text) -> Text -> Value -> (Value, [Text])
fitSampleToTemplate info titleOf source sample = case parseTemplate source of
  Left _ -> (sample, [])
  Right program ->
    let (fitted, added, _) = fitSample (evaluateContents program . forwarderContext info titleOf) missingPath sample
     in (fitted, added)

-- ─── Starters ───────────────────────────────────────────────────────────────

-- | One template per target that says what the built-in message says
-- ("Start from the default" in the Console): the headline, the bucket, the
-- facts of the event, the tenant and time, and an "Open in buckette" link
-- when the Console URL is known.
--
-- A dimension name is plain text, not a code span (contents are plain
-- text), and an amount is written as a number then its dimension ("worth
-- 500 credits", "short by 120 tokens"). The per-dimension maps are walked
-- through @$ctx.entries@ ('detailsEntries'), since tramaj cannot list an
-- object's keys.
--
-- The emoji outside the Basic Multilingual Plane are written as
-- @\\u{1F534}@ escapes here, which mean the same as the character itself.
-- That was a requirement while the Console's parser was tramaj-purs 0.4.1,
-- which refused such a character inside a string literal; 0.4.2 reads it as
-- tramaj-hs does, so a source may now hold one as itself.
starterTemplates :: [(Text, Text)]
starterTemplates =
  [ ("slack", starterPrelude <> slackRoot)
  , ("discord", starterPrelude <> discordRoot)
  , ("pagerduty", starterPrelude <> pagerDutyRoot)
  ]
  where
    slackRoot =
      T.unlines
        [ "{"
        , "  \"title\": $headline,"
        , "  \"summary\": $headline <> \": \" <> $subject <> $first-fact,"
        , "  \"text\": $text <> \"\\n\" <> $footer,"
        , "  \"links\": $links"
        , "}"
        ]
    discordRoot =
      T.unlines
        [ "{"
        , "  \"title\": $headline,"
        , "  \"text\": $text <> \"\\n\" <> $footer,"
        , "  \"links\": $links"
        , "}"
        ]
    pagerDutyRoot =
      T.unlines
        [ "{"
        , "  \"summary\": $subject <> \": \" <> $label <> $first-fact,"
        , "  \"text\": $text,"
        , "  \"links\": $links"
        , "}"
        ]

-- | The worked example of the spec and of control-plane's
-- @GET \/help\/forwarder-templates@: a low-balance message with the bucket's
-- title, the amount through @real@ and @format-number@ (an amount is an
-- integer at 40 and a float at 12.5), and the Console link only when there
-- is one. Held equal to the corpus case marked @"example": "worked-example"@.
forwarderWorkedExample :: Text
forwarderWorkedExample =
  T.unlines
    [ "@console = import(\"buckette/console\", {\"console\": $ctx.console, \"event\": $ctx.event})"
    , "@d = $ctx.event.details"
    , "{"
    , "  \"title\": \"Low on \" <> $d.dimension <> \": \" <> branch($ctx.bucket.title, eq($ctx.bucket.title, null), $ctx.bucket.id),"
    , "  \"text\": format-number(real($d.amount), 0, \",\") <> \" left\","
    , "  \"links\": branch([{\"label\": \"Open in buckette\", \"url\": $console.vals.bucket-url}], eq($console.vals.bucket-url, null), [])"
    , "}"
    ]

-- | The starter of one target.
starterTemplate :: Text -> Maybe Text
starterTemplate target = lookup target starterTemplates

-- | The bindings every starter shares. Written for a reader who edits it:
-- each binding is one idea.
starterPrelude :: Text
starterPrelude =
  T.unlines
    [ "@console = import(\"buckette/console\", {\"console\": $ctx.console, \"event\": $ctx.event})"
    , "@ev = $ctx.event.event"
    , "@d = lookup($ctx.event, \"details\", {})"
    , "@present = (o, k) => and(has($o, $k), not(eq(lookup($o, $k, null), null)))"
    , "@labels = {"
    , "  \"bucket.low_balance\": [\"⚠️\", \"Low balance\"],"
    , "  \"bucket.critical_balance\": [\"\\u{1F534}\", \"Critical balance\"],"
    , "  \"bucket.depleted\": [\"⛔\", \"Depleted\"],"
    , "  \"bucket.overage\": [\"\\u{1F4B8}\", \"In overage\"],"
    , "  \"bucket.overflow\": [\"⬆️\", \"Above its maximum\"],"
    , "  \"bucket.overage_cleared\": [\"✅\", \"Overage cleared\"],"
    , "  \"bucket.balance_recovered\": [\"✅\", \"Balance recovered\"],"
    , "  \"bucket.unspent_expiring\": [\"⏳\", \"Budget will be discarded at the next reset\"],"
    , "  \"bucket.replenish_discarded\": [\"\\u{1F5D1}\\u{FE0F}\", \"A refill discarded budget\"],"
    , "  \"bucket.depletion_projected\": [\"\\u{1F4C9}\", \"Projected to run out before the next refill\"],"
    , "  \"bucket.consume_shortfall\": [\"\\u{1F6AB}\", \"A request was refused for lack of budget\"],"
    , "  \"bucket.reserve_shortfall\": [\"\\u{1F6AB}\", \"A reservation was refused for lack of budget\"],"
    , "  \"bucket.claim_shortfall\": [\"\\u{1F6AB}\", \"A claim was refused for lack of budget\"],"
    , "  \"bucket.transfer_shortfall\": [\"\\u{1F6AB}\", \"A transfer was refused for lack of budget at its source\"],"
    , "  \"claim.granted\": [\"✅\", \"A claim was granted\"],"
    , "  \"claim.resources_available\": [\"\\u{1F514}\", \"A queued claim can proceed\"],"
    , "  \"claim.expired\": [\"⌛\", \"A queued claim gave up\"],"
    , "  \"claim.cancelled\": [\"\\u{1F6AB}\", \"A queued claim was cancelled\"],"
    , "  \"claim.reserved\": [\"\\u{1F512}\", \"A claim reservation was taken\"],"
    , "  \"claim.reservation_available\": [\"\\u{1F514}\", \"A queued claim reservation can proceed\"],"
    , "  \"claim.reservation_expired\": [\"⌛\", \"A queued claim reservation gave up\"],"
    , "  \"claim.reservation_cancelled\": [\"\\u{1F6AB}\", \"A queued claim reservation was cancelled\"],"
    , "  \"bucket.created\": [\"\\u{1F195}\", \"A bucket was created\"],"
    , "  \"bucket.consumed\": [\"➖\", \"Budget was consumed\"],"
    , "  \"bucket.transferred\": [\"↔️\", \"Budget was moved to another bucket\"],"
    , "  \"bucket.split\": [\"✂️\", \"A child bucket was split off\"],"
    , "  \"bucket.reclaimed\": [\"↩️\", \"Reclaimed into its parent\"],"
    , "  \"bucket.deleted\": [\"\\u{1F5D1}\\u{FE0F}\", \"Deletion requested\"],"
    , "  \"bucket.decommissioned\": [\"\\u{1F9F9}\", \"Deletion finished\"],"
    , "  \"bucket.archived\": [\"\\u{1F4E6}\", \"Archived: its expiry passed\"],"
    , "  \"bucket.frozen\": [\"\\u{1F9CA}\", \"Frozen\"],"
    , "  \"bucket.unfrozen\": [\"▶️\", \"Unfrozen\"],"
    , "  \"bucket.replenished\": [\"➕\", \"Refilled\"],"
    , "  \"bucket.poll_failed\": [\"\\u{1F4E1}\", \"Polling for its balance keeps failing\"],"
    , "  \"bucket.reserved\": [\"\\u{1F512}\", \"A hold was taken\"],"
    , "  \"bucket.reservation_grown\": [\"\\u{1F512}\", \"A hold was grown\"],"
    , "  \"bucket.reservation_committed\": [\"✅\", \"A hold was committed\"],"
    , "  \"bucket.overrun\": [\"\\u{1F3C3}\", \"A commit ran past the line\"],"
    , "  \"bucket.reservation_cancelled\": [\"\\u{1F513}\", \"A hold was cancelled\"],"
    , "  \"bucket.reservation_released\": [\"\\u{1F513}\", \"A hold was released\"],"
    , "  \"bucket.reservation_expired\": [\"⌛\", \"A hold expired\"],"
    , "  \"bucket.resources_available\": [\"\\u{1F514}\", \"A queued request can proceed\"],"
    , "  \"bucket.consume_expired\": [\"⌛\", \"A queued consume gave up\"],"
    , "  \"bucket.reserve_expired\": [\"⌛\", \"A queued reservation gave up\"],"
    , "  \"bucket.transfer_expired\": [\"⌛\", \"A queued transfer gave up\"],"
    , "  \"auction.round_cleared\": [\"\\u{1F528}\", \"An auction round cleared\"],"
    , "  \"bid.placed\": [\"\\u{1F64B}\", \"A bid was placed\"],"
    , "  \"bid.changed\": [\"✏️\", \"A bid was changed\"],"
    , "  \"bid.cancelled\": [\"✖️\", \"A bid was cancelled\"],"
    , "  \"bid.expired\": [\"⌛\", \"A bid expired unfilled\"],"
    , "  \"bid.won\": [\"\\u{1F3C6}\", \"A bid won\"],"
    , "  \"bid.outbid\": [\"\\u{1F948}\", \"A bid received nothing\"]"
    , "}"
    , "@emoji-label = lookup($labels, $ev, [\"\\u{1F4E3}\", $ev])"
    , "@label = lookup($emoji-label, 1, $ev)"
    , "@headline = lookup($emoji-label, 0, \"\\u{1F4E3}\") <> \" \" <> $label"
    , "@subject = branch(branch(\"a bucket\", $present($ctx.bucket, \"id\"), \"bucket \" <> str($ctx.bucket.id)), $present($ctx.bucket, \"title\"), $ctx.bucket.title)"
    , "@amount = branch(\"balance unknown\", $present($d, \"amount\"), str($d.amount) <> \" left\")"
    , "@share = branch(\"\", $present($d, \"fraction\"), \" (\" <> str($d.fraction) <> \"% of max)\")"
    , "@balance = branch([], $present($d, \"dimension\"), [str($d.dimension) <> \": \" <> $amount <> $share])"
    , "@for-bucket = branch(\"\", and(eq($ev, \"bucket.transfer_shortfall\"), $present($d, \"to_bucket_id\")), \"for bucket \" <> str($d.to_bucket_id))"
    , "@first-fact = branch(branch(\"\", not(eq($for-bucket, \"\")), \" — \" <> $for-bucket), $present($d, \"dimension\"), \" — \" <> str($d.dimension) <> \" \" <> $amount <> $share)"
    , "@entries = (path) => lookup($ctx.entries, $path, [])"
    , "@amounts = (path) => fold(map($entries($path), (e) => str($e.value) <> \" \" <> $e.key), \"\", (acc, s) => branch($acc <> \", \" <> $s, eq($acc, \"\"), $s))"
    , "@line = (what, path) => branch([$what <> \" \" <> $amounts($path)], eq($amounts($path), \"\"), [])"
    , "@by-cause = (what, path, after) => map($entries($path), (c) => $what <> \" \" <> $amounts($path <> \".\" <> $c.key) <> \" (\" <> $c.key <> \")\" <> $after)"
    , "@about = (x) => format-number(real($x), branch(0, lt(real($x), 10.0), 2), \",\")"
    , "@of-dose = (p) => branch(\" (\" <> format-number(product(real(lookup($p, \"share_of_dose\", 0)), 100.0), 0, \",\") <> \"% of the dose)\", eq(lookup($p, \"share_of_dose\", null), null), \"\")"
    , "@projected = map(filter($entries(\"projected.dimensions\"), (e) => eq(lookup($e.value, \"warns\", false), true)),"
    , "  (e) => \"at the recent rate, about \" <> $about($e.value.forfeited) <> \" \" <> $e.key <> \" would be discarded\" <> $of-dose($e.value))"
    , "@hours = (s) => format-number(quotient(real($s), 3600.0), 1, \",\") <> \" h\""
    , "@runs-out = map($entries(\"short\"), (e) => $e.key <> \" runs out\""
    , "  <> branch(\"\", $present($e.value, \"empty_at\"), \" at \" <> str($e.value.empty_at))"
    , "  <> branch(\"\", $present($e.value, \"seconds_before_refill\"), \", \" <> $hours($e.value.seconds_before_refill) <> \" before the refill\"))"
    , "@worth = $line(\"worth\", \"value\")"
    , "@canceller = branch({}, $present($d, \"cancelled_by\"), lookup($d, \"cancelled_by\", {}))"
    , "@by = branch([], $present($canceller, \"api_key_name\"), [\"cancelled by key \" <> str(lookup($canceller, \"api_key_name\", \"\"))])"
    , "@id-line = (what, k) => branch([], $present($d, $k), [$what <> \" \" <> str(lookup($d, $k, \"\"))])"
    , "@in-unit = branch(\"\", $present($d, \"price_unit\"), \" \" <> str(lookup($d, \"price_unit\", \"\")))"
    , "@sale = eq(lookup($d, \"auction_kind\", \"\"), \"bucket\")"
    , "@bid = branch([], and($present($d, \"units\"), $present($d, \"price\")), [branch(str($d.units) <> \" units at \" <> str($d.price) <> $in-unit <> \" a unit\", $sale, str($d.price) <> $in-unit <> \" for the bucket\")])"
    , "@won = branch([], and($present($d, \"units_awarded\"), $present($d, \"price_paid\")), [branch(\"won \" <> str($d.units_awarded) <> \" units at \" <> str($d.price_paid) <> $in-unit <> \" a unit\", $sale, \"won the bucket for \" <> str($d.price_paid) <> $in-unit)])"
    , "@round = branch([], and($present($d, \"lot\"), $present($d, \"allocated\")), [str($d.allocated) <> \" of \" <> str($d.lot) <> \" units awarded\"])"
    , "@clearing = branch([], $present($d, \"clearing_price\"), [\"clearing price \" <> str($d.clearing_price) <> branch(\"\", $present($d, \"price_unit\"), \" \" <> str(lookup($d, \"price_unit\", \"\"))) <> \" a unit\"])"
    , "@facts = branch($balance,"
    , "  eq($ev, \"bucket.balance_recovered\"), concat($balance, branch([], $present($d, \"previous_level\"), [\"was \" <> str($d.previous_level)])),"
    , "  eq($ev, \"bucket.unspent_expiring\"), concat(branch([], $present($d, \"reset_at\"), [\"resets at \" <> str($d.reset_at)]), $projected, $by-cause(\"would discard\", \"expiring\", \" if nothing were spent\")),"
    , "  eq($ev, \"bucket.replenish_discarded\"), $by-cause(\"discarded\", \"discarded\", \"\"),"
    , "  eq($ev, \"bucket.depletion_projected\"), concat(branch([], $present($d, \"next_refill_at\"), [\"next refill at \" <> str($d.next_refill_at)]), $runs-out),"
    , "  or(eq($ev, \"bucket.consume_shortfall\"), eq($ev, \"bucket.reserve_shortfall\"), eq($ev, \"bucket.claim_shortfall\"), eq($ev, \"bucket.transfer_shortfall\")),"
    , "    concat($line(\"short by\", \"shortfall\"), $worth, branch([], not(eq($for-bucket, \"\")), [$for-bucket])),"
    , "  or(eq($ev, \"claim.cancelled\"), eq($ev, \"claim.reservation_cancelled\")), concat($by, $worth),"
    , "  or(eq($ev, \"claim.granted\"), eq($ev, \"claim.resources_available\"), eq($ev, \"claim.expired\"), eq($ev, \"claim.reserved\"), eq($ev, \"claim.reservation_available\"), eq($ev, \"claim.reservation_expired\")), $worth,"
    , "  eq($ev, \"bucket.consumed\"), concat($line(\"consumed\", \"coConsumed\"), $line(\"consumed\", \"amounts\")),"
    , "  eq($ev, \"bucket.transferred\"), concat($line(\"moved\", \"toMoved\"), $id-line(\"to bucket\", \"to_bucket_id\")),"
    , "  eq($ev, \"bucket.split\"), $id-line(\"child bucket\", \"srChildId\"),"
    , "  eq($ev, \"bucket.reclaimed\"), $line(\"returned\", \"rrReclaimed\"),"
    , "  eq($ev, \"bucket.archived\"), $line(\"discarded unspent\", \"remainder\"),"
    , "  or(eq($ev, \"bucket.frozen\"), eq($ev, \"bucket.unfrozen\")), $id-line(\"reason:\", \"reason\"),"
    , "  eq($ev, \"bucket.replenished\"), concat($line(\"added\", \"amounts\"), $line(\"added\", \"repAdded\")),"
    , "  eq($ev, \"bucket.poll_failed\"), $id-line(\"last:\", \"detail\"),"
    , "  eq($ev, \"bucket.reserved\"), concat($line(\"holding\", \"rsReservation.rvAmounts\"), $line(\"holding\", \"amounts\")),"
    , "  eq($ev, \"bucket.reservation_grown\"), concat($line(\"grown by\", \"amounts\"), $line(\"now holding\", \"held_amounts\")),"
    , "  eq($ev, \"bucket.reservation_committed\"), concat($line(\"spent\", \"amounts\"), $line(\"of a hold of\", \"held_amounts\"), $line(\"past the line by\", \"overrun\")),"
    , "  eq($ev, \"bucket.overrun\"), concat($line(\"past the line by\", \"overrun\"), $line(\"charged\", \"amounts\"), $line(\"of a hold of\", \"held_amounts\")),"
    , "  or(eq($ev, \"bucket.reservation_cancelled\"), eq($ev, \"bucket.reservation_released\"), eq($ev, \"bucket.reservation_expired\")), $line(\"released\", \"amounts\"),"
    , "  eq($ev, \"bucket.resources_available\"), $line(\"available now:\", \"amounts\"),"
    , "  or(eq($ev, \"bucket.consume_expired\"), eq($ev, \"bucket.reserve_expired\"), eq($ev, \"bucket.transfer_expired\")), concat($line(\"asked\", \"requested\"), $id-line(\"reason:\", \"reason\")),"
    , "  eq($ev, \"auction.round_cleared\"), concat($round, $clearing),"
    , "  or(eq($ev, \"bid.placed\"), eq($ev, \"bid.changed\"), eq($ev, \"bid.cancelled\"), eq($ev, \"bid.expired\")), concat($bid, $id-line(\"reason:\", \"reason\")),"
    , "  eq($ev, \"bid.won\"), concat($won, $id-line(\"award bucket\", \"award_bucket_id\")),"
    , "  eq($ev, \"bid.outbid\"), concat(branch([], $present($d, \"price\"), [\"bid \" <> str($d.price) <> $in-unit <> branch(\" a unit\", $sale, \" for the bucket\")]), $id-line(\"outcome:\", \"outcome\")))"
    , "@text = fold($facts, $subject, (acc, line) => $acc <> \"\\n\" <> $line)"
    , "@footer = \"tenant \" <> str(lookup($ctx.event, \"tenant_id\", \"\")) <> \" · \" <> str(lookup($ctx.event, \"timestamp\", \"\"))"
    , "@links = branch([], not(eq($console.vals.bucket-url, null)), [{\"label\": \"Open in buckette\", \"url\": $console.vals.bucket-url}])"
    ]

tshow :: Show a => a -> Text
tshow = T.pack . show
