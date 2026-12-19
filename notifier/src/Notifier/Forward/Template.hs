-- | A forwarder's Tramaj template, evaluated by the notifier:
-- what the context is,
-- the budget each evaluation runs under, and the fallback to the built-in
-- message when it fails.
--
-- The contract (the context, the contents decoder, the save check, the
-- samples) is @tramaj-libraries@' "TramajLibraries.Forwarder", shared with
-- control-plane and held equal to the Console's twin by a corpus. What is
-- the notifier's own:
--
-- * __The budget.__ 50 ms of wall time per evaluation, and 16 KiB of
--   laid-out body ('TramajLibraries.Forwarder.forwarderLimits'). The whole
--   of it, parse to laid-out body, is forced under @timeout@
--   ('withinBudget'): tramaj is lazy, so the work happens when the body is
--   forced, not when 'evaluateContents' returns. 'EvalError' has no
--   'NFData', so a failure is forced as its message.
-- * __The layout and its escaping__, in "Notifier.Forward.Buckette"
--   ('renderContents'): nothing a template returns becomes Slack or Discord
--   markup, or JSON other than a string.
-- * __The fallback.__ A failure sends the built-in message instead, and
--   says why on the forwarder; a message is never lost to a template.
module Notifier.Forward.Template
  ( -- * The context
    consoleUrlOf
  , forwarderInfo
    -- * Evaluation
  , evaluationBudgetMicros
  , withinBudget
  , templateRender
  , Outcome (..)
  , renderForwarder
    -- * The save check and the preview
  , saveCheck
  , preview
  , testMessage
  ) where

import Control.DeepSeq (NFData, force)
import Control.Exception (SomeAsyncException, SomeException, evaluate, fromException, throwIO, try)
import Data.Aeson (Value (..), encode, toJSON)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BSL
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import System.Timeout (timeout)

import Data.Time (getCurrentTime)
import Notifier.Forward.Buckette (Rendered (..), eventName, render, renderContents, templated, withHeldNote)
import Notifier.Forward.Throttle (heldNote, previewHeld, throttleSummary, throttles)
import Notifier.Forward.Target (Target, targetToText, withCredential)
import Notifier.Metadata (bucketTitle, lookupReserved)
import Notifier.Types.Forwarders (PreviewResponse (..))
import TramajLibraries.Forwarder
  ( Decoded (..)
  , ForwarderInfo (..)
  , Limits (..)
  , checkTemplate
  , evaluateContents
  , fitSampleToTemplate
  , forwarderContext
  , forwarderLimits
  , normaliseConsoleUrl
  , parseTemplate
  , saveRefusalMessage
  , templateFailureMessage
  )
import TramajLibraries.Forwarder.Samples (sampleFor)

-- ─── The context ────────────────────────────────────────────────────────────

-- | The forwarder's Console URL, from its @buckette\/console-url@ metadata
-- (read through the one helper, "Notifier.Metadata"), normalised: 'Nothing'
-- unless it is an @https://@ URL, or an @http://@ one on localhost.
consoleUrlOf :: Value -> Maybe Text
consoleUrlOf meta = case lookupReserved "console-url" meta of
  Just (String s) -> normaliseConsoleUrl s
  _ -> Nothing

-- | What the context says about the forwarder.
forwarderInfo :: Target -> Text -> Maybe Text -> ForwarderInfo
forwarderInfo target label console =
  ForwarderInfo {fiTarget = targetToText target, fiLabel = label, fiConsoleUrl = console}

-- ─── Evaluation ─────────────────────────────────────────────────────────────

-- | 'lEvaluationMillis', in microseconds, for 'withinBudget'.
evaluationBudgetMicros :: Int
evaluationBudgetMicros = lEvaluationMillis forwarderLimits * 1000

-- | Forces a value under a wall-time budget (microseconds; @0@ is already
-- over it). 'Left' says why it gave nothing: over the budget, or an
-- exception while forcing (a bug in the evaluator, which must not cost the
-- delivery). Asynchronous exceptions are not caught: they are not the
-- template's.
withinBudget :: NFData a => Int -> Either Text a -> IO (Either Text a)
withinBudget micros x = do
  r <- try (timeout micros (evaluate (force x)))
  case r of
    Right (Just v) -> pure v
    Right Nothing -> pure (Left ("over its time budget of " <> tshow (lEvaluationMillis forwarderLimits) <> " ms"))
    Left (e :: SomeException)
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> pure (Left (T.take 500 ("the template could not be evaluated: " <> T.pack (show e))))

-- | A template, parsed, evaluated on the event's context and laid out for
-- the target. Pure; 'withinBudget' runs it. The result is the message
-- ('Nothing' when the target sends nothing for this event) and the decoded
-- contents, whose 'dDroppedLinks' are warnings. 'Left' is the failure's
-- message, at most 500 characters.
templateRender :: Target -> ForwarderInfo -> Text -> Value -> Either Text (Maybe Rendered, Decoded)
templateRender target info source env = do
  program <- first templateFailureMessage (parseTemplate source)
  decoded <- first templateFailureMessage (evaluateContents program (forwarderContext info bucketTitle env))
  let rendered = renderContents target (dContents decoded) env
      size = maybe 0 (fromIntegral . BSL.length . encode . rBody) rendered :: Int
  if size > lBodyBytes forwarderLimits
    then Left ("the message is " <> tshow size <> " bytes once laid out; at most " <> tshow (lBodyBytes forwarderLimits))
    else Right (rendered, decoded)

-- | What a forwarder sends for one event, and what to record on it.
data Outcome = Outcome
  { oRendered :: Maybe Rendered
    -- ^ The message to queue; 'Nothing' when the target sends nothing.
  , oFailure :: Maybe Text
    -- ^ The template failed and 'oRendered' is the built-in message.
  , oWarning :: Maybe Text
    -- ^ The template's message was used, with something dropped.
  }

-- | The message of one forwarder for one event: its template's when it has
-- one that works within the budget, else the built-in one. The template
-- is not run for what it does not shape ('templated'). The budget is a
-- parameter for the tests; the ingress passes 'evaluationBudgetMicros'.
renderForwarder :: Int -> Target -> ForwarderInfo -> Maybe Text -> Value -> IO Outcome
renderForwarder budget target info mTemplate env = case mTemplate of
  Just source | templated target env -> do
    r <- withinBudget budget (templateRender target info source env)
    pure $ case r of
      Right (rendered, decoded) ->
        Outcome
          { oRendered = rendered
          , oFailure = Nothing
          , oWarning = if null (dDroppedLinks decoded) then Nothing else Just (T.intercalate "; " (dDroppedLinks decoded))
          }
      Left err -> Outcome {oRendered = builtIn, oFailure = Just err, oWarning = Nothing}
  _ -> pure Outcome {oRendered = builtIn, oFailure = Nothing, oWarning = Nothing}
  where
    builtIn = render target (fiConsoleUrl info) env

-- ─── The save check and the preview ─────────────────────────────────────────

-- | The save check, before anything is stored: the template is at most
-- 16 KiB and parses ('checkTemplate'), and on the sample of every event of
-- the list that has one and that the template shapes, it gives valid
-- contents and a body of at most 16 KiB within the time budget. 'Left' is
-- the 400's message, naming the sample.
saveCheck :: Target -> ForwarderInfo -> [Text] -> Text -> IO (Either Text ())
saveCheck target info events source =
  case checkTemplate info bucketTitle shaped source of
    Left refusal -> pure (Left (saveRefusalMessage refusal))
    Right _ -> go [(ev, s) | ev <- shaped, Just s <- [sampleFor ev]]
  where
    shaped = [ev | ev <- events, maybe True (templated target) (sampleFor ev)]
    go [] = pure (Right ())
    go ((ev, raw) : rest) = do
      s <- fitted info source raw
      r <- withinBudget evaluationBudgetMicros (templateRender target info source s)
      case r of
        Left err -> pure (Left ("on the sample " <> ev <> ": " <> err))
        Right _ -> go rest

-- | @POST \/admin\/forwarders\/preview@: the message the forwarder would
-- send for the sample of one event. For an event the throttle covers, the
-- message as a repeat carries it, with the line about 12 held back
-- ('Notifier.Forward.Throttle.previewHeld'), and 'pvThrottle' says what the
-- throttle does. Stores and sends nothing; a PagerDuty
-- body carries a placeholder where the routing key goes. 'Nothing' when
-- there is no sample for that event.
preview :: Target -> ForwarderInfo -> Maybe Text -> Text -> IO (Maybe PreviewResponse)
preview target info mTemplate ev = case sampleFor ev of
  Nothing -> pure Nothing
  Just raw -> do
    let template = mTemplate >>= nonBlank
    sample <- maybe (pure raw) (\source -> fitted info source raw) template
    contents <- case template of
      Just source | templated target sample ->
        either (const Nothing) (Just . toJSON . snd)
          <$> withinBudget evaluationBudgetMicros (templateRender target info source sample)
      _ -> pure Nothing
    outcome <- renderForwarder evaluationBudgetMicros target info template sample
    now <- getCurrentTime
    let throttled = throttles target ev
        noted
          | throttled = withHeldNote target (heldNote now (previewHeld now))
          | otherwise = id
    pure $ Just PreviewResponse
      { pvOk = not (isJust (oFailure outcome))
      , pvContents = if isJust (oFailure outcome) then Nothing else contents
      , pvBody = withCredential target "<routing key>" . noted . rBody <$> oRendered outcome
      , pvError = oFailure outcome
      , pvThrottle = if throttled then Just throttleSummary else Nothing
      }

-- | What the test route sends for a Slack or Discord forwarder: the sample
-- of its first effective event that has one, through its template (or the
-- built-in message), and the template's failure if it fell back. 'Nothing'
-- when no effective event has a sample; the caller then sends the fixed
-- sample. PagerDuty's test is not this: it stays an @info@ trigger and its
-- resolve ("Notifier.Forward.Buckette.renderTest").
testMessage :: Target -> ForwarderInfo -> Maybe Text -> [Text] -> IO (Maybe (Value, Maybe Text))
testMessage target info mTemplate events =
  case [s | ev <- events, Just s <- [sampleFor ev], isJust (eventName s)] of
    [] -> pure Nothing
    (raw : _) -> do
      let template = mTemplate >>= nonBlank
      sample <- maybe (pure raw) (\source -> fitted info source raw) template
      outcome <- renderForwarder evaluationBudgetMicros target info template sample
      pure ((\r -> (rBody r, oFailure outcome)) <$> oRendered outcome)

-- | A sample as the save check, the preview and the test message use it:
-- given the dimensions the template reads where the sample counts others
-- ('fitSampleToTemplate'). Samples only; a
-- delivered event is never fitted. Fitting runs the template up to nine
-- times, so it gets nine budgets; past them, or on any failure, the
-- sample is used as it is and the run that follows says what failed.
fitted :: ForwarderInfo -> Text -> Value -> IO Value
fitted info source raw =
  either (const raw) id
    <$> withinBudget (9 * evaluationBudgetMicros) (Right (fst (fitSampleToTemplate info bucketTitle source raw)))

nonBlank :: Text -> Maybe Text
nonBlank t = if T.null (T.strip t) then Nothing else Just t

tshow :: Show a => a -> Text
tshow = T.pack . show
