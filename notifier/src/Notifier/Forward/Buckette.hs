{-# LANGUAGE LambdaCase #-}
-- | Everything the forwarding machinery knows about buckette: the envelope a
-- delivery carries (@docs\/events.md@), the event names, which ones a target
-- sends by default, and how each is written for a target. Kept in this one
-- module on purpose: the outbox, the worker and the routes know none of it, so a
-- notifier that relayed something else would replace this module and keep
-- the rest.
--
-- Rendering happens at ingress: the outbox holds the bytes that will be
-- sent, less the credential ('Notifier.Forward.Target.withCredential' adds
-- PagerDuty's routing key at send time). A forwarder's message is either
-- the built-in one ('render') or its Tramaj template's contents laid out
-- here ('renderContents'): the template
-- gives plain text, and this module keeps the envelope, every escape,
-- Discord's @allowed_mentions@ and colour, and PagerDuty's dedup key,
-- severity and action. "Notifier.Forward.Template" decides which.
--
-- PagerDuty (Events API v2): one incident per bucket and dimension
-- ('dedupKey'), so critical then depleted is one incident whose severity
-- rises, not two pages. @bucket.balance_recovered@ resolves it, and so does
-- @bucket.overage_cleared@ when the dimension is back to normal; one that
-- climbs out of overage into low or critical leaves it open (core sends
-- that level's own event too, which updates it).
module Notifier.Forward.Buckette
  ( Rendered (..)
  , defaultEvents
  , sendsEvent
  , eventName
  , render
  , renderContents
  , templated
  , consoleLink
  , renderSummary
  , withHeldNote
  , renderTest
  , sampleEvent
  , dedupKey
  , validEventName
  ) where

import Control.DeepSeq (NFData)
import Control.Applicative ((<|>))
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isAsciiLower, isDigit, isHexDigit)
import Data.Foldable (toList)
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Scientific (FPFormat (Fixed), Scientific, formatScientific, isInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..))
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import GHC.Generics (Generic)
import Notifier.Forward.Target (Target (..))
import Notifier.Metadata (bucketTitle, claimTitle)
import TramajLibraries.Forwarder (Contents (..), Field (..), Link (..))

-- | One message for the outbox.
data Rendered = Rendered
  { rEvent    :: Text
  , rBody     :: Value
  , rDedupKey :: Maybe Text
    -- ^ PagerDuty only; 'Nothing' for Slack and Discord.
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | What a forwarder created with no event list sends.
--
-- Slack and Discord: the alerts (low, critical, depleted, overage), the two
-- recoveries, the "budget on both sides" events (the unspent warning, the
-- discard, and the four shortfalls: consume, reserve, claim, transfer), and
-- the projected-depletion warning.
--
-- PagerDuty: what is worth a page (critical, depleted, overage), the two
-- events that resolve one, and the projected-depletion warning (an @info@
-- trigger with its own dedup key, since it names no single dimension; no
-- event resolves it).
--
-- @bucket.depletion_projected@ joined both sets on 2026-11-23: a forwarder with no list
-- follows this set, so the ones already saved that way started sending it;
-- one saved with a list sends what it lists. control-plane
-- keeps a copy of this set for the Console, changed with this one.
defaultEvents :: Target -> [Text]
defaultEvents TargetPagerDuty =
  [ "bucket.critical_balance"
  , "bucket.depleted"
  , "bucket.overage"
  , "bucket.overage_cleared"
  , "bucket.balance_recovered"
  , "bucket.depletion_projected"
  ]
defaultEvents _ =
  [ "bucket.low_balance"
  , "bucket.critical_balance"
  , "bucket.depleted"
  , "bucket.overage"
  , "bucket.overage_cleared"
  , "bucket.balance_recovered"
  , "bucket.unspent_expiring"
  , "bucket.replenish_discarded"
  , "bucket.consume_shortfall"
  , "bucket.reserve_shortfall"
  , "bucket.claim_shortfall"
  , "bucket.transfer_shortfall"
  , "bucket.depletion_projected"
  ]

-- | Whether a forwarder with this event list sends this event.
sendsEvent :: Target -> [Text] -> Text -> Bool
sendsEvent target [] ev = ev `elem` defaultEvents target
sendsEvent _ evs ev     = ev `elem` evs

-- | An event name as a forwarder may list it: @<word>.<word>@ in lowercase,
-- digits and @_@. Any name from @docs\/events.md@ passes; the notifier does
-- not keep that list, so a name core never sends is accepted and never
-- matches.
validEventName :: Text -> Bool
validEventName ev = case T.splitOn "." ev of
  [a, b] -> word a && word b
  _      -> False
  where
    word w = not (T.null w) && T.length w <= 64 && T.all (\c -> isAsciiLower c || isDigit c || c == '_') w

-- | The envelope's @event@, when the body is a buckette envelope at all.
eventName :: Value -> Maybe Text
eventName (Object o) = case KeyMap.lookup "event" o of
  Just (String ev) -> Just ev
  _                -> Nothing
eventName _ = Nothing

-- | Renders a delivery for a target, with the built-in message. 'Nothing'
-- when the body has no @event@, which a buckette delivery always has, and
-- for PagerDuty when the event changes nothing about an incident (an
-- @overage_cleared@ that is not back to normal).
--
-- The second argument is the forwarder's Console URL, already through
-- 'TramajLibraries.Forwarder.normaliseConsoleUrl': with it, and both ids in
-- the event, the message gains an "Open in buckette" link ('consoleLink').
render :: Target -> Maybe Text -> Value -> Maybe Rendered
render target console env = do
  ev <- eventName env
  let link = consoleLink console env
  case target of
    TargetSlack ->
      pure Rendered { rEvent = ev, rBody = slackMessage link (describe slackMarkup env ev), rDedupKey = Nothing }
    TargetDiscord ->
      pure Rendered { rEvent = ev, rBody = discordMessage link (describe discordMarkup env ev), rDedupKey = Nothing }
    TargetPagerDuty -> do
      action <- pagerDutyAction env ev
      let key = dedupKey env ev
      pure Rendered
        { rEvent = ev
        , rBody = pagerDutyEvent action key link (describe plainMarkup env ev) env ev
        , rDedupKey = Just key
        }

-- | Whether a forwarder's template shapes this event's message. Every event
-- does, except what PagerDuty does not trigger on: a resolve carries only
-- its key, and an event that changes nothing is not sent at all.
templated :: Target -> Value -> Bool
templated TargetPagerDuty env = case eventName env >>= pagerDutyAction env of
  Just Trigger -> True
  _            -> False
templated _ env = isJust (eventName env)

-- | A template's contents laid out for a target, inside the envelope the
-- notifier keeps (spec, "What a template produces"). Every string is
-- escaped for the target here; the links were filtered by the decoder
-- ('TramajLibraries.Forwarder.decodeContents'). A PagerDuty resolve is the
-- built-in one: a caller asks this only for a 'templated' event.
renderContents :: Target -> Contents -> Value -> Maybe Rendered
renderContents target c env = do
  ev <- eventName env
  case target of
    TargetSlack ->
      pure Rendered { rEvent = ev, rBody = slackContents c, rDedupKey = Nothing }
    TargetDiscord ->
      pure Rendered { rEvent = ev, rBody = discordContents c env ev, rDedupKey = Nothing }
    TargetPagerDuty -> do
      action <- pagerDutyAction env ev
      let key = dedupKey env ev
      pure Rendered
        { rEvent = ev
        , rBody = case action of
            Trigger -> pagerDutyContents key c env ev
            Resolve -> pagerDutyEvent Resolve key Nothing (describe plainMarkup env ev) env ev
        , rDedupKey = Just key
        }

-- | @<console>\/console\/<tenant_id>\/bucket\/<bucket_id>@, the Console
-- page of the event's bucket, when the forwarder has a Console URL and the
-- event both ids. The ids come from a delivery whose signature was just
-- checked and are UUIDs; anything else gives no link.
consoleLink :: Maybe Text -> Value -> Maybe Text
consoleLink console env = do
  base <- console
  tenant <- idField "tenant_id"
  bucket <- idField "bucket_id"
  pure (base <> "/console/" <> tenant <> "/bucket/" <> bucket)
  where
    idField k = case lookupKey k env of
      String t | not (T.null t), T.length t <= 64, T.all (\ch -> isHexDigit ch || ch == '-') t -> Just t
      _ -> Nothing

openLabel :: Text
openLabel = "Open in buckette"

-- | The message that replaces the rows past the first few of a burst
-- ("…and 37 more events"), with the count per event name. 'Nothing' for a
-- target whose bursts are not folded: PagerDuty's dedup key already
-- collapses repeats per bucket and dimension.
renderSummary :: Target -> Int -> [(Text, Int)] -> Maybe Value
renderSummary TargetSlack total counts =
  Just $ object
    [ "text" .= fallback
    , "blocks" .=
        [ object
            [ "type" .= ("section" :: Text)
            , "text" .= mrkdwn (fallback <> "\n" <> T.intercalate "\n" (map line counts))
            ]
        ]
    ]
  where
    fallback = summaryLine total
    line (ev, n) = "• `" <> escape ev <> "`: " <> tshow n
renderSummary TargetDiscord total counts =
  Just $ discordBody
    [ "title" .= summaryLine total
    , "description" .= T.take 4000 (T.intercalate "\n" [ "• " <> discordCode ev <> ": " <> tshow n | (ev, n) <- counts ])
    , "color" .= greyColour
    ]
renderSummary TargetPagerDuty _ _ = Nothing

-- | A message with the throttle's line about the events held back before
-- it ("Notifier.Forward.Throttle.heldNote"), added by the notifier after
-- the built-in message or a template's contents are laid out, so a
-- template can neither drop it nor reword it. Slack: one more context
-- block at the end. Discord: a last line of the embed's description.
-- PagerDuty is never throttled and gets the body back unchanged, as does a
-- body that is not the shape this module lays out.
withHeldNote :: Target -> Text -> Value -> Value
withHeldNote TargetSlack note (Object o) = case KeyMap.lookup "blocks" o of
  Just (Array bs) ->
    Object (KeyMap.insert "blocks" (Array (bs <> pure contextBlock)) o)
  _ -> Object (KeyMap.insert "blocks" (Array (pure contextBlock)) o)
  where
    contextBlock = object
      [ "type" .= ("context" :: Text)
      , "elements" .= [mrkdwn ("_" <> escape (T.take 300 note) <> "_")]
      ]
withHeldNote TargetDiscord note (Object o) = case KeyMap.lookup "embeds" o of
  Just (Array es) | Just (Object e) <- listToMaybe (toList es) ->
    let line = discordEscape (T.take 300 note)
        description = case KeyMap.lookup "description" e of
          Just (String d) | not (T.null d) -> T.take (4090 - T.length line) d <> "\n\n*" <> line <> "*"
          _ -> "*" <> line <> "*"
        e' = Object (KeyMap.insert "description" (String description) e)
    in Object (KeyMap.insert "embeds" (Array (pure e' <> foldMap pure (drop 1 (toList es)))) o)
  _ -> Object o
withHeldNote _ _ body = body

summaryLine :: Int -> Text
summaryLine total = "…and " <> tshow total <> " more " <> plural total "event" "events" <> " from buckette"

-- | What the test route sends, in order: the sample event for Slack and
-- Discord. For PagerDuty, a page about the sample would wake someone, so
-- it is an @info@ trigger saying it is a test, followed by the resolve
-- that closes it.
renderTest :: Target -> UTCTime -> [Value]
renderTest TargetPagerDuty now =
  [ object
      [ "event_action" .= ("trigger" :: Text)
      , "dedup_key" .= key
      , "client" .= ("buckette" :: Text)
      , "payload" .= object
          [ "summary" .= ("buckette test message: this integration works (resolved at once)" :: Text)
          , "source" .= ("buckette notifier" :: Text)
          , "severity" .= ("info" :: Text)
          , "timestamp" .= iso8601Show now
          , "class" .= ("test" :: Text)
          ]
      ]
  , object
      [ "event_action" .= ("resolve" :: Text)
      , "dedup_key" .= key
      ]
  ]
  where key = "buckette:test:" <> T.pack (iso8601Show now)
renderTest target now = maybeToList (rBody <$> render target Nothing (sampleEvent now))

-- | A plausible event for the test route: a critical balance on a bucket
-- called "Example bucket".
sampleEvent :: UTCTime -> Value
sampleEvent now =
  object
    [ "event" .= ("bucket.critical_balance" :: Text)
    , "tenant_id" .= ("00000000-0000-0000-0000-000000000000" :: Text)
    , "bucket_id" .= ("00000000-0000-0000-0000-000000000001" :: Text)
    , "timestamp" .= iso8601Show now
    , "details" .= object
        [ "dimension" .= ("tokens" :: Text)
        , "level" .= ("critical" :: Text)
        , "amount" .= (12 :: Int)
        , "fraction" .= (4 :: Int)
        ]
    , "bucket_metadata" .= object ["buckette/bucket-title" .= ("Example bucket (test message)" :: Text)]
    ]

-- | PagerDuty's dedup key: @buckette:<tenant>:<bucket>:<dimension>@, per
-- bucket and dimension and not per level. An event with no dimension uses
-- its own name in its place. At most 255 characters, PagerDuty's limit.
dedupKey :: Value -> Text -> Text
dedupKey env ev =
  T.take 255 (T.intercalate ":" ["buckette", field "tenant_id", field "bucket_id", dim])
  where
    field k = case lookupKey k env of
      String t -> t
      _        -> ""
    dim = case lookupKey "dimension" (lookupKey "details" env) of
      String d | not (T.null d) -> d
      _                         -> ev

-- ─── Internal ────────────────────────────────────────────────────────────────

lookupKey :: Key.Key -> Value -> Value
lookupKey k (Object o) = fromMaybe Null (KeyMap.lookup k o)
lookupKey _ _          = Null

-- | How a target writes the tenant's text: as plain text, and inside an
-- inline code span (dimension and event names).
data Markup = Markup
  { mText :: Text -> Text
  , mCode :: Text -> Text
  }

slackMarkup :: Markup
slackMarkup = Markup { mText = escape, mCode = \t -> "`" <> escape t <> "`" }

discordMarkup :: Markup
discordMarkup = Markup { mText = discordEscape, mCode = discordCode }

-- | PagerDuty shows text as it is.
plainMarkup :: Markup
plainMarkup = Markup { mText = id, mCode = id }

-- | What a message says, before it is laid out for a target.
data Description = Description
  { dEmoji     :: Text
  , dLabel     :: Text
    -- ^ The level or what happened, plain text ("Critical balance").
  , dSubject   :: Text
    -- ^ The bucket's title, else its id. Raw: each layout escapes it.
  , dLines     :: [Text]
    -- ^ The facts, already in the target's markup.
  , dFirstFact :: Maybe Text
    -- ^ The balance as one raw line, for previews and PagerDuty's summary.
  , dTenant    :: Text
  , dTimestamp :: Text
  }

describe :: Markup -> Value -> Text -> Description
describe m env ev =
  Description
    { dEmoji = emoji
    , dLabel = label
    , dSubject = subject
    , dLines = factsIn m
    , dFirstFact = firstFact
    , dTenant = str "tenant_id"
    , dTimestamp = str "timestamp"
    }
  where
    field k = lookupKey k env
    str k = case field k of
      String t -> t
      _        -> ""
    details = field "details"
    detail k = lookupKey (Key.fromText k) details
    subject = fromMaybe (if T.null (str "bucket_id") then "a bucket" else "bucket " <> str "bucket_id")
                (bucketTitle (field "bucket_metadata"))
    -- The bucket @details.to_bucket_id@ names, by the title core put in
    -- @to_bucket_metadata@ when it has one.
    toTitle = bucketTitle (field "to_bucket_metadata")
    dimension = case detail "dimension" of
      String d -> Just d
      _        -> Nothing
    amountText = maybe "balance unknown" (\a -> fmtNum a <> " left") (num (detail "amount"))
    fractionText = maybe "" (\f -> " (" <> fmtNum f <> "% of max)") (num (detail "fraction"))
    -- The PagerDuty summary's and Slack preview's fact: the balance, else
    -- a fact an event names on purpose, else its first fact line.
    firstFact = case dimension of
      Just d  -> Just (d <> " " <> amountText <> fractionText)
      Nothing
        | ev == "bucket.depletion_projected" -> listToMaybe (runsOut plainMarkup (detail "short"))
        | ev == "bucket.transfer_shortfall" -> ("for bucket " <>) . otherBucket plainMarkup toTitle <$> textAt details "to_bucket_id"
        -- In a user walkthrough, six top-ups out of one pool all previewed as
        -- "Prepaid pages — moved …"; the destination tells them apart.
        | ev == "bucket.transferred" ->
            (\f -> f <> maybe "" (\t -> ", to bucket " <> otherBucket plainMarkup toTitle t) (textAt details "to_bucket_id"))
              <$> listToMaybe (factsIn plainMarkup)
        -- In a user walkthrough, the warning's first fact was its reset time, so
        -- PagerDuty's summary said what would happen and not how much.
        -- The amount comes first: the projected loss, else what the
        -- balance would lose; the reset time stays in the facts.
        | ev == "bucket.unspent_expiring" ->
            listToMaybe
              ( projectedLoss plainMarkup (detail "projected")
                  <> nested plainMarkup "would discard" " if nothing were spent" (detail "expiring")
                  <> factsIn plainMarkup
              )
        | otherwise -> listToMaybe (factsIn plainMarkup)
    (emoji, label)
      | ev == "bid.won", textAt details "outcome" == Just "partial" = ("🏆", "A bid was partly filled")
      | otherwise = eventTitle ev
    factsIn mk = eventFacts mk toTitle (textAt env "bucket_id", bucketTitle (field "bucket_metadata")) ev details

-- | The facts of an event, one line each, in the target's markup: the
-- amounts it moved, held or asked for, per dimension, and what else names
-- it (a hold, a bid, the other bucket, a reason). Every key is optional:
-- a key missing, or of another type than documented, leaves its line out,
-- so an event core changes loses a line rather than the message. An event
-- this module does not know has no facts (its title is its name).
eventFacts :: Markup -> Maybe Text -> (Maybe Text, Maybe Text) -> Text -> Value -> [Text]
eventFacts m toTitle (selfId, selfTitle) ev d = case ev of
  "bucket.balance_recovered"   -> balanceLine <> previous
  "bucket.unspent_expiring"    ->
    [ "resets at " <> mText m (timeText t) | Just t <- [txt "reset_at"] ]
      <> projectedLoss m (detail "projected")
      <> nested m "would discard" " if nothing were spent" (detail "expiring")
  "bucket.replenish_discarded" -> nested m "discarded" "" (detail "discarded")
  "bucket.depletion_projected" ->
    [ "next refill at " <> mText m (timeText t) | Just t <- [txt "next_refill_at"] ]
      <> runsOut m (detail "short")
  "bucket.consume_shortfall"   -> flat m "short by" (detail "shortfall")
  "bucket.reserve_shortfall"   -> flat m "short by" (detail "shortfall")
  "bucket.claim_shortfall"     -> claimLine <> flat m "short by" (detail "shortfall") <> worth
  "bucket.transfer_shortfall"  -> flat m "short by" (detail "shortfall") <> bucketLine "for bucket " "to_bucket_id"
  -- Usage and lifecycle.
  "bucket.created"             ->
    flat m "starts with" (currents (detail "cbrResources"))
      <> bucketLine "under bucket " "cbrParentId"
      <> [ "expires at " <> mText m (timeText t) | Just t <- [txt "cbrExpiresAt"] ]
  "bucket.consumed"            ->
    withLeft "consumed" (firstOf ["coConsumed", "amounts"]) (detail "coRemaining")
      <> flat m "into overage by" (firstOf ["coOverage", "overage"])
      <> asClass (txt "class" <|> textAt (detail "coProtection") "cpClass")
      <> [ "served from the queue" | txt "source" == Just "async" ]
  "bucket.transferred"         ->
    withLeft "moved" (firstOf ["toMoved", "amounts"]) (detail "toSourceRemaining")
      <> bucketLine "to bucket " "to_bucket_id"
      <> transferSource
      <> asClass (txt "class")
  "bucket.split"               ->
    [ "child bucket " <> mCode m t | Just t <- [txt "srChildId" <|> txt "child_id"] ]
      <> flat m "gave" (detail "allocation")
      <> flatAfter m " left" (currents (detail "srParentRemaining"))
      <> [ "awarded to bid " <> mCode m t | Just t <- [txt "bid_id"] ]
  "bucket.reclaimed"           ->
    flat m "returned" (firstOf ["rrReclaimed", "returned"])
      <> bucketLine "to its parent, bucket " "rrParentId"
      <> [ "with " <> countOf n "descendant" "descendants" | Just n <- [number "rrDescendantsReclaimed"], n > 0 ]
  "bucket.deleted"             ->
    [ countOf n "bucket" "buckets" <> " marked deleted" | Just n <- [number "bdsSubtreeSize"] ]
      <> flat m "rolled up to an ancestor:" (detail "bdsReclaimed")
      <> flatAfter m " dropped (no ancestor to take it)" (detail "bdsDropped")
      <> [ countOf n "API key" "API keys" <> " revoked" | Just n <- [number "bdsApiKeysRevoked"], n > 0 ]
      <> [ countOf n "hold" "holds" <> " voided" | Just n <- [number "bdsReservationsVoided"], n > 0 ]
  "bucket.decommissioned"      -> [ countOf n "bucket" "buckets" <> " removed" | Just n <- [number "subtree_size"] ]
  "bucket.archived"            -> case amountsOf (detail "remainder") of
    [] | Object _ <- detail "remainder" -> ["nothing was left unspent"]
    _ -> flatAfter m " left unspent, now discarded" (detail "remainder")
  "bucket.frozen"              ->
    [ "was " <> mText m t | Just t <- [txt "previous_status"] ]
      <> [ "with its " <> countOf n "descendant" "descendants" | Just n <- [number "descendants"], n > 0 ]
      <> because
  "bucket.unfrozen"            ->
    [ "now " <> mText m t <> (if t == "Depleted" then " (nothing left in a locking dimension)" else "") | Just t <- [txt "status"] ]
      <> because
  "bucket.replenished"         ->
    withNow "added" (firstOf ["amounts", "repAdded"]) (detail "balance")
      <> [ w | Just w <- [replenishSource] ]
      <> nested m "discarded" "" (firstOf ["discarded", "repDiscarded"])
      <> [ "next refill at " <> mText m (timeText t) | Just t <- [txt "next_refill_at"] ]
  "bucket.poll_failed"         ->
    [ countOf n "failure" "failures" <> " in a row" | Just n <- [number "failures"] ]
      <> [ "last: " <> mText m t | Just t <- [txt "detail" <|> txt "outcome"] ]
      <> [ "polling " <> mCode m t | Just t <- [txt "pollHost"] ]
  -- Holds and waiting work.
  "bucket.reserved"            ->
    let rv = detail "rsReservation"
     in flat m "holding" (orElse (lookupKey "rvAmounts" rv) (detail "amounts"))
          <> [ "hold " <> mCode m t | Just t <- [textAt rv "rvId" <|> txt "reservation_id"] ]
          <> [ "expires at " <> mText m (timeText t) | Just t <- [textAt rv "rvExpiresAt" <|> txt "reservation_expires_at"] ]
          <> [ "taken from the queue" | txt "source" == Just "async" ]
  "bucket.reservation_grown"   ->
    flat m "grown by" (detail "amounts")
      <> [ "now holding " <> a | Just a <- [inline m (detail "held_amounts")] ]
      <> holdLine
      <> asClass (txt "class")
  "bucket.reservation_committed" ->
    withOf "spent" (detail "amounts") (detail "held_amounts")
      <> flat m "into overage by" (detail "overage")
      <> flat m "past the line by" (detail "overrun")
      <> bucketLine "moved to bucket " "transferred_to"
      <> holdLine
      <> asClass (txt "class")
  "bucket.overrun"             ->
    flat m "past the line by" (detail "overrun")
      <> withOf "charged" (detail "amounts") (detail "held_amounts")
      <> holdLine
      <> asClass (txt "class")
  "bucket.reservation_cancelled" -> flat m "released" (detail "amounts") <> holdLine <> asClass (txt "class")
  "bucket.reservation_released"  ->
    flat m "released" (detail "amounts")
      <> [ "outcome: " <> mText m t | Just t <- [txt "outcome"] ]
      <> holdLine
  "bucket.reservation_expired" -> flat m "released" (detail "amounts") <> holdLine
  "bucket.resources_available" -> flat m "available now:" (detail "amounts") <> bucketLine "for a transfer to bucket " "to_bucket_id"
  "bucket.consume_expired"     -> flat m "asked" (detail "requested") <> expiry
  "bucket.reserve_expired"     -> flat m "asked" (detail "requested") <> expiry
  "bucket.transfer_expired"    -> flat m "asked" (detail "requested") <> bucketLine "to bucket " "to_bucket_id" <> expiry
  -- Auctions.
  "auction.round_cleared"      -> roundLines
  "bid.placed"                 ->
    bidLine
      <> [ "smallest fill " <> unitsWord n | Just n <- [number "min_units"] ]
      <> [ "standing until " <> mText m (timeText t) | Just t <- [txt "expires_at"] ]
      <> byBidder
  "bid.changed"                -> map ("now " <>) bidLine <> byBidder
  "bid.cancelled"              -> bidLine <> [ cancelWords r | Just r <- [txt "reason"] ] <> byBidder
  "bid.expired"                -> bidLine <> byBidder
  "bid.won"                    ->
    [ (if forBucket then "won the bucket for " <> price p else "won " <> unitsWord u <> " at " <> price p <> " a unit")
        <> maybe "" (\b -> if b /= p then " (bid " <> price b <> ")" else "") (number "price")
    | Just u <- [number "units_awarded"], Just p <- [number "price_paid"] ]
      <> bucketLine "award bucket " "award_bucket_id"
      <> [ unitsWord r <> " still wanted" | txt "outcome" == Just "partial", Just r <- [number "remaining"], r > 0 ]
      <> byBidder
  "bid.outbid"                 ->
    [ "bid " <> price p <> perUnit <> maybe "" (\c -> ", clearing price " <> price c) (number "clearing_price")
    | Just p <- [number "price"] ]
      <> [ outbidWords o | Just o <- [txt "outcome"] ]
      <> [ "the auction closed, and the bid ended with it" | detail "closed" == Bool True ]
      <> byBidder
  "claim.expired"              -> claimLine <> gaveUp <> worth
  _ | ev `elem` balanceEvents  -> balanceLine
    | "claim." `T.isPrefixOf` ev -> claimLine <> worth
    | otherwise                -> []
  where
    detail k = lookupKey (Key.fromText k) d
    txt = textAt d
    number k = num (detail k)
    firstOf ks = fromMaybe Null (listToMaybe [ v | k <- ks, let v = detail k, v /= Null ])
    orElse Null b = b
    orElse a _    = a
    balanceLine = case txt "dimension" of
      Nothing -> []
      Just dim -> [mCode m dim <> ": " <> amountText <> fractionText]
    amountText = maybe "balance unknown" (\a -> fmtNum a <> " left") (number "amount")
    fractionText = maybe "" (\f -> " (" <> fmtNum f <> "% of max)") (number "fraction")
    previous = [ "was " <> mText m l | Just l <- [txt "previous_level"] ]
    -- Another bucket the event names, by id; the destination
    -- (@to_bucket_id@) by its title when the envelope carries one.
    bucketLine lead k
      | k == "to_bucket_id" = [ lead <> otherBucket m toTitle t | Just t <- [txt k] ]
      | otherwise = [ lead <> mCode m t | Just t <- [txt k] ]
    holdLine = [ "hold " <> mCode m t | Just t <- [txt "reservation_id"] ]
    asClass c = [ "as class " <> mCode m t | Just t <- [c] ]
    because = [ "reason: " <> mText m t | Just t <- [txt "reason"] ]
    -- A claim's value (@clrValue@), per utility kind, when it carried one.
    worth = flat m "worth" (detail "value")
    -- Why a queued claim gave up (found in a user
    -- walkthrough): a claim that could never have been granted says which target
    -- asked more than its bucket can ever pay (@never_fits@); any other
    -- says its reason in words.
    gaveUp = case detail "never_fits" of
      Array xs | not (null xs) ->
        [ "could never be granted: asked " <> fmtNum r <> " " <> mCode m dim <> " of " <> bucketNamed b
            <> ", which can never pay more than " <> fmtNum most <> " at once"
        | v <- toList xs
        , String b <- [lookupKey "bucket_id" v]
        , String dim <- [lookupKey "dimension" v]
        , Just r <- [num (lookupKey "requested" v)]
        , Just most <- [num (lookupKey "maximum" v)] ]
      _ -> case txt "reason" of
        Just "deadline elapsed"          -> ["its deadline passed"]
        Just "target bucket unavailable" -> ["a target bucket was archived or deleted"]
        Just "registering key inactive"  -> ["the API key that queued it is no longer active"]
        Just "dependency expired"        -> ["a claim it depended on expired"]
        Just "dependency cancelled"      -> ["a claim it depended on was cancelled"]
        Just "dependency missing"        -> ["a claim it depended on is gone"]
        Just t                           -> ["reason: " <> mText m t]
        Nothing                          -> []
    -- The event's own bucket by its title, another by its id.
    bucketNamed b
      | Just b == selfId = maybe ("bucket " <> mCode m b) (\t -> "\x201C" <> mText m t <> "\x201D") selfTitle
      | otherwise = "bucket " <> mCode m b
    -- The title the claim's request gave itself in its metadata, when it
    -- gave one: two claims on one bucket are told apart
    -- by it.
    claimLine = [ "claim \x201C" <> mText m t <> "\x201D" | Just t <- [claimTitle (detail "metadata")] ]
    transferSource = case txt "source" of
      Just "topup" -> ["by an automatic top-up"]
      Just "async" -> ["by a queued transfer"]
      _            -> []
    replenishSource = case txt "source" of
      Just "periodic" -> Just "by the schedule"
      Just "poll"     -> Just "by a poll of its source"
      Just t          -> Just ("by " <> mText m t)
      Nothing         -> Nothing
    -- "consumed 120.5 `tokens`, 179.5 left": per dimension of the first
    -- map, with the second map's figure for it when it has one.
    withLeft = pairWith (\r -> ", " <> fmtNum r <> " left")
    withNow = pairWith (\r -> ", now " <> fmtNum r)
    withOf = pairWith (\r -> " of " <> fmtNum r <> " held")
    pairWith after lead xs other =
      [ lead <> " " <> fmtNum n <> " " <> mCode m dim <> maybe "" after (num (lookupKey (Key.fromText dim) other))
      | (dim, n) <- amountsOf xs ]
    expiry = case txt "reason" of
      Just "deadline"         -> ["its deadline passed"]
      Just "bucket_gone"      -> ["its bucket was archived or deleted"]
      Just "source_gone"      -> ["its source bucket was archived or deleted"]
      Just "destination_gone" -> ["its destination bucket was archived or deleted"]
      Just "key_inactive"     -> ["the API key that queued it is no longer active"]
      Just t                  -> ["reason: " <> mText m t]
      Nothing                 -> []
    -- A price with the auction's @price_unit@, which every @bid.*@ event
    -- and @auction.round_cleared@ carry (a bare number when an event has
    -- none, as one written before the unit was added does not).
    price = roundPrice
    -- A bucket auction's bid is for the whole bucket (@units@ is 1), so
    -- its price is not "a unit".
    forBucket = txt "auction_kind" == Just "bucket"
    perUnit = if forBucket then " for the bucket" else " a unit"
    unitsWord n = fmtNum n <> (if n == 1 then " unit" else " units")
    bidLine
      | forBucket = [ price p <> " for the bucket" | Just p <- [number "price"] ]
      | otherwise =
          [ unitsWord u <> " at " <> price p <> " a unit"
              <> maybe "" (\r -> if r < u then ", " <> fmtNum r <> " still wanted" else "") (number "remaining")
          | Just u <- [number "units"], Just p <- [number "price"] ]
    byBidder = [ "by key " <> mCode m (T.take 8 t) | Just t <- [txt "bidder"] ]
    cancelWords = \case
      "cancelled_by_bidder" -> "cancelled by the bidder"
      "cancelled_by_owner"  -> "cancelled by the auction's owner"
      "auction_removed"     -> "the auction was removed"
      "bucket_unavailable"  -> "the auctioned bucket is gone"
      "auction_closed"      -> "the auction closed"
      "escrow_released"     -> "the hold paying for it ended"
      "payer_unavailable"   -> "its payer bucket is gone"
      r                     -> "reason: " <> mText m r
    outbidWords = \case
      "outbid"            -> "outbid: higher bids took the lot"
      "below_reserve"     -> "below the reserve price"
      "min_fill_unmet"    -> "its smallest fill could not be met"
      "bucket_limit"      -> "its award bucket could not be created (bucket limit)"
      "payer_unavailable" -> "its payer bucket is frozen; it stands for the next round"
      o                   -> "outcome: " <> mText m o
    roundPrice n = fmtNum n <> maybe "" (\u -> " " <> mCode m u) (txt "price_unit")
    bidCount = [ countOf n "bid" "bids" | Just n <- [number "bid_count"] ]
    roundLines
      | txt "kind" == Just "bucket" =
          ( case (number "lot", number "allocated") of
              (Just l, _) | l <= 0 -> ["the bucket was frozen at the close, so it was not sold"]
              (_, Just a) | a <= 0 -> ["not sold"]
              _ -> [ "sold" <> maybe "" (\c -> " for " <> roundPrice c) (number "clearing_price") ]
          )
            <> bucketLine "to bid " "winning_bid_id"
            <> bidCount
      | otherwise =
          [ maybe "round" (\s -> "round " <> fmtNum s) (number "seq") <> ": "
              <> (if a <= 0 then "nothing awarded of " <> unitsWord l else fmtNum a <> " of " <> unitsWord l <> " awarded")
          | Just l <- [number "lot"], Just a <- [number "allocated"] ]
            <> [ "clearing price " <> roundPrice c <> " a unit" | Just c <- [number "clearing_price"] ]
            <> [ "proceeds " <> roundPrice p | Just p <- [number "proceeds"], p > 0 ]
            <> bidCount

-- | A string field of an object, when it is a non-empty string.
textAt :: Value -> Key.Key -> Maybe Text
textAt v k = case lookupKey k v of
  String t | not (T.null t) -> Just t
  _                         -> Nothing

-- | @{"<dimension>": n}@'s numeric pairs, in key order.
amountsOf :: Value -> [(Text, Scientific)]
amountsOf (Object dims) = [ (Key.toText dim, n) | (dim, Number n) <- KeyMap.toList dims ]
amountsOf _ = []

-- | A resources map (@{"<dimension>": {"raCurrent": n, ..}}@, a bucket's
-- resources as @cbrResources@ and @srParentRemaining@ carry them) as
-- @{"<dimension>": n}@.
currents :: Value -> Value
currents (Object dims) = Object (KeyMap.mapMaybe (\r -> case lookupKey "raCurrent" r of
                                                     Number n -> Just (Number n)
                                                     _        -> Nothing) dims)
currents _ = Null

-- | "120.5 `tokens`, 1 `requests`", when the map has a number.
inline :: Markup -> Value -> Maybe Text
inline m v = case amountsOf v of
  [] -> Nothing
  xs -> Just (T.intercalate ", " [ fmtNum n <> " " <> mCode m dim | (dim, n) <- xs ])

-- | "3 buckets", "1 bucket".
countOf :: Scientific -> Text -> Text -> Text
countOf n one many = fmtNum n <> " " <> (if n == 1 then one else many)

balanceEvents :: [Text]
balanceEvents =
  [ "bucket.low_balance", "bucket.critical_balance", "bucket.depleted", "bucket.overage"
  , "bucket.overflow", "bucket.overage_cleared" ]

-- | The emoji and the words a message leads with.
eventTitle :: Text -> (Text, Text)
eventTitle = \case
  "bucket.low_balance"         -> ("⚠️", "Low balance")
  "bucket.critical_balance"    -> ("🔴", "Critical balance")
  "bucket.depleted"            -> ("⛔", "Depleted")
  "bucket.overage"             -> ("💸", "In overage")
  "bucket.overflow"            -> ("⬆️", "Above its maximum")
  "bucket.overage_cleared"     -> ("✅", "Overage cleared")
  "bucket.balance_recovered"   -> ("✅", "Balance recovered")
  "bucket.unspent_expiring"    -> ("⏳", "Budget will be discarded at the next reset")
  "bucket.replenish_discarded" -> ("🗑️", "A refill discarded budget")
  "bucket.depletion_projected" -> ("📉", "Projected to run out before the next refill")
  "bucket.consume_shortfall"   -> ("🚫", "A request was refused for lack of budget")
  "bucket.reserve_shortfall"   -> ("🚫", "A reservation was refused for lack of budget")
  "bucket.claim_shortfall"     -> ("🚫", "A claim was refused for lack of budget")
  "bucket.transfer_shortfall"  -> ("🚫", "A transfer was refused for lack of budget at its source")
  "claim.granted"              -> ("✅", "A claim was granted")
  "claim.resources_available"  -> ("🔔", "A queued claim can proceed")
  "claim.expired"              -> ("⌛", "A queued claim gave up")
  "claim.cancelled"            -> ("🚫", "A queued claim was cancelled")
  "claim.reserved"             -> ("🔒", "A claim reservation was taken")
  "claim.reservation_available" -> ("🔔", "A queued claim reservation can proceed")
  "claim.reservation_expired"  -> ("⌛", "A queued claim reservation gave up")
  "claim.reservation_cancelled" -> ("🚫", "A queued claim reservation was cancelled")
  "bucket.created"             -> ("🆕", "A bucket was created")
  "bucket.consumed"            -> ("➖", "Budget was consumed")
  "bucket.transferred"         -> ("↔️", "Budget was moved to another bucket")
  "bucket.split"               -> ("✂️", "A child bucket was split off")
  "bucket.reclaimed"           -> ("↩️", "Reclaimed into its parent")
  "bucket.deleted"             -> ("🗑️", "Deletion requested")
  "bucket.decommissioned"      -> ("🧹", "Deletion finished")
  "bucket.archived"            -> ("📦", "Archived: its expiry passed")
  "bucket.frozen"              -> ("🧊", "Frozen")
  "bucket.unfrozen"            -> ("▶️", "Unfrozen")
  "bucket.replenished"         -> ("➕", "Refilled")
  "bucket.poll_failed"         -> ("📡", "Polling for its balance keeps failing")
  "bucket.reserved"            -> ("🔒", "A hold was taken")
  "bucket.reservation_grown"   -> ("🔒", "A hold was grown")
  "bucket.reservation_committed" -> ("✅", "A hold was committed")
  "bucket.overrun"             -> ("🏃", "A commit ran past the line")
  "bucket.reservation_cancelled" -> ("🔓", "A hold was cancelled")
  "bucket.reservation_released" -> ("🔓", "A hold was released")
  "bucket.reservation_expired" -> ("⌛", "A hold expired")
  "bucket.resources_available" -> ("🔔", "A queued request can proceed")
  "bucket.consume_expired"     -> ("⌛", "A queued consume gave up")
  "bucket.reserve_expired"     -> ("⌛", "A queued reservation gave up")
  "bucket.transfer_expired"    -> ("⌛", "A queued transfer gave up")
  "auction.round_cleared"      -> ("🔨", "An auction round cleared")
  "bid.placed"                 -> ("🙋", "A bid was placed")
  "bid.changed"                -> ("✏️", "A bid was changed")
  "bid.cancelled"              -> ("✖️", "A bid was cancelled")
  "bid.expired"                -> ("⌛", "A bid expired unfilled")
  "bid.won"                    -> ("🏆", "A bid won")
  "bid.outbid"                 -> ("🥈", "A bid received nothing")
  ev                           -> ("📣", ev)

headline :: Description -> Text
headline d = dEmoji d <> " " <> dLabel d

-- | @{"<cause>": {"<dimension>": n}}@, one line per pair: the amount,
-- then its dimension ("would discard 40 `tokens` (carryover)"), then the
-- third argument.
nested :: Markup -> Text -> Text -> Value -> [Text]
nested m label after (Object causes) =
  [ label <> " " <> fmtNum n <> " " <> mCode m (Key.toText dim) <> " (" <> mText m (Key.toText cause) <> ")" <> after
  | (cause, Object dims) <- KeyMap.toList causes
  , (dim, Number n) <- KeyMap.toList dims
  ]
nested _ _ _ _ = []

-- | The @projected@ of @bucket.unspent_expiring@
-- (@{"dimensions": {"<dimension>": {"forfeited": .., "share_of_dose": .., "warns": ..}}}@),
-- what the warning fired on: one line per dimension that warns, the
-- projected loss and its share of the dose. An entry that does not warn,
-- or has no number for @forfeited@, is skipped; no @share_of_dose@ (a zero
-- dose) leaves the share out.
projectedLoss :: Markup -> Value -> [Text]
projectedLoss m (Object p)
  | Just (Object dims) <- KeyMap.lookup "dimensions" p =
      [ "at the recent rate, about " <> fmtNum f <> " " <> mCode m (Key.toText dim) <> " would be discarded" <> share
      | (dim, Object d) <- KeyMap.toList dims
      , KeyMap.lookup "warns" d == Just (Bool True)
      , Just f <- [num =<< KeyMap.lookup "forfeited" d]
      , let share = maybe "" (\s -> " (" <> fmtNum (fromInteger (round (s * 100))) <> "% of the dose)")
                      (num =<< KeyMap.lookup "share_of_dose" d)
      ]
projectedLoss _ _ = []

-- | The @short@ of @bucket.depletion_projected@
-- (@{"<dimension>": {"empty_at": .., "seconds_before_refill": .., ..}}@):
-- one line per dimension, when it would run out and how long before the
-- refill. A dimension whose entry is not an object is skipped, and a
-- missing key leaves its part out.
runsOut :: Markup -> Value -> [Text]
runsOut m (Object dims) =
  [ mCode m (Key.toText dim) <> " runs out" <> emptyAt <> early
  | (dim, Object d) <- KeyMap.toList dims
  , let emptyAt = case KeyMap.lookup "empty_at" d of
          Just (String t) -> " at " <> mText m (timeText t)
          _               -> ""
        early = maybe "" (\n -> ", " <> fmtSeconds n <> " before the refill")
                  (num =<< KeyMap.lookup "seconds_before_refill" d)
  ]
runsOut _ _ = []

-- | A time an event carries, to the second: core writes some with
-- nanoseconds ("2026-12-06T03:09:46.709751930979Z"), which
-- no message needs. Text that is not an ISO 8601 time is kept as it is.
timeText :: Text -> Text
timeText t = case iso8601ParseM (T.unpack t) :: Maybe UTCTime of
  Just u -> T.pack (iso8601Show u { utctDayTime = fromInteger (floor (utctDayTime u)) })
  Nothing -> t

-- | The other bucket an event names: its title in quotes when the
-- envelope carries one, else its id.
otherBucket :: Markup -> Maybe Text -> Text -> Text
otherBucket m title bid = maybe (mCode m bid) (\t -> "\x201C" <> mText m t <> "\x201D") title

-- | @{"<dimension>": n}@, one line per dimension: the amount, then its
-- dimension ("worth 500 `credits`").
flat :: Markup -> Text -> Value -> [Text]
flat m label (Object dims) =
  [ label <> " " <> fmtNum n <> " " <> mCode m (Key.toText dim)
  | (dim, Number n) <- KeyMap.toList dims
  ]
flat _ _ _ = []

-- | @{"<dimension>": n}@, one line per dimension: the amount, its
-- dimension, then the words ("40 `tokens` left unspent").
flatAfter :: Markup -> Text -> Value -> [Text]
flatAfter m after v = [ fmtNum n <> " " <> mCode m dim <> after | (dim, n) <- amountsOf v ]

-- ─── Slack ───────────────────────────────────────────────────────────────────

-- | Slack's incoming-webhook body: @text@ is the fallback a notification
-- preview shows, the blocks are the message. @text@ is escaped too: Slack
-- formats it as well, so an unescaped @<!channel>@ there notifies.
slackMessage :: Maybe Text -> Description -> Value
slackMessage link d =
  object
    [ "text" .= escape (headline d <> ": " <> dSubject d <> maybe "" (" — " <>) (dFirstFact d))
    , "blocks" .=
        [ object
            [ "type" .= ("header" :: Text)
            , "text" .= object
                [ "type" .= ("plain_text" :: Text)
                , "text" .= T.take 150 (headline d)
                , "emoji" .= True
                ]
            ]
        , object
            [ "type" .= ("section" :: Text)
            , "text" .= mrkdwn (T.take 2900 (T.intercalate "\n" (("*" <> escape (T.take 200 (dSubject d)) <> "*") : dLines d)))
            ]
        , object
            [ "type" .= ("context" :: Text)
            , "elements" .=
                ( mrkdwn ("tenant `" <> escape (dTenant d) <> "` · " <> escape (timeText (dTimestamp d)))
                    : [ mrkdwn (slackLink url openLabel) | Just url <- [link] ] )
            ]
        ]
    ]

-- | A template's contents as a Slack message: @text@ (the notification's
-- preview line) is the summary, else the title, else the first line of the
-- text; a header for the title, a section for the text, a
-- section of fields, and a context block of links. Every string through
-- 'escape', so no template can write @<!channel>@ or a link of its own.
slackContents :: Contents -> Value
slackContents c =
  object
    [ "text" .= escapeCut escapeChar 3000 (previewLine c)
    , "blocks" .= catMaybes
        [ (\t -> object
              [ "type" .= ("header" :: Text)
              , "text" .= object
                  [ "type" .= ("plain_text" :: Text)
                  , "text" .= escapeCut escapeChar 150 t
                  , "emoji" .= True
                  ]
              ]) <$> cTitle c
        , (\t -> object ["type" .= ("section" :: Text), "text" .= mrkdwn (escapeCut escapeChar 3000 t)]) <$> cText c
        , if null (cFields c) then Nothing else Just $ object
            [ "type" .= ("section" :: Text)
            , "fields" .=
                [ mrkdwn ("*" <> escapeCut escapeChar 300 (fieldName f) <> "*\n" <> escapeCut escapeChar 1600 (fieldValue f))
                | f <- take 10 (cFields c) ]
            ]
        , if null (cLinks c) then Nothing else Just $ object
            [ "type" .= ("context" :: Text)
            , "elements" .= [ mrkdwn (slackLink (linkUrl l) (linkLabel l)) | l <- take 10 (cLinks c) ]
            ]
        ]
    ]

-- | @<url|label>@, the label escaped. The URL has passed the link filter
-- (no whitespace, @<@, @>@ or @|@), so it cannot close the link early.
slackLink :: Text -> Text -> Text
slackLink url label = "<" <> url <> "|" <> escapeCut escapeChar 300 label <> ">"

-- | What a notification preview shows: the summary, else the title, else
-- the text's first line.
previewLine :: Contents -> Text
previewLine c = fromMaybe "" (listToMaybe (catMaybes [cSummary c, cTitle c, T.takeWhile (/= '\n') <$> cText c]))

-- | Escapes with one character's escape, and cuts the result to @n@
-- characters (the last one then @…@) without splitting an escape.
escapeCut :: (Char -> Text) -> Int -> Text -> Text
escapeCut esc n t
  | T.length full <= n = full
  | otherwise = go 0 [] (T.unpack t)
  where
    full = T.concatMap esc t
    go used acc (ch : rest) =
      let e = esc ch
          l = T.length e
       in if used + l > n - 1 then done acc else go (used + l) (e : acc) rest
    go _ acc [] = done acc
    done acc = T.concat (reverse acc) <> "…"

mrkdwn :: Text -> Value
mrkdwn t = object ["type" .= ("mrkdwn" :: Text), "text" .= t]

-- | Slack's three control characters. A bucket title is the tenant's own
-- text; unescaped, @<!channel>@ in one would notify a whole channel.
escape :: Text -> Text
escape = T.concatMap escapeChar

escapeChar :: Char -> Text
escapeChar = \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  c   -> T.singleton c

-- ─── Discord ─────────────────────────────────────────────────────────────────

-- | One embed: the level as its title and colour, the bucket and the facts
-- as its description, the tenant in the footer, the event's time as the
-- embed's own timestamp.
discordMessage :: Maybe Text -> Description -> Value
discordMessage link d =
  discordBody $
    [ "title" .= T.take 256 (headline d)
    , "description" .= T.take 4000 (T.intercalate "\n"
        ( (("**" <> discordEscape (T.take 200 (dSubject d)) <> "**") : dLines d)
            <> [ discordLink url openLabel | Just url <- [link] ] ))
    , "color" .= discordColour (dLabel d)
    , "footer" .= object ["text" .= T.take 2048 ("buckette · tenant " <> dTenant d)]
    ]
    <> [ "timestamp" .= iso8601Show t | Just t <- [iso8601ParseM (T.unpack (dTimestamp d)) :: Maybe UTCTime] ]
    <> [ "url" .= url | Just url <- [link] ]

-- | A template's contents as one Discord embed: the title, the text as the
-- description with the links after it as @[label](url)@ (the first link is
-- also the embed's @url@), the fields inline. A summary is used only when
-- there is neither title nor text. Every string through 'discordEscape';
-- the colour, footer and timestamp are the notifier's, as in the built-in
-- message, and so is @allowed_mentions@ ('discordBody').
discordContents :: Contents -> Value -> Text -> Value
discordContents c env ev =
  discordBody $
    [ "title" .= escapeCut discordEscapeChar 256 t | Just t <- [cTitle c] ]
    <> [ "description" .= description | not (T.null description) ]
    <> [ "url" .= linkUrl l | Just l <- [listToMaybe (cLinks c)] ]
    <> [ "fields" .=
           [ object
               [ "name" .= escapeCut discordEscapeChar 256 (fieldName f)
               , "value" .= escapeCut discordEscapeChar 1024 (fieldValue f)
               , "inline" .= True
               ]
           | f <- take 25 (cFields c) ]
       | not (null (cFields c)) ]
    <> [ "color" .= discordColour (snd (eventTitle ev))
       , "footer" .= object ["text" .= T.take 2048 ("buckette · tenant " <> tenant)]
       ]
    <> [ "timestamp" .= iso8601Show ts | Just ts <- [iso8601ParseM (T.unpack timestamp) :: Maybe UTCTime] ]
  where
    str k = case lookupKey k env of
      String x -> x
      _        -> ""
    tenant = str "tenant_id"
    timestamp = str "timestamp"
    body = case (cTitle c, cText c) of
      (_, Just x)        -> Just x
      (Nothing, Nothing) -> cSummary c
      _                  -> Nothing
    -- Links claim their room first, so a long text cannot push them out.
    linkLines = fitting 4000 [ discordLink (linkUrl l) (linkLabel l) | l <- cLinks c ]
    linksLen = sum (map ((+ 1) . T.length) linkLines)
    textPart = maybe [] (\x -> [escapeCut discordEscapeChar (max 1 (4000 - linksLen)) x]) body
    description = T.intercalate "\n" (textPart <> linkLines)
    fitting :: Int -> [Text] -> [Text]
    fitting room = \case
      (l : ls) | T.length l + 1 <= room -> l : fitting (room - T.length l - 1) ls
      _ -> []

-- | A masked link. The label is escaped, and the URL's parentheses are
-- percent-encoded so that a @)@ in it cannot end the link early.
discordLink :: Text -> Text -> Text
discordLink url label =
  "[" <> escapeCut discordEscapeChar 300 label <> "](" <> T.replace "(" "%28" (T.replace ")" "%29" url) <> ")"

-- | A webhook body with one embed. @allowed_mentions@ empty: nothing in a
-- message may ping anyone, whatever a bucket title says (@\@everyone@,
-- @<\@id>@).
discordBody :: [(Key.Key, Value)] -> Value
discordBody embed =
  object
    [ "allowed_mentions" .= object ["parse" .= ([] :: [Text])]
    , "embeds" .= [object embed]
    ]

-- | The level as an embed colour.
discordColour :: Text -> Int
discordColour = \case
  "Low balance"       -> 0xF2C744
  "Critical balance"  -> 0xE01E5A
  "Depleted"          -> 0x8B0000
  "In overage"        -> 0x9B59B6
  "Above its maximum" -> 0x3498DB
  "Overage cleared"   -> 0x2EB67D
  "Balance recovered" -> 0x2EB67D
  _                   -> greyColour

greyColour :: Int
greyColour = 0x95A5A6

-- | Discord's markdown escapes any punctuation with a backslash; these are
-- the characters that format, link or mention.
discordEscape :: Text -> Text
discordEscape = T.concatMap discordEscapeChar

discordEscapeChar :: Char -> Text
discordEscapeChar c =
  if c `elem` ("\\*_~|<>`[]()#-@:" :: String) then T.pack ['\\', c] else T.singleton c

-- | An inline code span shows its content as it is; only a backquote could
-- end it early.
discordCode :: Text -> Text
discordCode t = "`" <> T.replace "`" "'" t <> "`"

-- ─── PagerDuty ───────────────────────────────────────────────────────────────

data PagerDutyAction = Trigger | Resolve

-- | What an event does to the bucket and dimension's incident. 'Nothing':
-- nothing (the event is not sent).
pagerDutyAction :: Value -> Text -> Maybe PagerDutyAction
pagerDutyAction env = \case
  "bucket.balance_recovered" -> Just Resolve
  "bucket.overage_cleared" -> case lookupKey "level" (lookupKey "details" env) of
    String "normal" -> Just Resolve
    String _        -> Nothing
    _               -> Just Resolve
  _ -> Just Trigger

-- | The spec's severities; an event chosen explicitly that is not a level
-- is @info@.
pagerDutySeverity :: Text -> Text
pagerDutySeverity = \case
  "bucket.low_balance"      -> "warning"
  "bucket.critical_balance" -> "error"
  "bucket.depleted"         -> "critical"
  "bucket.overage"          -> "error"
  "bucket.overflow"         -> "warning"
  _                         -> "info"

-- | An Events API v2 body, less @routing_key@. A trigger carries the whole
-- envelope as @custom_details@; a resolve needs only the key.
pagerDutyEvent :: PagerDutyAction -> Text -> Maybe Text -> Description -> Value -> Text -> Value
pagerDutyEvent Resolve key _ _ _ _ =
  object
    [ "event_action" .= ("resolve" :: Text)
    , "dedup_key" .= key
    ]
pagerDutyEvent Trigger key link d env ev =
  object $
    [ "event_action" .= ("trigger" :: Text)
    , "dedup_key" .= key
    , "client" .= ("buckette" :: Text)
    , "payload" .= object
        ( [ "summary" .= T.take 1024 (dSubject d <> ": " <> dLabel d <> maybe "" (" — " <>) (dFirstFact d))
          , "source" .= ("buckette tenant " <> dTenant d)
          , "severity" .= pagerDutySeverity ev
          , "class" .= ev
          , "custom_details" .= env
          ]
          <> [ "timestamp" .= iso8601Show t | Just t <- [iso8601ParseM (T.unpack (dTimestamp d)) :: Maybe UTCTime] ]
        )
    ]
    <> [ "links" .= [object ["href" .= url, "text" .= openLabel]] | Just url <- [link] ]

-- | A template's contents as an Events API v2 trigger: @payload.summary@ is
-- the summary, else the title, else the text's first line;
-- @custom_details@ holds the envelope as @event@, the text as @message@ and
-- the fields as an object; the links are the event's @links@. The dedup
-- key, severity, source, class and timestamp are the notifier's.
pagerDutyContents :: Text -> Contents -> Value -> Text -> Value
pagerDutyContents key c env ev =
  object $
    [ "event_action" .= ("trigger" :: Text)
    , "dedup_key" .= key
    , "client" .= ("buckette" :: Text)
    , "payload" .= object
        ( [ "summary" .= T.take 1024 (previewLine c)
          , "source" .= ("buckette tenant " <> str "tenant_id")
          , "severity" .= pagerDutySeverity ev
          , "class" .= ev
          , "custom_details" .= object
              ( [ "event" .= env ]
                <> [ "message" .= t | Just t <- [cText c] ]
                <> [ "fields" .= object [ Key.fromText (fieldName f) .= fieldValue f | f <- cFields c ] | not (null (cFields c)) ]
              )
          ]
          <> [ "timestamp" .= iso8601Show t | Just t <- [iso8601ParseM (T.unpack (str "timestamp")) :: Maybe UTCTime] ]
        )
    ]
    <> [ "links" .= [ object ["href" .= linkUrl l, "text" .= linkLabel l] | l <- cLinks c ] | not (null (cLinks c)) ]
  where
    str k = case lookupKey k env of
      String x -> x
      _        -> ""

-- ─── Numbers ─────────────────────────────────────────────────────────────────

num :: Value -> Maybe Scientific
num (Number n) = Just n
num _          = Nothing

-- | A whole number as one, anything else with at most two decimals, the
-- whole part grouped by thousands with a comma as the Console writes it
-- ("worth 2,500").
fmtNum :: Scientific -> Text
fmtNum n
  | isInteger n = groupThousands (tshow (truncate n :: Integer))
  | otherwise =
      let t = T.pack (formatScientific Fixed (Just 2) n)
          (whole, frac) = T.breakOn "." (T.dropWhileEnd (== '.') (T.dropWhileEnd (== '0') t))
      in groupThousands whole <> frac

-- | Digits (with a leading minus sign, if any) grouped by three from the
-- right: "-1234567" is "-1,234,567".
groupThousands :: Text -> Text
groupThousands t = case T.uncons t of
  Just ('-', ds) -> "-" <> grouped ds
  _              -> grouped t
  where
    grouped ds = T.intercalate "," (reverse (map T.reverse (T.chunksOf 3 (T.reverse ds))))

-- | A number of seconds as the two largest units it has ("1 h 30 min",
-- "2 d 4 h", "45 s"), rounded down to whole seconds.
fmtSeconds :: Scientific -> Text
fmtSeconds n
  | secs < 60    = tshow secs <> " s"
  | secs < 3600  = two (secs `div` 60) "min" (secs `mod` 60) "s"
  | secs < 86400 = two (secs `div` 3600) "h" ((secs `mod` 3600) `div` 60) "min"
  | otherwise    = two (secs `div` 86400) "d" ((secs `mod` 86400) `div` 3600) "h"
  where
    secs = max 0 (truncate n) :: Integer
    two a ua b ub = tshow a <> " " <> ua <> (if b == 0 then "" else " " <> tshow b <> " " <> ub)

tshow :: Show a => a -> Text
tshow = T.pack . show

plural :: Int -> Text -> Text -> Text
plural 1 one _ = one
plural _ _ many = many
