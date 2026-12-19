-- | The wire types of the forwarder routes (@\/admin\/channels\/:id\/forwarders@).
--
-- __A credential goes in and never comes out.__ The requests carry one
-- ('cfrqSecret', 'ufrqSecret'); no response type has a field that could
-- hold it, and 'frSecretHint' is what a reader is shown instead. Replacing
-- a credential is sending a new one, never reading the old one back.
module Notifier.Types.Forwarders
  ( CreateForwarderRequest (..)
  , UpdateForwarderRequest (..)
  , ForwarderResp (..)
  , TestForwarderResponse (..)
  , PreviewRequest (..)
  , PreviewResponse (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:), (.:?), (.=))
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)
import Notifier.Forward.Target (Target)
import Notifier.Types (ChannelId)

-- | @POST \/admin\/channels\/:id\/forwarders@. 'cfrqEvents' missing, @null@
-- or empty means the target's default set ('frEffectiveEvents' says which).
-- 'cfrqSecret' is the target's credential: for Slack, the incoming-webhook
-- URL, which must be @https:\/\/hooks.slack.com\/services\/...@; for
-- Discord, the webhook URL @https:\/\/discord.com\/api\/webhooks\/<id>\/<token>@;
-- for PagerDuty, the Events API v2 integration (routing) key.
data CreateForwarderRequest = CreateForwarderRequest
  { cfrqTarget :: Target
  , cfrqLabel  :: Text
  , cfrqEvents :: Maybe [Text]
  , cfrqSecret :: Text
  , cfrqTemplate :: Maybe Text
    -- ^ A Tramaj template; missing,
    -- @null@ or @""@: the built-in message. Checked before anything is
    -- stored: at most 16 KiB, it parses, and it gives valid contents on the
    -- sample of every effective event (the 400 names the sample).
  , cfrqMetadata :: Maybe Value
    -- ^ control-plane's: an object whose only accepted key is
    -- @buckette\/console-url@ (a string). Anything else is a 400.
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | @PATCH \/admin\/channels\/:id\/forwarders\/:fid@. A missing field is left
-- as it is. 'ufrqEnabled' @true@ also clears what disabled the forwarder;
-- @false@ drops its queued messages.
data UpdateForwarderRequest = UpdateForwarderRequest
  { ufrqLabel   :: Maybe Text
  , ufrqEvents  :: Maybe [Text]
  , ufrqEnabled :: Maybe Bool
  , ufrqSecret  :: Maybe Text
  , ufrqTemplate :: Maybe Text
    -- ^ Missing: as is. @""@: cleared, back to the built-in message.
    -- Anything else: checked as on create, and set. Setting or clearing
    -- resets 'frTemplateFailures' and 'frTemplateError'. A changed event
    -- list runs the check again on a template already set.
  , ufrqMetadata :: Maybe Value
    -- ^ Missing: as is; an object replaces the stored one (same rule as
    -- 'cfrqMetadata').
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data ForwarderResp = ForwarderResp
  { frId              :: UUID
  , frChannelId       :: ChannelId
  , frTarget          :: Target
  , frLabel           :: Text
  , frEvents          :: [Text]
    -- ^ As configured; empty means the default set.
  , frEffectiveEvents :: [Text]
    -- ^ What it sends.
  , frSecretHint      :: Text
  , frEnabled         :: Bool
  , frDisabledReason  :: Maybe Text
    -- ^ Set when the notifier disabled it (three refusals in a row).
  , frPausedUntil     :: Maybe UTCTime
    -- ^ The target asked for a pause (a 429); nothing is sent before then.
  , frQueued          :: Int
  , frCreatedAt       :: UTCTime
  , frLastOkAt        :: Maybe UTCTime
  , frLastErrorAt     :: Maybe UTCTime
  , frLastError       :: Maybe Text
  , frTemplate        :: Maybe Text
    -- ^ 'Nothing': the built-in message.
  , frTemplateSetAt   :: Maybe UTCTime
  , frTemplateFailures :: Int
    -- ^ Messages sent as the built-in one because the template failed,
    -- since 'frTemplateSetAt'.
  , frTemplateError   :: Maybe Text
    -- ^ The last failure, or the last dropped-link warning (sent anyway).
  , frTemplateErrorAt :: Maybe UTCTime
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | @POST \/admin\/channels\/:id\/forwarders\/:fid\/test@: a sample message
-- sent now, outside the outbox, and what the target answered. 'tfrStatus'
-- is 'Nothing' when no HTTP answer came back (timeout, refused connection);
-- 'tfrDetail' is then a fixed description, and otherwise the start of the
-- target's own answer (Slack's @no_service@, say).
data TestForwarderResponse = TestForwarderResponse
  { tfrOk     :: Bool
  , tfrStatus :: Maybe Int
  , tfrDetail :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | @POST \/admin\/forwarders\/preview@: a template evaluated on the
-- sample of one event, laid out for a target, and nothing stored or sent.
-- 'prTemplate' missing, @null@ or @""@ previews the built-in message.
data PreviewRequest = PreviewRequest
  { prTarget     :: Target
  , prTemplate   :: Maybe Text
  , prEvent      :: Text
  , prConsoleUrl :: Maybe Text
  , prLabel      :: Maybe Text
  }
  deriving stock (Show, Eq)

instance FromJSON PreviewRequest where
  parseJSON = withObject "PreviewRequest" $ \o ->
    PreviewRequest
      <$> o .: "target"
      <*> o .:? "template"
      <*> o .: "event"
      <*> o .:? "consoleUrl"
      <*> o .:? "label"

instance ToJSON PreviewRequest where
  toJSON r =
    object
      [ "target" .= prTarget r
      , "template" .= prTemplate r
      , "event" .= prEvent r
      , "consoleUrl" .= prConsoleUrl r
      , "label" .= prLabel r
      ]

-- | 'pvOk' is @false@ when the template failed: 'pvError' says why and
-- 'pvBody' is then the built-in message, which is what would be sent.
-- 'pvContents' is the decoded contents (@{contents, dropped}@), @null@ with
-- no template or on a failure. 'pvBody' is @null@ only when the target
-- would send nothing for this event (a PagerDuty @overage_cleared@ that is
-- not back to normal). A PagerDuty body carries @"<routing key>"@ where
-- the credential goes.
data PreviewResponse = PreviewResponse
  { pvOk       :: Bool
  , pvContents :: Maybe Value
  , pvBody     :: Maybe Value
  , pvError    :: Maybe Text
  , pvThrottle :: Maybe Text
    -- ^ For an event the throttle covers ("Notifier.Forward.Throttle"),
    -- what it does, in a sentence; 'pvBody' is then the message as a
    -- repeat posted after some were held back carries it.
  }
  deriving stock (Show, Eq)

instance ToJSON PreviewResponse where
  toJSON r =
    object
      [ "ok" .= pvOk r
      , "contents" .= pvContents r
      , "body" .= pvBody r
      , "error" .= pvError r
      , "throttle" .= pvThrottle r
      ]

instance FromJSON PreviewResponse where
  parseJSON = withObject "PreviewResponse" $ \o ->
    PreviewResponse <$> o .: "ok" <*> o .:? "contents" <*> o .:? "body" <*> o .:? "error" <*> o .:? "throttle"
