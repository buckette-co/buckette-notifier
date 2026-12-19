-- | The forwarders' ingress: called by 'Notifier.API.Handlers.deliverHandler'
-- inside the transaction that queues a delivery, it renders the delivery
-- once per enabled forwarder of the channel that sends its event and
-- queues the result in the outbox. Rendering here, not at send time, means
-- a renderer bug shows on the first event, and the outbox holds the bytes
-- that will be sent.
--
-- A forwarder with a Tramaj template has it evaluated here, on the real
-- event, under the budget of "Notifier.Forward.Template" (50 ms, 16 KiB).
-- When it fails, the built-in message is queued instead and the failure is
-- recorded on the forwarder in the same transaction; it never counts
-- toward the target's failures. Editing a template does not change
-- messages already queued.
--
-- Repeated refusals for one bucket are throttled here, before rendering
-- ("Notifier.Forward.Throttle").
module Notifier.Forward.Ingress
  ( enqueueForwards
  ) where

import Control.Monad (forM_, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson (Value)
import Data.Time (getCurrentTime)
import Database.Persist.Sql (SqlPersistT)
import Notifier.DB.Forwarders (Forwarder (..))
import Notifier.DB.Forwarders qualified as Queries
import Notifier.Forward.Buckette (Rendered (..), eventName, sendsEvent, withHeldNote)
import Notifier.Forward.Throttle (Decision (..), decide, heldNote, throttleBucket, throttles)
import Notifier.Forward.Template (Outcome (..), consoleUrlOf, evaluationBudgetMicros, forwarderInfo, renderForwarder)
import Notifier.Types (ChannelId)

-- | The caller decides whether the channel forwards at all (it must be a
-- signed buckette channel whose signature was just checked); this only
-- looks at its forwarders.
--
-- A refusal to a Slack or Discord forwarder goes through the per-bucket
-- throttle first ("Notifier.Forward.Throttle"): held back, nothing is
-- rendered or queued and the event is only counted; posted, the message
-- carries the count of those held back before it ('withHeldNote').
enqueueForwards :: MonadIO m => ChannelId -> Value -> SqlPersistT m ()
enqueueForwards cid body = forM_ (eventName body) $ \ev -> do
  forwarders <- Queries.enabledForwardersOf cid
  forM_ forwarders $ \f ->
    when (sendsEvent (fTarget f) (fEvents f) ev) $ do
      now <- liftIO getCurrentTime
      decision <- case throttleBucket body of
        Just bucket | throttles (fTarget f) ev -> do
          state <- Queries.lockThrottle (fId f) bucket ev
          let (d, state') = decide now state
          Queries.saveThrottle (fId f) bucket ev state'
          pure d
        _ -> pure (Post Nothing)
      case decision of
        Hold -> pure ()
        Post held -> do
          let info = forwarderInfo (fTarget f) (fLabel f) (consoleUrlOf (fMetadata f))
              noted = maybe id (withHeldNote (fTarget f) . heldNote now) held
          outcome <- liftIO (renderForwarder evaluationBudgetMicros (fTarget f) info (fTemplate f) body)
          forM_ (oRendered outcome) $ \r ->
            Queries.enqueueOutbox (fId f) (rEvent r) (noted (rBody r)) (rDedupKey r)
          forM_ (oFailure outcome) $ \err ->
            Queries.recordTemplateFailure (fId f) now err
          forM_ (oWarning outcome) $ \warning ->
            Queries.recordTemplateWarning (fId f) now warning
