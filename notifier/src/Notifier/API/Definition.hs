{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
module Notifier.API.Definition
  ( NotifierAPI
  , HealthAPI
  , CreateChannelAPI
  , DeliverAPI
  , PollAPI
  , SseAPI
  , ListChannelsAPI
  , DeleteChannelAPI
  , PgTableUsageAPI
  , ForwardersAPI
  , ForwarderPreviewAPI
  , ChannelIdCapture
  , ForwarderIdCapture
  , RawJSON
  ) where

import Data.Aeson (Value)
import Data.ByteString.Lazy qualified as BSL
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Network.HTTP.Media ((//), (/:))
import Data.UUID (UUID)
import Notifier.Types (ChannelDiagResp, ChannelId, CreateChannelRequest, CreateChannelResponse, PgTableUsageDetails, PollResponse)
import Notifier.Types.Forwarders (CreateForwarderRequest, ForwarderResp, PreviewRequest, PreviewResponse, TestForwarderResponse, UpdateForwarderRequest)
import Servant

-- | The @:channelId@ path segment, on every route that takes one.
--
-- 'Lenient' on purpose: a segment that is not a UUID reaches the handler as
-- a 'Left' instead of servant's default 400, so the handler can answer it
-- exactly as it answers a well-formed id no channel has -- 404, same body
-- (see 'Notifier.API.Handlers.requireChannelId'). A channel id is the only
-- thing a delivery is authorized by, so "that is not even the right shape"
-- and "no such channel" are deliberately one answer. Use this synonym for
-- any new channel route rather than a bare 'Capture', which would bring the
-- 400 back for that route alone.
type ChannelIdCapture = Capture' '[Lenient] "channelId" ChannelId

-- | @GET \/health@ -- liveness, including a DB round trip (channel state
-- lives in Postgres now, see 'Notifier.DB.Schema').
type HealthAPI = "health" :> Get '[JSON] NoContent

-- | @POST \/channels@ -- registers a channel, returns its id and the
-- bearer token required to poll it. Gated on 'Notifier.App.envAdminSecret'
-- when configured; unauthenticated in local dev when it isn't. Phase 3
-- (control-plane's Acquire) is the only intended caller once it exists.
-- The request body's 'Notifier.Types.ccrqMetadata' is stored opaquely and
-- echoed back on every 'PollResponse' for this channel.
type CreateChannelAPI =
  "channels"
    :> Header "X-Notifier-Admin-Secret" Text
    :> ReqBody '[JSON] CreateChannelRequest
    :> Post '[JSON] CreateChannelResponse

-- | @POST \/ch\/:channelId@ -- the delivery path budgetz-core's webhook\/
-- callback sender POSTs to. Authorized by the channel id being unguessable
-- and, on a channel that has a signing secret, by the body's signature
-- (below). Response is
-- 'Value', not 'NoContent': a @'Notifier.Types.KindBudgetz'@ channel
-- intercepts a Mode B verification challenge and answers it synchronously
-- with @{"challenge":"<token>"}@ instead of queueing it -- see "Channel
-- kind" in the spec. Every other delivery still gets an empty @{}@ ack.
-- The @X-Buckette-Event@ header is one of the two signals (with the body's
-- @event@ field) the notifier uses to recognize a challenge, mirroring
-- exactly what buckette-core's own webhook challenge sends.
--
-- The pre-rename names (@X-Budgetz-Event@, @X-Budgetz-Signature@) were read
-- as a fallback until 2026-11-10 and are not read since: core stopped sending them the same day. A delivery to a signed
-- channel that carries only @X-Budgetz-Signature@ is refused with the 401
-- that names the missing @X-Buckette-Signature@.
--
-- __Signed channels__. A channel created with a
-- secret refuses, with a 401, a delivery whose @X-Buckette-Signature@ is
-- missing or is not the HMAC-SHA256 of the raw body under that secret. The HMAC is over the
-- bytes as sent, so the body arrives as 'RawJSON' (the bytes, not a parsed
-- 'Value') and the handler parses it itself. A verification challenge is
-- answered without a signature, because core sends it unsigned: see
-- 'Notifier.API.Handlers.deliverHandler'.
type DeliverAPI =
  "ch"
    :> ChannelIdCapture
    :> Header "X-Buckette-Event" Text
    :> Header "X-Buckette-Signature" Text
    :> ReqBody '[RawJSON] BSL.ByteString
    :> Post '[JSON] Value

-- | A JSON request body handed to the handler as the bytes that arrived,
-- unparsed: a signature is computed over those bytes, and re-encoding a
-- parsed 'Value' would not reproduce them. Same media types as servant's
-- 'JSON', so a caller sees no difference in what it may send; a body that
-- is not JSON is refused by the handler with the same 400 servant gave.
data RawJSON

instance Accept RawJSON where
  contentTypes _ =
    "application" // "json" /: ("charset", "utf-8")
      :| ["application" // "json"]

instance MimeUnrender RawJSON BSL.ByteString where
  mimeUnrender _ = Right

-- | @GET \/ch\/:channelId\/poll@ -- long-poll drain, token-gated via
-- @Authorization: Bearer <token>@. 'PollResponse'\'s @prEvent@ is
-- 'Nothing' when the wait budget is exhausted with nothing queued -- not
-- an error, mirrors budgetz-core's poll-timeout shape.
type PollAPI =
  "ch"
    :> ChannelIdCapture
    :> "poll"
    :> Header "Authorization" Text
    :> QueryParam "maxWaitSecs" Int
    :> Get '[JSON] PollResponse

-- | @GET \/ch\/:channelId\/sse@ -- same queue 'PollAPI' drains, streamed as
-- @text\/event-stream@ instead of polled: one connection held open, one
-- @data:@ frame per dequeued event, until the client disconnects. Same
-- @Authorization: Bearer <token>@ gate as 'PollAPI' -- there is no separate
-- SSE token -- and the same queue, so an SSE listener and a poller on the
-- same channel race for events exactly like two pollers would. Unlike the
-- poll, a stream deletes an event only once it has seen it delivered
-- ('Notifier.DB.Queries.claimEvents', 'Notifier.API.Handlers.sseLoop'). 'Raw' rather than a typed 'Get'
-- because servant here has no built-in SSE content type; the handler needs
-- direct access to the underlying 'Network.Wai.Request'\/'responseStream'.
type SseAPI =
  "ch"
    :> ChannelIdCapture
    :> "sse"
    :> Raw

-- | @GET \/admin\/channels@ -- the (ep) staleness diagnostic, oldest-used
-- first. Same 'Notifier.App.envAdminSecret' gate as 'CreateChannelAPI';
-- control-plane's admin panel is the intended (and, for now, only)
-- caller, mirroring how its own "Check" action already reaches into this
-- service rather than a synced copy living in control-plane's database.
type ListChannelsAPI =
  "admin"
    :> "channels"
    :> Header "X-Notifier-Admin-Secret" Text
    :> Get '[JSON] [ChannelDiagResp]

-- | @DELETE \/admin\/channels\/:channelId@ -- the manual, push-shaped half
-- of "releasing a channel": an admin deleting one channel on demand,
-- rather than any sweep-shaped alternative, which was left unpicked. Same
-- 'Notifier.App.envAdminSecret' gate as 'CreateChannelAPI'\/'ListChannelsAPI'.
-- Deleting the row cascades to its queued 'Notifier.DB.Schema.ChannelEventRow's
-- via the @ON DELETE CASCADE@ on @channel_events.channel_id@ -- no
-- application-side cleanup needed for the queue.
type DeleteChannelAPI =
  "admin"
    :> "channels"
    :> ChannelIdCapture
    :> Header "X-Notifier-Admin-Secret" Text
    :> Delete '[JSON] NoContent

-- | @GET \/admin\/diagnostics\/pg-table-usage@ -- what the notifier's own
-- database is carrying, per table, as Postgres accounts for it. The same
-- report budgetz-core serves as @GET \/diagnostics\/pg-table-usage@ and
-- control-plane as @GET \/admin\/diagnostics\/pg-table-usage@, about this
-- service's database.
--
-- The body is the bare @ptud*@ document, with no @dr*@ envelope around it:
-- control-plane's proxy is the intended caller and builds the envelope
-- itself (status, one-line summary, checked-at) from the document, with the
-- code it already has for its own database. Keeping the envelope out of
-- here keeps the summary sentence and its byte formatting in one service
-- fewer.
--
-- Gated on 'Notifier.App.envAdminSecret' like the other @admin\/...@
-- routes, with one difference: __it is refused when no secret is
-- configured__, where they let everything through. See
-- 'Notifier.API.Handlers.pgTableUsageHandler'.
type PgTableUsageAPI =
  "admin"
    :> "diagnostics"
    :> "pg-table-usage"
    :> Header "X-Notifier-Admin-Secret" Text
    :> Get '[JSON] PgTableUsageDetails

-- | The @:forwarderId@ segment: 'Lenient' for the reason
-- 'ChannelIdCapture' is, so a malformed id is the same 404 as an unknown one.
type ForwarderIdCapture = Capture' '[Lenient] "forwarderId" UUID

-- | @\/admin\/channels\/:channelId\/forwarders...@ -- forwarders on a channel:
--
-- > POST   /admin/channels/:id/forwarders            create
-- > GET    /admin/channels/:id/forwarders            list (no credentials)
-- > PATCH  /admin/channels/:id/forwarders/:fid       label, events, enabled, credential
-- > DELETE /admin/channels/:id/forwarders/:fid
-- > POST   /admin/channels/:id/forwarders/:fid/test  send a sample now
--
-- __Only @X-Notifier-Admin-Secret@ authorizes them, never a channel token,
-- and they fail closed__: with no admin secret configured every call is
-- refused (see 'Notifier.API.Forwarders'). A channel token is held by a
-- browser and appears in an SSE URL; letting it add a forwarder would turn
-- a leaked read-only token into a standing copy of every future event. A
-- credential is accepted by @POST@ and @PATCH@ and returned by nothing.
type ForwardersAPI =
  "admin"
    :> "channels"
    :> ChannelIdCapture
    :> "forwarders"
    :> Header "X-Notifier-Admin-Secret" Text
    :> (    ReqBody '[JSON] CreateForwarderRequest :> Post '[JSON] ForwarderResp
       :<|> Get '[JSON] [ForwarderResp]
       :<|> ForwarderIdCapture :> ReqBody '[JSON] UpdateForwarderRequest :> Patch '[JSON] ForwarderResp
       :<|> ForwarderIdCapture :> Delete '[JSON] NoContent
       :<|> ForwarderIdCapture :> "test" :> Post '[JSON] TestForwarderResponse
       )

-- | @POST \/admin\/forwarders\/preview@: a forwarder template evaluated
-- on the sample of one event and laid out for a target, as the ingress
-- would, with nothing stored or sent.
-- Admin secret, failing closed like 'ForwardersAPI'; control-plane's
-- @POST \/tenants\/:id\/integrations\/preview@ is the intended caller.
type ForwarderPreviewAPI =
  "admin"
    :> "forwarders"
    :> "preview"
    :> Header "X-Notifier-Admin-Secret" Text
    :> ReqBody '[JSON] PreviewRequest
    :> Post '[JSON] PreviewResponse

type NotifierAPI =
  HealthAPI
    :<|> CreateChannelAPI
    :<|> DeliverAPI
    :<|> PollAPI
    :<|> SseAPI
    :<|> ListChannelsAPI
    :<|> DeleteChannelAPI
    :<|> PgTableUsageAPI
    :<|> ForwardersAPI
    :<|> ForwarderPreviewAPI
