{-# LANGUAGE DataKinds #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Notifier.DB.Schema where

import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BSL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Database.Persist (PersistField (..), PersistValue (..))
import Database.Persist.Sql (PersistFieldSql (..), SqlType (..))
import Database.Persist.TH
import Web.PathPieces (PathPiece (..))

-- | aeson Value <-> PostgreSQL jsonb. The same instance budgetz-core's and
-- control-plane's own @DB.Schema@ each carry -- duplicated here rather
-- than shared, since the three services already don't share a persistent
-- model or a database.
instance PersistField Value where
  toPersistValue = PersistText . decodeUtf8Lenient . BSL.toStrict . Aeson.encode
  fromPersistValue (PersistText t) =
    maybe (Left "Notifier.DB.Schema: invalid JSON text") Right $
      Aeson.decodeStrict (encodeUtf8 t)
  fromPersistValue (PersistByteString bs) =
    maybe (Left "Notifier.DB.Schema: invalid JSON in jsonb column") Right $
      Aeson.decode (BSL.fromStrict bs)
  fromPersistValue (PersistLiteral_ _ bs) =
    maybe (Left "Notifier.DB.Schema: invalid JSON literal") Right $
      Aeson.decode (BSL.fromStrict bs)
  fromPersistValue v =
    Left $ "Notifier.DB.Schema: expected Text for jsonb, got: " <> T.pack (show v)

instance PersistFieldSql Value where
  sqlType _ = SqlOther "jsonb"

-- | UUID <-> PostgreSQL uuid.
instance PersistField UUID where
  toPersistValue = PersistText . UUID.toText
  fromPersistValue (PersistText t) =
    maybe (Left "Notifier.DB.Schema: invalid UUID text") Right $ UUID.fromText t
  fromPersistValue (PersistByteString bs) =
    maybe (Left "Notifier.DB.Schema: invalid UUID bytes") Right $
      UUID.fromText (decodeUtf8Lenient bs)
  fromPersistValue (PersistLiteral_ _ bs) =
    maybe (Left "Notifier.DB.Schema: invalid UUID literal") Right $
      UUID.fromText (decodeUtf8Lenient bs)
  fromPersistValue v =
    Left $ "Notifier.DB.Schema: expected Text for uuid, got: " <> T.pack (show v)

instance PersistFieldSql UUID where
  sqlType _ = SqlOther "uuid"

instance PathPiece UUID where
  toPathPiece = UUID.toText
  fromPathPiece = UUID.fromText

share
  [mkPersist sqlSettings]
  [persistLowerCase|
ChannelRow sql=channels
    Id UUID sqltype=uuid
    -- No 'default=gen_random_uuid()' (contrast ChannelEventRow below): the
    -- id is minted application-side in
    -- 'Notifier.API.Handlers.createChannelHandler' before the row exists,
    -- because it's also what the channel's delivery/poll URLs are built
    -- from -- inserted via 'insertKey', not 'insert'.
    -- SHA-256 of the channel's token, never the token itself (migration
    -- 007, 'Notifier.Crypto.hashChannelToken').
    tokenHash ByteString sql=token_hash
    kind Text
    metadata Value Maybe sqltype=jsonb
    createdAt UTCTime sql=created_at
    -- Backlog (ep): last incoming delivery / last successful drain
    -- (poll or SSE), touched by 'Notifier.DB.Queries.touchNotified' /
    -- 'touchFetched'. Both start 'Nothing' -- a channel nobody has used
    -- yet is exactly as stale as its 'createdAt'.
    lastNotifiedAt UTCTime Maybe sql=last_notified_at
    lastFetchedAt UTCTime Maybe sql=last_fetched_at
    -- The channel's signing secret, AES-256-GCM (migration 003,
    -- 'Notifier.Crypto'). Both 'Nothing' means the channel takes unsigned
    -- deliveries; a CHECK keeps them both set or both unset.
    secretEnc ByteString Maybe sql=secret_enc
    secretNonce ByteString Maybe sql=secret_nonce
    deriving Show

ChannelEventRow sql=channel_events
    Id UUID sqltype=uuid default=gen_random_uuid()
    channelId ChannelRowId sql=channel_id sqltype=uuid
    payload Value sqltype=jsonb
    createdAt UTCTime sql=created_at
    -- Set while an SSE stream has written the event and not yet seen
    -- it delivered (migration 008, 'Notifier.DB.Queries.claimEvents').
    claimedUntil UTCTime Maybe sql=claimed_until
    deriving Show
|]
