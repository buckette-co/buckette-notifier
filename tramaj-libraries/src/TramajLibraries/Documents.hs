{-# LANGUAGE TemplateHaskell #-}
-- | The invoice and credit-note templates (rendered with
-- tramaj-hpdf, with a Factur-X attachment): two Tramaj templates over one context,
-- versioned here with the other first-party templates and held to a
-- corpus (@test\/documents-corpus.json@, run by @tramaj-libraries-unit@).
--
-- * @documents\/invoice.tramaj@ lays out the page: what the buyer and the
--   accountant read. A credit note is the same page with its own heading,
--   number series and the invoice it corrects.
-- * @documents\/factur-x.tramaj@ writes the same document as Cross
--   Industry Invoice XML (Factur-X BASIC profile, EN 16931), attached to
--   the PDF\/A-3 as @factur-x.xml@ by the renderer.
-- * @documents\/buckette-logo.png@ is the image the page names as
--   @img src: "buckette-logo.png"@: a copy of
--   @branding\/logo.png@, 128x128 RGB, used as the monogram beside the
--   wordmark. 'documentImages' carries it, by that name, so the renderer
--   reads no file for it.
--
-- Both evaluate in the concrete dialect with the arithmetic profile
-- ("TramajLibraries.Dialect"), with no library, against the context
-- control-plane builds (its invoice context module: the
-- context is the contract, this module knows its shape only through the
-- corpus). The parse is done once, at load; a template that does not
-- parse is a 'Left' naming the file, never a document.
--
-- Nothing here renders bytes: the PDF and the XML text are the
-- renderer's ("tramaj-hpdf", in control-plane), so that the notifier,
-- which depends on this package, carries no PDF library.
module TramajLibraries.Documents
  ( DocumentTemplates (..)
  , loadDocumentTemplates
  , invoiceTemplateSource
  , facturXTemplateSource
  , documentImages
  , evaluateDocument
  , documentJson
  , TemplateFailure (..)
  , renderTemplateFailure
  ) where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Text.Megaparsec (errorBundlePretty)

import Tramaj.Ast (Program)
import Tramaj.Eval (EvalError, Output (..), evalProgramWith)
import Tramaj.Json (fromAeson, toAeson)
import Tramaj.Node (Node, nodeToJson)
import Tramaj.Parser (parseProgram)

import TramajLibraries.Dialect (templateOptions)

-- | The two programs, parsed once.
data DocumentTemplates = DocumentTemplates
  { dtPage    :: Program
  , dtFacturX :: Program
  }

invoiceTemplateSource :: Text
invoiceTemplateSource = TE.decodeUtf8 $(makeRelativeToProject "documents/invoice.tramaj" >>= embedFile)

facturXTemplateSource :: Text
facturXTemplateSource = TE.decodeUtf8 $(makeRelativeToProject "documents/factur-x.tramaj" >>= embedFile)

-- | The images the page template names, by their @src@, as the file
-- bytes (PNG). A template that names a @src@ missing here gets no image:
-- the renderer refuses such a page rather than print its alt text
-- (control-plane's PDF renderer).
documentImages :: [(Text, ByteString)]
documentImages =
  [ ("buckette-logo.png", $(makeRelativeToProject "documents/buckette-logo.png" >>= embedFile))
  ]

-- | Parse both templates; 'Left' names the one that does not parse and
-- where. Control-plane calls this at boot and refuses to start the issue
-- path on a 'Left'.
loadDocumentTemplates :: Either Text DocumentTemplates
loadDocumentTemplates =
  DocumentTemplates
    <$> parseOne "documents/invoice.tramaj" invoiceTemplateSource
    <*> parseOne "documents/factur-x.tramaj" facturXTemplateSource
  where
    parseOne name source = either (\e -> Left (T.pack name <> ": " <> T.pack (errorBundlePretty e))) Right (parseProgram source)

data TemplateFailure
  = TemplateEvalFailed EvalError
  | TemplateNotADocument
  -- ^ The template evaluated to a value, not a node.
  deriving stock (Show)

renderTemplateFailure :: TemplateFailure -> Text
renderTemplateFailure f = case f of
  TemplateEvalFailed e -> "the template failed to evaluate: " <> T.pack (show e)
  TemplateNotADocument -> "the template evaluated to a value, not a document"

-- | Evaluate a program against a context (the @$ctx@ the templates read),
-- with no library.
evaluateDocument :: Program -> Value -> Either TemplateFailure Node
evaluateDocument program ctx =
  case evalProgramWith templateOptions Map.empty (fromAeson ctx) program of
    Left e -> Left (TemplateEvalFailed e)
    Right (ONode n) -> Right n
    Right (OValue _) -> Left TemplateNotADocument

-- | 'evaluateDocument' with the node as JSON (what the corpus records and
-- what @scripts\/gen-documents-corpus.sh@ writes).
documentJson :: Program -> Value -> Either TemplateFailure Value
documentJson program ctx = toAeson . nodeToJson <$> evaluateDocument program ctx
