module Hadolint.Formatter.Checkstyle
  ( hWrite )
where

import qualified Data.ByteString as B
import Data.Foldable
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Hadolint.Formatter.Format
  ( Result (..),
    errorBundlePretty,
    errorPosition,
    severityText,
  )
import Hadolint.Rule (CheckFailure (..), DLSeverity (..), RuleCode (..))
import System.IO
import Text.Megaparsec (TraversableStream)
import Text.Megaparsec.Error
  ( ParseErrorBundle,
    ShowErrorComponent,
  )
import Text.Megaparsec.Pos (sourceColumn, sourceLine, unPos)
import Text.Megaparsec.Stream (VisualStream)
import qualified Text.XML.Fast as XML

errorToNode ::
  (VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  ParseErrorBundle s e -> XML.Node
errorToNode err =
  XML.NodeElement $
    element
      "error"
      [ ("line", Text.pack $ show $ unPos $ sourceLine $ errorPosition err),
        ("column", Text.pack $ show $ unPos $ sourceColumn $ errorPosition err),
        ("severity", severityText DLErrorC),
        ("message", Text.pack $ errorBundlePretty err)
      ]
      []

checkToNode :: CheckFailure -> XML.Node
checkToNode CheckFailure {..} =
  XML.NodeElement $
    element
      "error"
      [ ("line", Text.pack $ show line),
        ("column", "1"),
        ("severity", severityText severity),
        ("message", message),
        ("source", unRuleCode code)
      ]
      []

renderNodes ::
  (VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  Result s e -> [XML.Node]
renderNodes (Result _ errors checks) =
  if isEmpty then [] else toList ( errorNodes <> checkNodes )
  where
    errorNodes = fmap errorToNode errors
    checkNodes = fmap checkToNode checks
    isEmpty = null checks && null errors

toFile ::
  (VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  Result s e -> Maybe FilePath -> XML.Node
toFile result filePathInReport =
  XML.NodeElement $ element "file" [("name", filepath)] (renderNodes result)
  where
    filepath = if null filePathInReport then filename result else getFilePath filePathInReport
    filename Result {fileName=fn} = fn

renderResults ::
  (Foldable f, VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  f (Result s e) -> Maybe FilePath -> XML.Element
renderResults results filePathInReport =
  element
    "checkstyle"
    [("version", "4.3")]
    (fmap (`toFile` filePathInReport) ( toList results ))

hWrite ::
  (Foldable f, VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  Handle -> f (Result s e) -> Maybe FilePath -> IO ()
hWrite handle results filePathInReport =
  B.hPutStr handle $ XML.render document
  where
    document =
      XML.Document
        { docProlog = XML.Prolog (Just xmlDecl) [] Nothing [],
          docRoot = renderResults results filePathInReport,
          docEpilog = []
        }
    xmlDecl = XML.XmlDecl "1.0" (Just "UTF-8") Nothing

element :: B.ByteString -> [(B.ByteString, Text.Text)] -> [XML.Node] -> XML.Element
element name attrs =
  XML.Element name [XML.Attribute k (Text.encodeUtf8 v) | (k, v) <- attrs]

getFilePath :: Maybe FilePath -> Text.Text
getFilePath Nothing = ""
getFilePath (Just filePath) = Text.pack filePath
