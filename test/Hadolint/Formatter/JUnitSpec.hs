module Hadolint.Formatter.JUnitSpec ( spec ) where

import Helpers
import Hadolint
  ( CheckFailure (..),
    DLSeverity (..),
    OutputFormat (..),
    getShortVersion,
  )
import Test.Hspec
import qualified Data.ByteString as B
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Time as Time
import qualified Text.XML.Fast as XML


spec :: SpecWith ()
spec = do
  time <- runIO Time.getCurrentTime

  let runID = Text.pack $ Time.formatTime Time.defaultTimeLocale "%Y%m%d_%H%M%S" time
  let runName = Text.pack $ Time.formatTime Time.defaultTimeLocale "Hadolint run at %Y-%m-%d %H:%M:%S" time
  let providerName = Text.pack $ "Hadolint " <> getShortVersion

  let ?noColor = True

  let testsuites suites =
        element
          "testsuites"
          [ ("id", runID),
            ("name", runName),
            ("time", "0.001")
          ]
          [ node $
              element
                "testsuite"
                [ ("id", "hadolint"),
                  ("name", providerName),
                  ("time", "0.001"),
                  ("failures", Text.pack $ show $ length suites),
                  ("errors", "0")
                ]
                suites
          ]

  describe "Formatter: JUnit" $ do
    it "print empty results" $ do
      let checkFails = []
          expectation = testsuites []
      assertFormatterXMLWith withoutRunTime JUnit checkFails expectation

    it "print one failed rule" $ do
      let checkFails =
            [ CheckFailure
                { code = "DL2001",
                  severity = DLWarningC,
                  message = "test",
                  line = 1
                }
            ]
          expectation =
            testsuites
              [ testcase "DL2001" "warning" "test" 1
              ]
      assertFormatterXMLWith withoutRunTime JUnit checkFails expectation

    it "print multiple failed rules" $ do
      let checkFails =
            [ CheckFailure
                { code = "DL2001",
                  severity = DLWarningC,
                  message = "test",
                  line = 1
                },
              CheckFailure
                { code = "DL2003",
                  severity = DLInfoC,
                  message = "test 2",
                  line = 3
                }
            ]
          expectation =
            testsuites
              [ testcase "DL2001" "warning" "test" 1,
                testcase "DL2003" "info" "test 2" 3
              ]
      assertFormatterXMLWith withoutRunTime JUnit checkFails expectation

testcase :: Text.Text -> Text.Text -> Text.Text -> Int -> XML.Node
testcase code severity message line =
  node $
    element
      "testcase"
      [ ("id", "hadolint.rule." <> code),
        ("time", "0.001")
      ]
      [ node $
          element
            "failure"
            [ ("type", severity),
              ("message", message),
              ("id", code)
            ]
            [ XML.NodeText $
                Text.encodeUtf8 $
                  Text.unlines
                    [ "File: <string>",
                      "Line: " <> Text.pack (show line),
                      "Category: Hadolint - Dockerfile Static Analysis",
                      severity <> ": " <> message
                    ]
            ]
      ]

element :: B.ByteString -> [(B.ByteString, Text.Text)] -> [XML.Node] -> XML.Element
element name attrs =
  XML.Element name [XML.Attribute k (Text.encodeUtf8 v) | (k, v) <- attrs]

node :: XML.Element -> XML.Node
node = XML.NodeElement

-- | The run id and name of the root element hold the time the report was
-- written, which the test cannot know exactly: blank them out on both sides.
withoutRunTime :: XML.Element -> XML.Element
withoutRunTime el = el {XML.elementAttrs = map blank (XML.elementAttrs el)}
  where
    blank attr
      | XML.attrName attr `elem` (["id", "name"] :: [B.ByteString]) = attr {XML.attrValue = ""}
      | otherwise = attr
