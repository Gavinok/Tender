module Test.Main (main) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Effect (Effect)
import Data.String (Pattern(..), contains)
import Tender.Browser (encodeQuery, sessionFromPath)
import Tender.QR (qrDataUrl)
import Tender.Types (SessionId(..))
import Test.Contract as Contract
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.Update as Update
import Test.View as View

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  Contract.spec
  Update.spec
  View.spec

  describe "sessionFromPath" do
    it "is empty at the root" do
      sessionFromPath "/" `shouldEqual` Nothing
    it "reads the session" do
      sessionFromPath "/abc" `shouldEqual` Just (SessionId "abc")
    it "ignores a trailing slash" do
      sessionFromPath "/abc/" `shouldEqual` Just (SessionId "abc")

  describe "encodeQuery" do
    it "encodes text for a query string" do
      encodeQuery "café & 🍜" `shouldEqual` "caf%C3%A9%20%26%20%F0%9F%8D%9C"
    it "writes a lone surrogate as U+FFFD rather than throwing" do
      encodeQuery ("a\xD800" <> "b") `shouldEqual` "a%EF%BF%BDb"

  describe "qrDataUrl" do
    it "draws a link as an svg" do
      qrDataUrl "https://trytender.ca/abc" `shouldSatisfy` contains (Pattern "data:image/svg+xml")
    it "is empty, rather than throwing, for text too long for a QR code" do
      qrDataUrl (power "x" 5000) `shouldEqual` ""
