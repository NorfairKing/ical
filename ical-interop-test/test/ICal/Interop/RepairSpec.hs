{-# LANGUAGE OverloadedStrings #-}

module ICal.Interop.RepairSpec (spec) where

import ICal.Interop.Repair
import Test.Syd

spec :: Spec
spec = describe "withDroppedValueParameters" $ do
  it "adds the value type of each property that it is given" $
    withDroppedValueParameters [("REFRESH-INTERVAL", "DURATION"), ("CONFERENCE", "URI")] "REFRESH-INTERVAL:P1W\r\nSOURCE:https://example.com/a\r\nCONFERENCE;FEATURE=AUDIO:https://example.com/b\r\n"
      `shouldBe` "REFRESH-INTERVAL;VALUE=DURATION:P1W\r\nSOURCE:https://example.com/a\r\nCONFERENCE;VALUE=URI;FEATURE=AUDIO:https://example.com/b\r\n"
  it "leaves other properties and continuation lines alone" $
    withDroppedValueParameters [("SOURCE", "URI")] "SOURCES:a\r\nSUMMARY:b\r\n SOURCE:c\r\n"
      `shouldBe` "SOURCES:a\r\nSUMMARY:b\r\n SOURCE:c\r\n"
