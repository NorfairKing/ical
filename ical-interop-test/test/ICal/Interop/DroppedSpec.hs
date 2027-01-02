{-# LANGUAGE OverloadedStrings #-}

module ICal.Interop.DroppedSpec (spec) where

import Data.Functor.Identity (Identity (..))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Time (fromGregorian)
import ICal
import ICal.Component.Gen ()
import ICal.Interop.Dropped
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "withoutDroppedOtherComponents" $ do
    let component value =
          Component
            { componentProperties = M.singleton "X-A" (mkSimpleContentLineValue value :| []),
              componentSubcomponents = M.empty
            }
    let venues = M.singleton (ComponentName "VLOCATION")
    let event uid = makeEvent (UID uid) (DateTimeStamp (WholeUTCTime (fromGregorian 2000 1 1) 0))
    let withEvents events = (makeCalendar (ProductIdentifier "p")) {calendarEvents = events}
    it "keeps the other components that the implementation kept" $
      forAllValid $ \calendar ->
        withoutDroppedOtherComponents (NE.singleton calendar) calendar `shouldBe` calendar
    it "leaves out the other components that the implementation dropped" $
      forAllValid $ \calendar -> do
        let dropped = runIdentity $ traverseOtherComponents (\_ _ -> Identity M.empty) calendar
        withoutDroppedOtherComponents (NE.singleton dropped) calendar `shouldBe` dropped
    it "leaves a difference where the implementation changed an other component" $ do
      let given = withEvents [(event "u") {eventOtherComponents = venues (component "a" :| [])}]
      let rendered = withEvents [(event "u") {eventOtherComponents = venues (component "b" :| [])}]
      withoutDroppedOtherComponents (NE.singleton rendered) given `shouldBe` withEvents [event "u"]
    it "leaves out one of two equal other components when the implementation dropped one" $ do
      let given = withEvents [(event "u") {eventOtherComponents = venues (component "a" :| [component "a"])}]
      let rendered = withEvents [(event "u") {eventOtherComponents = venues (component "a" :| [])}]
      withoutDroppedOtherComponents (NE.singleton rendered) given `shouldBe` rendered
    it "leaves out an other component that the implementation dropped from only one of two components of the same kind" $ do
      let locations = venues (component "a" :| [])
      let given = withEvents [(event "u") {eventOtherComponents = locations}, (event "v") {eventOtherComponents = locations}]
      let rendered = withEvents [event "u", (event "v") {eventOtherComponents = locations}]
      withoutDroppedOtherComponents (NE.singleton rendered) given `shouldBe` rendered
  describe "withoutDroppedOtherProperties" $ do
    it "keeps the other properties that the implementation kept" $
      forAllValid $ \calendar ->
        withoutDroppedOtherProperties (NE.singleton calendar) calendar `shouldBe` calendar
    it "leaves out the other properties that the implementation dropped" $
      forAllValid $ \calendar -> do
        let dropped = runIdentity $ traverseOtherProperties (\_ _ -> Identity M.empty) calendar
        withoutDroppedOtherProperties (NE.singleton dropped) calendar `shouldBe` dropped
    it "leaves a difference where the implementation changed an other property" $ do
      let property value =
            M.singleton
              "X-A"
              ( OtherProperty
                  { otherPropertyParameters = M.empty,
                    otherPropertyValue = OtherPropertyValueText value
                  }
                  :| []
              )
      let given = (makeCalendar (ProductIdentifier "p")) {calendarOtherProperties = property "a"}
      let rendered = (makeCalendar (ProductIdentifier "p")) {calendarOtherProperties = property "b"}
      withoutDroppedOtherProperties (NE.singleton rendered) given `shouldNotBe` rendered
    it "leaves a difference where the implementation moved an other property to another component" $ do
      let property =
            M.singleton
              "X-A"
              ( OtherProperty
                  { otherPropertyParameters = M.empty,
                    otherPropertyValue = OtherPropertyValueText "a"
                  }
                  :| []
              )
      let event = makeEvent (UID "u") (DateTimeStamp (WholeUTCTime (fromGregorian 2000 1 1) 0))
      let given =
            (makeCalendar (ProductIdentifier "p"))
              { calendarOtherProperties = property,
                calendarEvents = [event]
              }
      let rendered = (makeCalendar (ProductIdentifier "p")) {calendarEvents = [event {eventOtherProperties = property}]}
      withoutDroppedOtherProperties (NE.singleton rendered) given `shouldNotBe` rendered
    it "leaves out the parameters of an other property that the implementation dropped" $ do
      let property params =
            M.singleton
              "X-A"
              ( OtherProperty
                  { otherPropertyParameters = params,
                    otherPropertyValue = OtherPropertyValueText "a"
                  }
                  :| []
              )
      let given = (makeCalendar (ProductIdentifier "p")) {calendarOtherProperties = property (M.singleton "X-P" ((ParamValueUnquoted "b" :| []) :| []))}
      let rendered = (makeCalendar (ProductIdentifier "p")) {calendarOtherProperties = property M.empty}
      withoutDroppedOtherProperties (NE.singleton rendered) given `shouldBe` rendered
    it "pairs a property whose parameters were dropped with the one that kept most of them" $ do
      let value params =
            OtherProperty
              { otherPropertyParameters = params,
                otherPropertyValue = OtherPropertyValueText "a"
              }
      let p = M.singleton "X-P" ((ParamValueUnquoted "b" :| []) :| [])
      let q = M.singleton "X-Q" ((ParamValueUnquoted "c" :| []) :| [])
      let given = (makeCalendar (ProductIdentifier "p")) {calendarOtherProperties = M.singleton "X-A" (value (M.union p q) :| [value M.empty])}
      let rendered = (makeCalendar (ProductIdentifier "p")) {calendarOtherProperties = M.singleton "X-A" (value p :| [value M.empty])}
      withoutDroppedOtherProperties (NE.singleton rendered) given `shouldBe` rendered
    it "leaves out one of two equal other properties when the implementation dropped one" $ do
      let value =
            OtherProperty
              { otherPropertyParameters = M.empty,
                otherPropertyValue = OtherPropertyValueText "a"
              }
      let given = (makeCalendar (ProductIdentifier "p")) {calendarOtherProperties = M.singleton "X-A" (value :| [value])}
      let rendered = (makeCalendar (ProductIdentifier "p")) {calendarOtherProperties = M.singleton "X-A" (value :| [])}
      withoutDroppedOtherProperties (NE.singleton rendered) given `shouldBe` rendered
    it "leaves out an other property that the implementation dropped from only one of two components of the same kind" $ do
      let property =
            M.singleton
              "X-A"
              ( OtherProperty
                  { otherPropertyParameters = M.empty,
                    otherPropertyValue = OtherPropertyValueText "a"
                  }
                  :| []
              )
      let event uid = makeEvent (UID uid) (DateTimeStamp (WholeUTCTime (fromGregorian 2000 1 1) 0))
      let given = (makeCalendar (ProductIdentifier "p")) {calendarEvents = [(event "u") {eventOtherProperties = property}, (event "v") {eventOtherProperties = property}]}
      let rendered = (makeCalendar (ProductIdentifier "p")) {calendarEvents = [event "u", (event "v") {eventOtherProperties = property}]}
      withoutDroppedOtherProperties (NE.singleton rendered) given `shouldBe` rendered
