{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

-- | Finding the tests in test modules, and which comments are about them.
module ICal.SpecCheck.Test where

import Data.Data (Data, cast, gmapQ)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import GHC.Hs
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import ICal.SpecCheck.Haskell
import ICal.SpecCheck.Quote

data TestState
  = TestStateEnabled
  | TestStateDisabled
  deriving (Show, Eq)

-- | An expression that defines tests
data TestExpression = TestExpression
  { testExpressionState :: !TestState,
    testExpressionKind :: !TestExpressionKind,
    -- | The first line of the bindings right above the expression, or of the
    -- expression itself without those
    testExpressionAnchor :: !Int,
    testExpressionStart :: !Int,
    testExpressionEnd :: !Int
  }
  deriving (Show, Eq)

data TestExpressionKind
  = -- | Such as @it@
    TestExpressionKindSingle
  | -- | Has other tests in it, such as @describe@
    TestExpressionKindGroup
  deriving (Show, Eq)

-- | A function that is applied, going by its name
data Application = Application
  { applicationName :: !Text,
    applicationStart :: !Int,
    applicationEnd :: !Int
  }
  deriving (Show, Eq)

-- | The test expressions of a module.
--
-- A group is only enabled if there is an enabled test in it.
testExpressions :: [LHsDecl GhcPs] -> [TestExpression]
testExpressions declarations =
  let applications = concatMap (collect applicationHere) declarations
      anchors = M.fromListWith min (concatMap (collect anchorsHere) declarations)
      anchored state kind Application {..} =
        TestExpression
          { testExpressionState = state,
            testExpressionKind = kind,
            testExpressionAnchor = M.findWithDefault applicationStart applicationStart anchors,
            testExpressionStart = applicationStart,
            testExpressionEnd = applicationEnd
          }
      isWithin inner outer = applicationStart outer <= applicationStart inner && applicationEnd inner <= applicationEnd outer
      disabled = filter (disablesTests . applicationName) applications
      singles = filter (\a -> isTestFunction (applicationName a) && not (any (isWithin a) disabled)) applications
      others = filter (\a -> not (isTestFunction (applicationName a) || disablesTests (applicationName a))) applications
      (enabledGroups, withoutTests) = (filter hasTest others, filter (not . hasTest) others)
      hasTest a = any (`isWithin` a) singles
      -- The function without its last argument is an application as well.
      isPartOfGroup a = any (\b -> applicationStart a == applicationStart b && a `isWithin` b) enabledGroups
      isEmptyGroup a = applicationName a == "describe" && not (isPartOfGroup a)
   in concat
        [ map (anchored TestStateDisabled TestExpressionKindSingle) disabled,
          map (anchored TestStateEnabled TestExpressionKindSingle) singles,
          map (anchored TestStateEnabled TestExpressionKindGroup) enabledGroups,
          map (anchored TestStateDisabled TestExpressionKindGroup) (filter isEmptyGroup withoutTests)
        ]

-- | The functions of sydtest that define a test, and by convention the
-- functions that define tests of something.
isTestFunction :: Text -> Bool
isTestFunction name = name `elem` ["it", "prop", "specify"] || "Spec" `T.isSuffixOf` name

disablesTests :: Text -> Bool
disablesTests name = name `elem` ["xit", "xprop", "xspecify", "xdescribe", "pending", "pendingWith"]

-- | Whether the comment around a line is about an enabled or a disabled test,
-- if it is about a test at all.
--
-- That is a comment inside a test, or above one or a group of them with only
-- empty lines and other comments in between.
commentTestState :: Text -> [TestExpression] -> Int -> Maybe TestState
commentTestState contents expressions =
  let sourceLines = V.fromList (T.lines contents)
      isCode t = not (T.null (T.strip t)) && isNothing (commentContent t)
      nextCode l = maybe l (\t -> if isCode t then l else nextCode (l + 1)) (sourceLines V.!? (l - 1))
      isAbout l TestExpression {..} =
        let end = case testExpressionKind of
              TestExpressionKindSingle -> testExpressionEnd
              TestExpressionKindGroup -> testExpressionStart
         in testExpressionAnchor <= nextCode l && nextCode l <= end
   in \l ->
        let states = map testExpressionState (filter (isAbout l) expressions)
         in if TestStateDisabled `elem` states
              then Just TestStateDisabled
              else
                if TestStateEnabled `elem` states
                  then Just TestStateEnabled
                  else Nothing

-- | What a function finds in every part of a tree
collect :: (Data a) => (forall b. (Data b) => b -> [c]) -> a -> [c]
collect find x = find x ++ concat (gmapQ (collect find) x)

applicationHere :: (Data a) => a -> [Application]
applicationHere = maybe [] application . cast

application :: LHsExpr GhcPs -> [Application]
application (L location expression) = case appliedFunction expression of
  Nothing -> []
  Just name ->
    let (start, end) = spanLines (locA location)
     in [ Application
            { applicationName = name,
              applicationStart = start,
              applicationEnd = end
            }
        ]

appliedFunction :: HsExpr GhcPs -> Maybe Text
appliedFunction = \case
  HsVar _ name -> Just (nameText name)
  HsApp _ function _ -> appliedFunction (unLoc function)
  HsAppType _ function _ -> appliedFunction (unLoc function)
  -- The parser does not know fixities yet, but the function is on the far left.
  OpApp _ left _ _ -> appliedFunction (unLoc left)
  _ -> Nothing

-- | The first lines of statements that have bindings right above them, with the
-- first line of those bindings.
anchorsHere :: (Data a) => a -> [(Int, Int)]
anchorsHere = maybe [] statementAnchors . cast

statementAnchors :: [ExprLStmt GhcPs] -> [(Int, Int)]
statementAnchors =
  let startOf (L location _) = fst (spanLines (locA location))
      go mAnchor = \case
        [] -> []
        (statement : rest) -> case unLoc statement of
          LetStmt _ _ -> go (Just (maybe (startOf statement) (min (startOf statement)) mAnchor)) rest
          _ -> maybe [] (\anchor -> [(startOf statement, anchor)]) mAnchor ++ go Nothing rest
   in go Nothing
