{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NoImplicitPrelude #-}

module HQ.SemanticsSpec (spec) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Scientific (fromFloatDigits)
import Data.Text qualified as T
import Data.Vector qualified as V
import HQ.Early (Early, runEarly)
import HQ.Error (HQError (..), renderHQError)
import HQ.JSON.Decoder (initialDecoder)
import HQ.JSON.Encoder
import HQ.JSON.Event (JSONEvent (..), valueToEvents)
import HQ.Optic (Optic (..), PrismKind (..))
import HQ.Runner.Cursor (Cursor (..))
import HQ.Runner.Fold (focusMany, runFold)
import HQ.Runner.Rewrite (runDelete, runOver)
import HQ.Runner.Rewrite.Emit (RewriteContinuation)
import HQ.Transformation qualified as Tr
import HQ.Transformation.Error (renderTransformationError)
import Relude hiding (Compose, Const, id)
import Streaming (Of (..))
import Streaming.Prelude qualified as S
import Test.QuickCheck
import Test.Syd

spec :: Spec
spec = describe "Semantics properties" $ do
  foldMatchesFocusManySpec
  rewriteProducesValidJsonSpec
  decoderAcceptsAesonInputsSpec

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genName :: Gen Text
genName = T.pack <$> listOf1 (elements (['a' .. 'e'] <> ['0' .. '2']))

genSmallText :: Gen Text
genSmallText =
  T.pack
    <$> listOf
      ( elements
          $ ['a' .. 'z']
          <> ['A' .. 'Z']
          <> ['0' .. '9']
          <> [' ', '_', '-', '.', '/']
      )

genValue :: Gen Value
genValue = sized genValueSized

genValueSized :: Int -> Gen Value
genValueSized n
  | n <= 1 = genScalar
  | otherwise =
      frequency
        [ (3, genScalar),
          (2, Array . V.fromList <$> listOfSmaller (genValueSized (n `div` 2))),
          (2, Object . KeyMap.fromList <$> listOfSmaller genMember)
        ]
  where
    listOfSmaller :: Gen a -> Gen [a]
    listOfSmaller g = scale (`div` 2) (listOf g)
    genMember = do
      k <- Key.fromText <$> genName
      v <- genValueSized (n `div` 2)
      pure (k, v)

genScalar :: Gen Value
genScalar =
  oneof
    [ pure Null,
      Bool <$> arbitrary,
      Number . fromIntegral <$> (arbitrary :: Gen Int),
      Number . fromFloatDigits <$> (arbitrary :: Gen Double) `suchThat` (\x -> not (isNaN x || isInfinite x)),
      String <$> genSmallText
    ]

genPrismKind :: Gen PrismKind
genPrismKind = elements [PString, PNumber, PBool, PNull, PArray, PObject]

genOptic :: Gen Optic
genOptic = sized genOpticSized

genOpticSized :: Int -> Gen Optic
genOpticSized n
  | n <= 1 = genLeafOptic
  | otherwise =
      frequency
        [ (4, genLeafOptic),
          (2, HQ.Optic.Compose <$> genOpticSized (n `div` 2) <*> genOpticSized (n `div` 2)),
          (1, Filter <$> genLeafOptic <*> genBoolTransformation)
        ]

genLeafOptic :: Gen Optic
genLeafOptic =
  oneof
    [ pure Id,
      Field <$> genName,
      pure Each,
      pure Keys,
      pure Values,
      Ix <$> choose (-1, 5),
      Prism <$> genPrismKind,
      pure PrismJust
    ]

genBoolTransformation :: Gen Tr.Transformation
genBoolTransformation =
  oneof
    [ Tr.Equal <$> genScalar,
      pure Tr.IsEmpty,
      Tr.IsPrefixOf <$> genSmallText,
      Tr.IsSuffixOf <$> genSmallText,
      Tr.IsInfixOf <$> genSmallText,
      Tr.Lt . fromIntegral <$> (arbitrary :: Gen Int),
      Tr.Lte . fromIntegral <$> (arbitrary :: Gen Int)
    ]

genRewriteTransformation :: Gen Tr.Transformation
genRewriteTransformation =
  oneof
    [ Tr.Const <$> genValueSized 2,
      Tr.Add . fromIntegral <$> (arbitrary :: Gen Int),
      Tr.Multiply . fromIntegral <$> choose (-3 :: Int, 3),
      Tr.Subtract . fromIntegral <$> (arbitrary :: Gen Int),
      Tr.ConcatString <$> genSmallText,
      pure Tr.Trim,
      pure Tr.ArrayReverse,
      pure Tr.ArrayUnique,
      pure Tr.ArraySort,
      pure Tr.Not
    ]

genChunks :: Text -> Gen [Text]
genChunks t
  | T.null t = pure [t]
  | otherwise = do
      n <- choose (1, max 1 (T.length t))
      pure (chunksOf n t)

chunksOf :: Int -> Text -> [Text]
chunksOf n t
  | T.null t = []
  | otherwise = let (a, b) = T.splitAt n t in a : chunksOf n b

encodeValue :: Value -> Text
encodeValue = decodeUtf8 . LBS.toStrict . Data.Aeson.encode

testConfig :: EncoderConfig
testConfig = EncoderConfig (Pretty 2) (ValueOptions NoRaw NoJoin)

--------------------------------------------------------------------------------
-- Running helpers
--------------------------------------------------------------------------------

runFoldOnValue :: Optic -> [Text] -> IO (Either Text [JSONEvent])
runFoldOnValue optic chunks = do
  result <- runEarly (\early -> S.toList_ $ runFold early optic cursor)
  pure (first showHQError result)
  where
    cursor = Cursor [] initialDecoder (S.each chunks)

showHQError :: HQError -> Text
showHQError = renderHQError

runRewriteOnChunks ::
  (Early HQError -> RewriteContinuation) -> [Text] -> IO (Either Text LByteString)
runRewriteOnChunks mkRun chunks = do
  result <- runEarly $ \early -> do
    (byteChunks :> _) <- S.toList (mkRun early cursor initialEmitState)
    pure (mconcat byteChunks)
  pure (first showHQError result)
  where
    cursor = Cursor [] initialDecoder (S.each chunks)

focusManyAsEvents :: Optic -> Value -> Either Text [JSONEvent]
focusManyAsEvents optic v = case focusMany optic v of
  Left err -> Left (renderTransformationError err)
  Right vals -> Right (concatMap valueToEvents vals)

-- Compare streaming fold with focusMany, treating different error renderings
-- as "both failed" (the important thing is agreement on success/value and
-- on the success/failure distinction).
sameOutcome :: Either Text [JSONEvent] -> Either Text [JSONEvent] -> Bool
sameOutcome (Right a) (Right b) = a == b
sameOutcome (Left _) (Left _) = True
sameOutcome _ _ = False

--------------------------------------------------------------------------------
-- 1. Streaming fold matches focusMany
--------------------------------------------------------------------------------

foldMatchesFocusManySpec :: Spec
foldMatchesFocusManySpec = describe "Streaming fold matches focusMany" $ do
  it "matches on whole input" $ do
    forAll genValue $ \v ->
      forAll genOptic $ \optic -> do
        let input = encodeValue v
        actual <- runFoldOnValue optic [input]
        let expected = focusManyAsEvents optic v
        unless (sameOutcome actual expected)
          $ expectationFailure
          $ "Mismatch for optic="
          <> show optic
          <> "\nvalue="
          <> show v
          <> "\nexpected="
          <> show expected
          <> "\nactual="
          <> show actual

  it "matches under random chunking" $ do
    forAll genValue $ \v -> forAll genOptic $ \optic -> do
      forAll (genChunks (encodeValue v)) $ \chunks -> do
        actual <- runFoldOnValue optic chunks
        let expected = focusManyAsEvents optic v
        unless (sameOutcome actual expected) $ do
          expectationFailure
            $ "Mismatch for optic="
            <> show optic
            <> "\nchunks="
            <> show chunks
            <> "\nexpected="
            <> show expected
            <> "\nactual="
            <> show actual

--------------------------------------------------------------------------------
-- 2. Every successful rewrite produces valid JSON
--------------------------------------------------------------------------------

rewriteProducesValidJsonSpec :: Spec
rewriteProducesValidJsonSpec = describe "Every successful rewrite produces valid JSON" $ do
  it "over produces parseable JSON" $ do
    forAll genValue $ \v -> forAll genOptic $ \optic -> do
      forAll genRewriteTransformation $ \t -> do
        let input = encodeValue v
        result <- runRewriteOnChunks (\early -> runOver early optic t testConfig) [input]
        case result of
          Left _ -> pure ()
          Right bs
            | LBS.null (LBS.dropWhile isSpaceW8 bs) -> pure ()
            | otherwise ->
                case eitherDecodeStrict' (LBS.toStrict bs) of
                  Left err ->
                    expectationFailure
                      $ "Rewrite produced invalid JSON for optic="
                      <> show optic
                      <> " transformation="
                      <> show t
                      <> "\nvalue="
                      <> show v
                      <> "\noutput="
                      <> show (decodeUtf8 (LBS.toStrict bs) :: Text)
                      <> "\nerror="
                      <> err
                  Right (_ :: Value) -> pure ()

  it "delete produces parseable JSON (or empty)" $ do
    forAll genValue $ \v -> forAll genOptic $ \optic -> do
      let input = encodeValue v
      result <- runRewriteOnChunks (\early -> runDelete early optic testConfig) [input]
      case result of
        Left _ -> pure ()
        Right bs
          | LBS.null (LBS.dropWhile isSpaceW8 bs) -> pure ()
          | otherwise -> case eitherDecodeStrict' (LBS.toStrict bs) of
              Left err ->
                expectationFailure
                  $ "Delete produced invalid JSON for optic="
                  <> show optic
                  <> "\nvalue="
                  <> show v
                  <> "\noutput="
                  <> show (decodeUtf8 (LBS.toStrict bs) :: Text)
                  <> "\nerror="
                  <> err
              Right (_ :: Value) -> pure ()

isSpaceW8 :: Word8 -> Bool
isSpaceW8 w = w == 32 || w == 10 || w == 13 || w == 9

--------------------------------------------------------------------------------
-- 3. Decoder and skipper accept the same inputs as aeson
--------------------------------------------------------------------------------

decoderAcceptsAesonInputsSpec :: Spec
decoderAcceptsAesonInputsSpec = describe "Decoder accepts the same inputs as aeson" $ do
  it "decodes any aeson-encoded value" $ do
    forAll genValue $ \v -> do
      let input = encodeValue v
      actual <- runFoldOnValue Id [input]
      case actual of
        Right evs -> evs `shouldBe` valueToEvents v
        Left err ->
          expectationFailure
            $ "Decoder rejected aeson-encoded value: "
            <> show v
            <> "\ninput="
            <> show input
            <> "\nerr="
            <> show err

  it "decodes any aeson-encoded value under random chunking" $ do
    forAll genValue $ \v -> forAll (genChunks (encodeValue v)) $ \chunks -> do
      actual <- runFoldOnValue Id chunks
      case actual of
        Right evs -> evs `shouldBe` valueToEvents v
        Left err ->
          expectationFailure
            $ "Decoder rejected chunked aeson-encoded value: "
            <> show v
            <> "\nchunks="
            <> show chunks
            <> "\nerr="
            <> show err

  it "skipper accepts any aeson-encoded value when navigating past it" $ do
    forAll genValue $ \v -> forAll genValue $ \v2 -> do
      -- Put v as a field value followed by another field; query the other field.
      -- This forces the skipper/decoder to move past v.
      let obj =
            Object
              $ KeyMap.fromList [(Key.fromText "a", v), (Key.fromText "b", v2)]
          input = encodeValue obj
      actual <- runFoldOnValue (Field "b") [input]
      case actual of
        Right evs -> evs `shouldBe` valueToEvents v2
        Left err ->
          expectationFailure
            $ "Failed to navigate past skipped value: "
            <> show v
            <> "\nobject="
            <> show input
            <> "\nerr="
            <> show err

  it "skipper accepts nested aeson-encoded values under chunking" $ do
    forAll genValue $ \v -> forAll genValue $ \v2 -> do
      forAll
        ( genChunks
            $ encodeValue
            $ Object
            $ KeyMap.fromList [(Key.fromText "a", v), (Key.fromText "b", v2)]
        )
        $ \chunks -> do
          actual <- runFoldOnValue (Field "b") chunks
          case actual of
            Right evs -> evs `shouldBe` valueToEvents v2
            Left err ->
              expectationFailure
                $ "Failed to skip chunked value: "
                <> show v
                <> "\nchunks="
                <> show chunks
                <> "\nerr="
                <> show err
