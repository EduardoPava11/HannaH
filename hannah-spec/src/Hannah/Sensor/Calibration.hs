{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Per-device sensor calibration bundle.
--
-- Schema v1: per-ISO Beta-Binomial posteriors on analog gain, per-
-- Bayer-channel @NoiseProfile@ parameters, and per-channel quantum
-- efficiency. Every numeric quantity tagged with a 95% Clopper-Pearson
-- credible interval so downstream consumers can propagate uncertainty.
-- Lookup defaults (missing ISO, missing channel) are always explicit,
-- never silent.
--
-- The bundle serializes to JSON that the iOS port (@CalibrationBundle@
-- in Swift) can round-trip bit-for-bit via @Codable@ keyed the same way.
-- See @docs/palette-scheme-dsl.md@ neighborhood for the JSON schema.
module Hannah.Sensor.Calibration
  ( -- * Bundle
    CalibrationBundle (..)
  , IsoCalibration (..)
  , BetaNoiseParams (..)
  , emptyBundle
  , schemaVersion
    -- * Lookups (Phase 3 consumers)
  , lookupIso
  , lookupNoise
  , lookupQE
  , lookupBlackLevel
  , lookupWhiteLevel
    -- * Aeson (Phase 2)
  , encodeBundle
  , decodeBundle
  ) where

import           Data.Aeson            (FromJSON (..), ToJSON (..)
                                       , (.=), (.:), (.:?), object
                                       , withObject)
import qualified Data.Aeson            as A
import qualified Data.Aeson.Encoding   as AE
import qualified Data.Aeson.Key        as AKey
import qualified Data.Aeson.KeyMap     as AKM
import qualified Data.Aeson.Types      as AT
import qualified Data.ByteString.Lazy  as BL
import qualified Data.Map.Strict       as Map
import           Data.Map.Strict       (Map)
import           Data.Maybe            (fromMaybe)
import           Data.Text             (Text)
import qualified Data.Text             as T
import qualified Data.Text.Read        as TR
import           GHC.Generics          (Generic)

import           Hannah.Bayer          (CFAPattern (..))
import           Hannah.Sensor.Noise   (NoiseProfile (..))
import           Hannah.Sensor.Physics (Channel (..))
import           Hannah.Sensor.Uncertainty (Uncertain (..))

-- ---------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------

-- | Bundle schema version. Bumped when the JSON layout changes in a
-- way that old readers cannot safely ignore.
schemaVersion :: Int
schemaVersion = 1

-- | Beta-Binomial posterior over a single @NoiseProfile@ parameter.
-- @bnpAlphaPost@ and @bnpBetaPost@ are the Beta posterior parameters
-- (a, b) for the @α@ and @β@ of @NoiseProfile@; @bnpCi95Alpha@ /
-- @bnpCi95Beta@ are the 95% Clopper-Pearson credible intervals
-- @(low, high)@ on the corresponding parameter.
data BetaNoiseParams = BetaNoiseParams
  { bnpAlphaPost :: !(Double, Double)
  , bnpBetaPost  :: !(Double, Double)
  , bnpCi95Alpha :: !(Double, Double)
  , bnpCi95Beta  :: !(Double, Double)
  }
  deriving (Eq, Show, Generic)

-- | Per-ISO calibration. @icFlatFrames@ is the sample count backing the
-- Beta posteriors; low values should widen the CI.
data IsoCalibration = IsoCalibration
  { icAnalogGain :: !(Uncertain Double)
  , icNoise      :: !(Map Channel BetaNoiseParams)
  , icQE         :: !(Map Channel (Uncertain Double))
  , icFlatFrames :: !Int
  }
  deriving (Eq, Show, Generic)

-- | Full calibration bundle for one sensor. Black / white levels
-- fall back to bundle-level defaults when a per-ISO entry is missing;
-- per-channel overrides are not supported in v1 (one scalar per
-- channel at the bundle level).
data CalibrationBundle = CalibrationBundle
  { cbSchemaVersion :: !Int
  , cbSensorId      :: !Text
  , cbBayerPattern  :: !CFAPattern
  , cbBlackLevel    :: !(Map Channel Double)
  , cbWhiteLevel    :: !(Map Channel Double)
  , cbPerIso        :: !(Map Int IsoCalibration)
  , cbCapturedAt    :: !Text   -- ISO-8601, kept as Text to avoid the `time` dep
  }
  deriving (Eq, Show, Generic)

-- | A bundle with the current schema version and nothing else filled
-- in. Kept for Phase 0 compatibility; lookups fall back to caller-
-- supplied defaults.
emptyBundle :: CalibrationBundle
emptyBundle = CalibrationBundle
  { cbSchemaVersion = schemaVersion
  , cbSensorId      = ""
  , cbBayerPattern  = RGGB
  , cbBlackLevel    = Map.empty
  , cbWhiteLevel    = Map.empty
  , cbPerIso        = Map.empty
  , cbCapturedAt    = ""
  }

-- ---------------------------------------------------------------------
-- Lookups
-- ---------------------------------------------------------------------

-- | @lookupIso iso bundle@ returns the per-ISO calibration whose ISO is
-- the closest (absolute-difference) key in @cbPerIso@. Returns
-- @Nothing@ when the map is empty.
lookupIso :: Int -> CalibrationBundle -> Maybe IsoCalibration
lookupIso iso bundle =
  case Map.toList (cbPerIso bundle) of
    [] -> Nothing
    xs ->
      let best = foldr1 pickCloser xs
          pickCloser a@(k1, _) b@(k2, _)
            | abs (k1 - iso) <= abs (k2 - iso) = a
            | otherwise                        = b
      in Just (snd best)

-- | Look up noise params for a channel at the given ISO. Falls back
-- to the supplied default when the channel isn't in the bundle.
lookupNoise
  :: Channel -> Int -> CalibrationBundle
  -> NoiseProfile           -- ^ fallback
  -> NoiseProfile
lookupNoise ch iso bundle fallback =
  case lookupIso iso bundle >>= Map.lookup ch . icNoise of
    Just bnp -> NoiseProfile
                  (fst (bnpCi95Alpha bnp))  -- mean lower-bound; posterior mean chosen by caller in Phase 3
                  (fst (bnpCi95Beta  bnp))
    Nothing  -> fallback

-- | Look up QE for a channel at the given ISO. Returns the caller's
-- fallback when missing.
lookupQE :: Channel -> Int -> CalibrationBundle -> Uncertain Double -> Uncertain Double
lookupQE ch iso bundle fallback =
  fromMaybe fallback (lookupIso iso bundle >>= Map.lookup ch . icQE)

-- | Bundle-level black-level lookup with a fallback.
lookupBlackLevel :: Channel -> CalibrationBundle -> Double -> Double
lookupBlackLevel ch bundle fallback =
  fromMaybe fallback (Map.lookup ch (cbBlackLevel bundle))

-- | Bundle-level white-level lookup with a fallback.
lookupWhiteLevel :: Channel -> CalibrationBundle -> Double -> Double
lookupWhiteLevel ch bundle fallback =
  fromMaybe fallback (Map.lookup ch (cbWhiteLevel bundle))

-- ---------------------------------------------------------------------
-- Aeson codec
-- ---------------------------------------------------------------------

-- | Serialize a bundle to JSON bytes. Stable layout that
-- @CalibrationBundle@ in Swift can decode with @JSONDecoder@.
encodeBundle :: CalibrationBundle -> BL.ByteString
encodeBundle = A.encode

-- | Parse bundle bytes. @Left@ on any structural error.
decodeBundle :: BL.ByteString -> Either String CalibrationBundle
decodeBundle = A.eitherDecode

-- --- Channel codecs ---

channelText :: Channel -> Text
channelText R  = "R"
channelText Gr = "Gr"
channelText Gb = "Gb"
channelText B  = "B"

channelFromText :: Text -> Either String Channel
channelFromText t = case T.toLower t of
  "r"  -> Right R
  "gr" -> Right Gr
  "gb" -> Right Gb
  "b"  -> Right B
  _    -> Left ("unknown channel: " <> T.unpack t)

instance ToJSON Channel where
  toJSON = A.String . channelText

instance FromJSON Channel where
  parseJSON = A.withText "Channel" $ \t ->
    either fail pure (channelFromText t)

-- Keyed by Channel in JSON objects.
instance A.ToJSONKey Channel where
  toJSONKey = A.ToJSONKeyText
                (AKey.fromText . channelText)
                (AE.text . channelText)

instance A.FromJSONKey Channel where
  fromJSONKey = A.FromJSONKeyTextParser (\t ->
    case channelFromText t of
      Right c  -> pure c
      Left err -> fail err)

-- --- CFAPattern ---

cfaText :: CFAPattern -> Text
cfaText RGGB = "RGGB"
cfaText BGGR = "BGGR"
cfaText GRBG = "GRBG"
cfaText GBRG = "GBRG"

cfaFromText :: Text -> Either String CFAPattern
cfaFromText t = case T.toUpper t of
  "RGGB" -> Right RGGB
  "BGGR" -> Right BGGR
  "GRBG" -> Right GRBG
  "GBRG" -> Right GBRG
  _      -> Left ("unknown CFA pattern: " <> T.unpack t)

instance ToJSON CFAPattern where
  toJSON = A.String . cfaText

instance FromJSON CFAPattern where
  parseJSON = A.withText "CFAPattern" $ \t ->
    either fail pure (cfaFromText t)

-- --- Uncertain Double ---
instance ToJSON (Uncertain Double) where
  toJSON (Uncertain v s) = object ["mean" .= v, "sigma" .= s]

instance FromJSON (Uncertain Double) where
  parseJSON = withObject "Uncertain Double" $ \o ->
    Uncertain <$> o .: "mean" <*> o .: "sigma"

-- --- BetaNoiseParams ---
instance ToJSON BetaNoiseParams where
  toJSON bnp = object
    [ "alphaPost" .= tupleToArray (bnpAlphaPost bnp)
    , "betaPost"  .= tupleToArray (bnpBetaPost  bnp)
    , "ci95Alpha" .= tupleToArray (bnpCi95Alpha bnp)
    , "ci95Beta"  .= tupleToArray (bnpCi95Beta  bnp)
    ]

instance FromJSON BetaNoiseParams where
  parseJSON = withObject "BetaNoiseParams" $ \o ->
    BetaNoiseParams
      <$> (o .: "alphaPost" >>= pairFromArray)
      <*> (o .: "betaPost"  >>= pairFromArray)
      <*> (o .: "ci95Alpha" >>= pairFromArray)
      <*> (o .: "ci95Beta"  >>= pairFromArray)

tupleToArray :: (Double, Double) -> A.Value
tupleToArray (a, b) = toJSON [a, b]

pairFromArray :: [Double] -> AT.Parser (Double, Double)
pairFromArray [a, b] = pure (a, b)
pairFromArray xs     = fail ("expected 2-tuple, got " <> show (length xs))

-- --- IsoCalibration ---
instance ToJSON IsoCalibration where
  toJSON ic = object
    [ "analogGain" .= icAnalogGain ic
    , "flatFrames" .= icFlatFrames ic
    , "noise"      .= icNoise      ic
    , "qe"         .= icQE         ic
    ]

instance FromJSON IsoCalibration where
  parseJSON = withObject "IsoCalibration" $ \o ->
    IsoCalibration
      <$> o .: "analogGain"
      <*> o .: "noise"
      <*> o .: "qe"
      <*> o .: "flatFrames"

-- --- CalibrationBundle ---
instance ToJSON CalibrationBundle where
  toJSON cb = object
    [ "schemaVersion" .= cbSchemaVersion cb
    , "sensorId"      .= cbSensorId      cb
    , "bayerPattern"  .= cbBayerPattern  cb
    , "blackLevel"    .= cbBlackLevel    cb
    , "whiteLevel"    .= cbWhiteLevel    cb
    , "capturedAt"    .= cbCapturedAt    cb
    , "perIso"        .= isoKeyMap (cbPerIso cb)
    ]

instance FromJSON CalibrationBundle where
  parseJSON = withObject "CalibrationBundle" $ \o -> do
    cbSchemaVersion <- o .: "schemaVersion"
    cbSensorId      <- o .: "sensorId"
    cbBayerPattern  <- o .: "bayerPattern"
    cbBlackLevel    <- o .: "blackLevel"
    cbWhiteLevel    <- o .: "whiteLevel"
    cbCapturedAt    <- fromMaybe "" <$> o .:? "capturedAt"
    cbPerIso        <- o .: "perIso" >>= isoKeyMapFromObject
    pure CalibrationBundle{..}

-- Int-keyed maps are encoded as JSON objects with string keys.
isoKeyMap :: Map Int IsoCalibration -> A.Value
isoKeyMap m =
  A.Object
    (AKM.fromList
      [ (AKey.fromText (T.pack (show k)), toJSON v)
      | (k, v) <- Map.toList m ])

isoKeyMapFromObject :: A.Value -> AT.Parser (Map Int IsoCalibration)
isoKeyMapFromObject = A.withObject "Map Int IsoCalibration" $ \km ->
  fmap Map.fromList
    . traverse parseEntry
    $ AKM.toList km
  where
    parseEntry (k, v) = do
      let txt = AKey.toText k
      case TR.decimal txt of
        Right (i, rest) | T.null rest -> do
          ic <- parseJSON v
          pure (i, ic)
        _ -> fail ("perIso key not an integer: " <> T.unpack txt)
