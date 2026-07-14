-- | Display-only previews of a 'DNGFrame'.
--
-- Shown to the user in the 7-stage wizard at Stage 1 (Capture). The
-- output is explicitly /not/ a pipeline product — nothing downstream
-- consumes it. The preview exists so the user can recognize what
-- they captured without any debayering in the ISP path.
--
-- Honors the "no debayer" rule by producing four separate
-- single-channel grayscale thumbnails (one each for R, Gr, Gb, B)
-- rather than reconstructing an RGB image.
module Hannah.Preview
  ( -- * Thumbnail types
    PerChannelThumb (..)
  , TwoCapturePreview (..)
    -- * Builders
  , thumbnailPerChannel
  , twoCapturePreview
  ) where

import qualified Data.Vector.Unboxed as VU
import           Data.Word           (Word16)

import           Hannah.Bayer        (CFAPattern (..))
import           Hannah.DNG          (DNGFrame (..))

-- | Grayscale thumbnail for a single Bayer channel at @thumbSide x
-- thumbSide@ pixels, values in @[0, 1]@ (normalized by
-- @dngWhiteLevel - dngBlackLevel@). Layout is row-major.
data PerChannelThumb = PerChannelThumb
  { thumbSide   :: !Int
  , thumbPixels :: !(VU.Vector Double)
  }
  deriving (Eq, Show)

-- | Four per-channel thumbnails for a capture. Always computed
-- together so the wizard can display them side-by-side without
-- recomputing per-channel loops.
data TwoCapturePreview = TwoCapturePreview
  { tcpCaptureA :: !(PerChannelThumb, PerChannelThumb, PerChannelThumb, PerChannelThumb)
    -- ^ @(R, Gr, Gb, B)@ for capture A
  , tcpCaptureB :: !(PerChannelThumb, PerChannelThumb, PerChannelThumb, PerChannelThumb)
    -- ^ @(R, Gr, Gb, B)@ for capture B
  , tcpThumbSide :: !Int
  }
  deriving (Eq, Show)

-- | Build one channel's thumbnail at the target side length via
-- box-average binning from the channel's native-resolution plane
-- (@dngWidth / 2 x dngHeight / 2@ samples).
--
-- @which@ picks which quad site the caller wants. The caller is
-- responsible for translating the sensor's 'CFAPattern' into a quad
-- offset (this module does the translation via 'sitePos').
thumbnailPerChannel
  :: DNGFrame
  -> ChannelSite      -- ^ which of the four Bayer sites
  -> Int              -- ^ target thumb side length (<= W/2, H/2)
  -> PerChannelThumb
thumbnailPerChannel dng site targetSide =
  let w       = dngWidth dng
      h       = dngHeight dng
      pix     = dngPixels dng
      black   = dngBlackLevel dng
      white   = dngWhiteLevel dng
      span    = max 1 (white - black)
      sw      = w `div` 2
      sh      = h `div` 2
      side    = max 1 (min targetSide (min sw sh))
      -- offset into each 2x2 block for this site under the CFA pattern
      (ox, oy) = sitePos (dngCFAPattern dng) site
      at qi qj =
        let x = qi * 2 + ox
            y = qj * 2 + oy
            -- bounds are guaranteed by the callers because (qi, qj) in
            -- [0, sw) x [0, sh) and (ox, oy) in {0, 1}; (x, y) is
            -- therefore in [0, w) x [0, h).
        in fromIntegral (pix VU.! (y * w + x)) :: Double
      norm v = max 0 (min 1 ((v - black) / span))
      thumb = VU.generate (side * side) $ \idx ->
        let (tj, ti) = idx `divMod` side
            qi0 = (ti * sw) `div` side
            qi1 = max (qi0 + 1) (((ti + 1) * sw) `div` side)
            qj0 = (tj * sh) `div` side
            qj1 = max (qj0 + 1) (((tj + 1) * sh) `div` side)
            n   = (qi1 - qi0) * (qj1 - qj0)
            acc = sum [ at qi qj
                      | qi <- [qi0 .. qi1 - 1]
                      , qj <- [qj0 .. qj1 - 1]
                      ]
            avg = acc / fromIntegral n
        in norm avg
  in PerChannelThumb { thumbSide = side, thumbPixels = thumb }

-- | Symbolic label for one Bayer site, independent of CFA pattern.
data ChannelSite = SiteR | SiteGr | SiteGb | SiteB
  deriving (Eq, Show, Enum, Bounded)

-- | @(dx, dy)@ offset into a 2x2 quad for the given site under a CFA
-- pattern. Returns values in @{0, 1}@.
sitePos :: CFAPattern -> ChannelSite -> (Int, Int)
sitePos RGGB SiteR  = (0, 0)
sitePos RGGB SiteGr = (1, 0)
sitePos RGGB SiteGb = (0, 1)
sitePos RGGB SiteB  = (1, 1)
sitePos BGGR SiteB  = (0, 0)
sitePos BGGR SiteGb = (1, 0)
sitePos BGGR SiteGr = (0, 1)
sitePos BGGR SiteR  = (1, 1)
sitePos GRBG SiteGr = (0, 0)
sitePos GRBG SiteR  = (1, 0)
sitePos GRBG SiteB  = (0, 1)
sitePos GRBG SiteGb = (1, 1)
sitePos GBRG SiteGb = (0, 0)
sitePos GBRG SiteB  = (1, 0)
sitePos GBRG SiteR  = (0, 1)
sitePos GBRG SiteGr = (1, 1)

-- | Convenience builder: 4 thumbnails per capture for both captures.
twoCapturePreview :: Int -> DNGFrame -> DNGFrame -> TwoCapturePreview
twoCapturePreview side dngA dngB =
  let quad d =
        ( thumbnailPerChannel d SiteR  side
        , thumbnailPerChannel d SiteGr side
        , thumbnailPerChannel d SiteGb side
        , thumbnailPerChannel d SiteB  side
        )
  in TwoCapturePreview
       { tcpCaptureA  = quad dngA
       , tcpCaptureB  = quad dngB
       , tcpThumbSide = side
       }

-- Silence unused-import warning.
_unusedWord16 :: Word16
_unusedWord16 = 0
