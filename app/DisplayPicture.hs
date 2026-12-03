module DisplayPicture(displayPicture) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import Data.Word (Word8)
import Data.Complex
import Graphics.Gloss
import System.TimeIt (timeItT)
import Control.Exception (evaluate)
import Control.Parallel.Strategies

import Mandelbrot(mandelbrot)

width, height :: Int
width = 900
height = 900

minWorldX, maxWorldX, minWorldY, maxWorldY :: Double
(minWorldX, maxWorldX, minWorldY, maxWorldY) = (-2, 2,-2, 2)

screenToWorld :: (Int , Int) -> (Double, Double)
screenToWorld (screenX, screenY) = (worldX, worldY)
                                where (x, y, w, h) = (fromIntegral screenX, fromIntegral screenY, fromIntegral width, fromIntegral height)
                                      worldX = minWorldX + (x / w) * (maxWorldX - minWorldX)
                                      worldY = minWorldY + (y / h) * (maxWorldY - minWorldY) 

calculatePixel :: (Int, Int) -> BSB.Builder
calculatePixel (screenX, screenY) = BSB.word8(grayLevel) <> BSB.word8(grayLevel) <> BSB.word8(grayLevel) <> BSB.word8(255)
                                  where (worldX, worldY) = screenToWorld (screenX, screenY)
                                        strength = mandelbrot (worldX :+ worldY)
                                        grayLevel = round $ strength * 255

calculatePixels :: [(Int, Int)] -> [BSB.Builder]
calculatePixels pixels = map calculatePixel pixels 

-- `using` parListChunk 10 rseq
-- Generate RGBA bytes (4 bytes per pixel: R, G, B, A)
pixelBytes :: BS.StrictByteString
pixelBytes = BS.toStrict $ BSB.toLazyByteString coloredPixelBytes
            where coloredPixelBytes = mconcat (calculatePixels screenPositions)
                  screenPositions = [(screenX, screenY) | screenY <- [0 .. height - 1], screenX <- [0 .. width - 1]]  


-- Generate RGBA bytes (4 bytes per pixel: R, G, B, A)
{- pixelBytes :: BS.ByteString
pixelBytes = BS.pack (concatMap pixelAt screenPositions `using` parListChunk 10 rdeepseq)
  where
    pixelAt :: (Int, Int) -> [Word8]
    pixelAt (screenX, screenY) = grayShade strength 
          where (worldX, worldY) = screenToWorld (screenX, screenY)
                strength = mandelbrot (worldX :+ worldY)
    screenPositions = [(screenX, screenY) | screenY <- [0 .. height - 1], screenX <- [0 .. width - 1]]  -}

displayPicture :: IO ()
displayPicture = do
    (seconds, evaluatedPixels) <- timeItT $ evaluate pixelBytes
    putStrLn $ "Took " ++ show seconds ++ " seconds"
    display
        (InWindow "Pixels" (width, height) (0, 0))
        black
        (bitmapOfByteString width height (BitmapFormat TopToBottom PxRGBA) evaluatedPixels False)