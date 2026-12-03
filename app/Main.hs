module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word8)
import Data.List.Split(chunksOf)
import Data.Complex
import Graphics.Gloss
import Control.Exception (evaluate)
import Control.Parallel.Strategies
import Criterion.Main
import Criterion.Types
import Criterion.Main.Options(defaultConfig)

import Mandelbrot(mandelbrot)

-- run with
-- cabal run mandelbrot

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

serializeBatch :: [(Int, Int)] -> BS.ByteString
serializeBatch batch = BL.toStrict . BSB.toLazyByteString $ foldMap calculatePixel batch

-- buffersize should be ncores and chunksize should be near 32KB (thats the size Builder uses)
parallelBuildBatchesPixelBytes :: Int -> Int -> BS.ByteString
parallelBuildBatchesPixelBytes buffersize chunksize  =
  let screenPositions = [(screenX, screenY) | screenY <- [0 .. height - 1], screenX <- [0 .. width - 1]]
      batches = chunksOf chunksize screenPositions
      parallelProcess f = withStrategy (parBuffer buffersize rdeepseq) f
      strictChunks batches =  map serializeBatch batches
      strictChunksPar = parallelProcess $ strictChunks batches
  in BS.concat strictChunksPar

displayPicture evaluatedPixels = do
    display
        (InWindow "Pixels" (width, height) (0, 0))
        black
        (bitmapOfByteString width height (BitmapFormat TopToBottom PxRGBA) evaluatedPixels False)

myConfig :: Config
myConfig = defaultConfig
  { timeLimit  = 20,
    resamples  = 5
  }

main :: IO()
main = defaultMainWith myConfig 
  [ bgroup "mand"
    [
    bench "12 20000" $ nf (parallelBuildBatchesPixelBytes 12) 20000,
    bench "12 16000" $ nf (parallelBuildBatchesPixelBytes 12) 16000
    ]
  ]
  -- print (mandelbrotList [] (1) 16)
  --print $ BS.length evaluatedPixels
  --displayPicture evaluatedPixels