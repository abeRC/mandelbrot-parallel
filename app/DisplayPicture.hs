module DisplayPicture(displayPicture) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word8)
import Data.List.Split(chunksOf)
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

serializeBatch :: [(Int, Int)] -> BS.ByteString
serializeBatch batch = BL.toStrict . BSB.toLazyByteString $ foldMap calculatePixel batch

parallelBuildBatchesPixelBytes batchSize =
  let screenPositions = [(screenX, screenY) | screenY <- [0 .. height - 1], screenX <- [0 .. width - 1]]
      batches = chunksOf 60000 screenPositions
      parallelProcess f = withStrategy (parListChunk 24 rseq) f
      strictChunks batches =  map serializeBatch batches
      strictChunksPar = parallelProcess $ strictChunks batches
  in BS.concat strictChunksPar

displayPicture :: IO ()
displayPicture = do
    (seconds, evaluatedPixels) <- timeItT $ evaluate $ parallelBuildBatchesPixelBytes 60000
    print $ BS.length evaluatedPixels
    putStrLn $ "Took " ++ show seconds ++ " seconds"
    display
        (InWindow "Pixels" (width, height) (0, 0))
        black
        (bitmapOfByteString width height (BitmapFormat TopToBottom PxRGBA) evaluatedPixels False)