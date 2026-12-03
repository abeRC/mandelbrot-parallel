module Mandelbrot(mandelbrot) where

import Data.Complex

maxIter :: Int
maxIter = 256

magnSquared :: Complex Double -> Double
magnSquared (a :+ b) = a**2 + b**2

mandelbrotIter :: Complex Double -> Int -> Complex Double
mandelbrotIter c 0 = c
mandelbrotIter c n = z**2 + c
                    where z = mandelbrotIter c (n-1)

-- debug
{- mandelbrotList :: [Complex Double] -> Complex Double -> Int -> [Complex Double]
mandelbrotList _ c 0 = [c]
mandelbrotList l c n = (z**2 + c) : previousl
                        where previousl = mandelbrotList l c (n-1)
                              z = head $  previousl -}


-- Given a complex number c, return how much (in percentage) it is part of the Mandelbrot set (maxIter iterations attempted).
mandelbrot :: Complex Double -> Double
mandelbrot c 
    | magnSquared c > 4 = 0
    | otherwise         = 1 - (magnSquared z) / 4
    where z = mandelbrotIter c maxIter
