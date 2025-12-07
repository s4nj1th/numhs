module NumHs
  (
    Array(..)
  , Shape

  , array
  , zeros
  , ones
  , arange
  , linspace
  , eye
  , full
  , reshape
  , rand
  , randn

  , shape
  , size
  , ndim
  , getItem

  , at
  , slice
  , takeN
  , dropN

  , add
  , sub
  , mul
  , div_
  , pow_
  , sqrt_
  , exp_
  , log_
  , abs_
  , neg
  , sign_
  , ceil_
  , floor_
  , round_

  , sin_
  , cos_
  , tan_
  , asin_
  , acos_
  , atan_
  , sinh_
  , cosh_
  , tanh_

  , sum_
  , prod_
  , mean_
  , median_
  , std_
  , var_
  , min_
  , max_
  , argmin_
  , argmax_

  , dot
  , matmul
  , transpose
  , inverse
  , det
  , trace_
  , norm_

  , sumAxis
  , meanAxis
  , maxAxis
  , minAxis
  , stdAxis

  , eq_
  , neq_
  , lt_
  , gt_
  , lte_
  , gte_

  , and_
  , or_
  , not_
  , xor_

  , flatten
  , ravel
  , concatenate
  , stack
  , split_
  , tile_
  , repeat_

  , clip
  , where_
  , unique_
  , sort_
  , argsort_
  , cumsum_
  , cumprod_
  , diff_
  ) where

import Prelude hiding (sum, product, min, max, sqrt, exp, log, sin, cos, tan, abs, take, drop, and, or, not, round, floor, ceiling, div)
import qualified Prelude as P
import Data.List (foldl', nub, sortBy)
import qualified Data.List as L
import Data.Ord (comparing)

type Shape = [Int]

data Array a = Array
  { arrayShape :: Shape
  , arrayData :: [a]
  } deriving (Eq)

instance Show a => Show (Array a) where
  show arr@(Array sh dat)
    | null sh = "Array(scalar: " ++ show (head dat) ++ ")"
    | length sh == 1 = "Array(" ++ show dat ++ ")"
    | length sh == 2 = "Array(\n" ++ showMatrix arr ++ ")"
    | otherwise = "Array(shape=" ++ show sh ++ ", size=" ++ show (length dat) ++ ")"

showMatrix :: Show a => Array a -> String
showMatrix (Array [rows, cols] dat) =
  let matrix = chunk cols dat
      rowStrs = map (\row -> "  " ++ show row) matrix
  in L.intercalate "\n" rowStrs
showMatrix _ = ""

chunk :: Int -> [a] -> [[a]]
chunk _ [] = []
chunk n xs = P.take n xs : chunk n (P.drop n xs)

array :: [[a]] -> Array a
array [] = Array [0, 0] []
array xss@(xs:_) = Array [length xss, length xs] (concat xss)

zeros :: Num a => Shape -> Array a
zeros sh = Array sh (replicate (product sh) 0)

ones :: Num a => Shape -> Array a
ones sh = Array sh (replicate (product sh) 1)

arange :: (Num a, Ord a, Enum a) => a -> a -> a -> Array a
arange start stop step
  | step == 0 = error "Step cannot be zero"
  | step > 0 && start >= stop = Array [0] []
  | step < 0 && start <= stop = Array [0] []
  | otherwise = Array [length vals] vals
  where
    vals = takeWhile (\x -> if step > 0 then x < stop else x > stop)
                     [start, start + step ..]

linspace :: Fractional a => a -> a -> Int -> Array a
linspace start stop n
  | n < 2 = error "n must be at least 2"
  | otherwise = Array [n] vals
  where
    step = (stop - start) / fromIntegral (n - 1)
    vals = [start + fromIntegral i * step | i <- [0..n-1]]

eye :: Num a => Int -> Array a
eye n = Array [n, n] [if i == j then 1 else 0 | i <- [0..n-1], j <- [0..n-1]]

full :: Shape -> a -> Array a
full sh val = Array sh (replicate (product sh) val)

rand :: Shape -> Array Double
rand sh = Array sh [P.sin (fromIntegral i * 12345.6789) * 0.5 + 0.5
                   | i <- [0..product sh - 1]]

randn :: Shape -> Array Double
randn sh = Array sh [P.cos (fromIntegral i * 98765.4321)
                    | i <- [0..product sh - 1]]

shape :: Array a -> Shape
shape = arrayShape

size :: Array a -> Int
size = length . arrayData

ndim :: Array a -> Int
ndim = length . arrayShape

getItem :: Array a -> Int -> a
getItem (Array _ dat) idx
  | idx < 0 || idx >= length dat = error "Index out of bounds"
  | otherwise = dat !! idx

reshape :: Shape -> Array a -> Array a
reshape newShape arr
  | product newShape == size arr = Array newShape (arrayData arr)
  | otherwise = error $ "Cannot reshape array of size " ++ show (size arr)
                     ++ " into shape " ++ show newShape

flatten :: Array a -> Array a
flatten (Array _ dat) = Array [length dat] dat

ravel :: Array a -> Array a
ravel = flatten

at :: Array a -> [Int] -> a
at (Array sh dat) idx
  | length idx /= length sh = error "Index dimensions don't match"
  | any (\(i, s) -> i < 0 || i >= s) (zip idx sh) = error "Index out of bounds"
  | otherwise = dat !! flatIndex
  where
    flatIndex = sum $ zipWith (*) idx strides
    strides = tail $ scanr (*) 1 sh

slice :: Int -> Int -> Array a -> Array a
slice start end (Array sh dat)
  | length sh /= 1 = error "slice only works on 1D arrays"
  | start < 0 || end > head sh = error "Slice out of bounds"
  | otherwise = Array [end - start] (P.take (end - start) $ P.drop start dat)

takeN :: Int -> Array a -> Array a
takeN n (Array _ dat) = Array [n] (P.take n dat)

dropN :: Int -> Array a -> Array a
dropN n (Array [len] dat) = Array [len - n] (P.drop n dat)
dropN _ _ = error "dropN only works on 1D arrays"

add :: Num a => Array a -> Array a -> Array a
add (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (+) d1 d2)
  | otherwise = error "Shape mismatch"

sub :: Num a => Array a -> Array a -> Array a
sub (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (-) d1 d2)
  | otherwise = error "Shape mismatch"

mul :: Num a => Array a -> Array a -> Array a
mul (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (*) d1 d2)
  | otherwise = error "Shape mismatch"

div_ :: Fractional a => Array a -> Array a -> Array a
div_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (/) d1 d2)
  | otherwise = error "Shape mismatch"

pow_ :: Floating a => Array a -> a -> Array a
pow_ (Array sh dat) n = Array sh (map (** n) dat)

sqrt_ :: Floating a => Array a -> Array a
sqrt_ (Array sh dat) = Array sh (map P.sqrt dat)

exp_ :: Floating a => Array a -> Array a
exp_ (Array sh dat) = Array sh (map P.exp dat)

log_ :: Floating a => Array a -> Array a
log_ (Array sh dat) = Array sh (map P.log dat)

abs_ :: Num a => Array a -> Array a
abs_ (Array sh dat) = Array sh (map P.abs dat)

neg :: Num a => Array a -> Array a
neg (Array sh dat) = Array sh (map negate dat)

sign_ :: (Num a, Ord a) => Array a -> Array a
sign_ (Array sh dat) = Array sh (map signum dat)

ceil_ :: RealFrac a => Array a -> Array Int
ceil_ (Array sh dat) = Array sh (map P.ceiling dat)

floor_ :: RealFrac a => Array a -> Array Int
floor_ (Array sh dat) = Array sh (map P.floor dat)

round_ :: RealFrac a => Array a -> Array Int
round_ (Array sh dat) = Array sh (map P.round dat)

sin_ :: Floating a => Array a -> Array a
sin_ (Array sh dat) = Array sh (map P.sin dat)

cos_ :: Floating a => Array a -> Array a
cos_ (Array sh dat) = Array sh (map P.cos dat)

tan_ :: Floating a => Array a -> Array a
tan_ (Array sh dat) = Array sh (map P.tan dat)

asin_ :: Floating a => Array a -> Array a
asin_ (Array sh dat) = Array sh (map P.asin dat)

acos_ :: Floating a => Array a -> Array a
acos_ (Array sh dat) = Array sh (map P.acos dat)

atan_ :: Floating a => Array a -> Array a
atan_ (Array sh dat) = Array sh (map P.atan dat)

sinh_ :: Floating a => Array a -> Array a
sinh_ (Array sh dat) = Array sh (map P.sinh dat)

cosh_ :: Floating a => Array a -> Array a
cosh_ (Array sh dat) = Array sh (map P.cosh dat)

tanh_ :: Floating a => Array a -> Array a
tanh_ (Array sh dat) = Array sh (map P.tanh dat)

sum_ :: Num a => Array a -> a
sum_ = P.sum . arrayData

prod_ :: Num a => Array a -> a
prod_ = product . arrayData

mean_ :: Fractional a => Array a -> a
mean_ arr = sum_ arr / fromIntegral (size arr)

median_ :: (Ord a, Fractional a) => Array a -> a
median_ arr =
  let sorted = L.sort (arrayData arr)
      n = length sorted
      mid = n `P.div` 2
  in if even n
     then (sorted !! (mid - 1) + sorted !! mid) / 2
     else sorted !! mid

std_ :: Floating a => Array a -> a
std_ arr = P.sqrt (var_ arr)

var_ :: Floating a => Array a -> a
var_ arr =
  let m = mean_ arr
      diffs = map (\x -> (x - m) ** 2) (arrayData arr)
  in P.sum diffs / fromIntegral (size arr)

min_ :: Ord a => Array a -> a
min_ = P.minimum . arrayData

max_ :: Ord a => Array a -> a
max_ = P.maximum . arrayData

argmin_ :: Ord a => Array a -> Int
argmin_ arr =
  let dat = arrayData arr
      minVal = P.minimum dat
  in case L.elemIndex minVal dat of
       Just i -> i
       Nothing -> error "argmin: empty array"

argmax_ :: Ord a => Array a -> Int
argmax_ arr =
  let dat = arrayData arr
      maxVal = P.maximum dat
  in case L.elemIndex maxVal dat of
       Just i -> i
       Nothing -> error "argmax: empty array"

dot :: Num a => Array a -> Array a -> Array a
dot arr1@(Array [n] _) arr2@(Array [m] _)
  | n == m = Array [] [P.sum $ zipWith (*) (arrayData arr1) (arrayData arr2)]
  | otherwise = error "Incompatible dimensions for dot product"
dot arr1 arr2 = matmul arr1 arr2

matmul :: Num a => Array a -> Array a -> Array a
matmul (Array [m, n] d1) (Array [n2, p] d2)
  | n == n2 = Array [m, p] result
  | otherwise = error $ "Incompatible dimensions: (" ++ show m ++ "," ++ show n
                     ++ ") and (" ++ show n2 ++ "," ++ show p ++ ")"
  where
    mat1 = chunk n d1
    mat2 = chunk p d2
    mat2T = L.transpose mat2
    result = [P.sum $ zipWith (*) row col | row <- mat1, col <- mat2T]
matmul _ _ = error "Matrix multiplication requires 2D arrays"

transpose :: Array a -> Array a
transpose (Array [m, n] dat) =
  Array [n, m] (concat $ L.transpose $ chunk n dat)
transpose arr = arr

det :: Num a => Array a -> a
det (Array [1, 1] [a]) = a
det (Array [2, 2] [a, b, c, d]) = a * d - b * c
det (Array [3, 3] [a, b, c, d, e, f, g, h, i]) =
  a * (e*i - f*h) - b * (d*i - f*g) + c * (d*h - e*g)
det _ = error "Determinant only implemented for 1x1, 2x2, and 3x3 matrices"

inverse :: Fractional a => Array a -> Array a
inverse arr@(Array [2, 2] [a, b, c, d]) =
  let detA = det arr
  in if detA == 0
     then error "Matrix is singular"
     else Array [2, 2] [d/detA, -b/detA, -c/detA, a/detA]
inverse _ = error "Inverse only implemented for 2x2 matrices"

trace_ :: Num a => Array a -> a
trace_ (Array [n, m] dat)
  | n == m = P.sum [dat !! (i*n + i) | i <- [0..n-1]]
  | otherwise = error "Trace requires square matrix"
trace_ _ = error "Trace requires 2D array"

norm_ :: Floating a => Array a -> a
norm_ arr = P.sqrt $ P.sum $ map (\x -> x * x) (arrayData arr)

sumAxis :: Num a => Int -> Array a -> Array a
sumAxis 0 (Array [m, n] dat) =
  Array [n] [P.sum [dat !! (i*n + j) | i <- [0..m-1]] | j <- [0..n-1]]
sumAxis 1 (Array [m, n] dat) =
  Array [m] [P.sum (P.take n $ P.drop (i*n) dat) | i <- [0..m-1]]
sumAxis _ _ = error "Invalid axis"

meanAxis :: Fractional a => Int -> Array a -> Array a
meanAxis axis arr@(Array sh _) =
  let summed = sumAxis axis arr
      divisor = fromIntegral (sh !! axis)
  in Array (arrayShape summed) (map (/ divisor) (arrayData summed))

maxAxis :: Ord a => Int -> Array a -> Array a
maxAxis 1 (Array [m, n] dat) =
  Array [m] [P.maximum (P.take n $ P.drop (i*n) dat) | i <- [0..m-1]]
maxAxis 0 (Array [m, n] dat) =
  Array [n] [P.maximum [dat !! (i*n + j) | i <- [0..m-1]] | j <- [0..n-1]]
maxAxis _ _ = error "Invalid axis"

minAxis :: Ord a => Int -> Array a -> Array a
minAxis 1 (Array [m, n] dat) =
  Array [m] [P.minimum (P.take n $ P.drop (i*n) dat) | i <- [0..m-1]]
minAxis 0 (Array [m, n] dat) =
  Array [n] [P.minimum [dat !! (i*n + j) | i <- [0..m-1]] | j <- [0..n-1]]
minAxis _ _ = error "Invalid axis"

stdAxis :: Floating a => Int -> Array a -> Array a
stdAxis axis arr =
  let means = meanAxis axis arr
      sh = arrayShape arr
  in case axis of
       1 -> let m = head sh
                n = sh !! 1
                variances = [let rowMean = arrayData means !! i
                                 row = P.take n $ P.drop (i*n) (arrayData arr)
                                 diffs = map (\x -> (x - rowMean) ** 2) row
                             in P.sqrt (P.sum diffs / fromIntegral n)
                            | i <- [0..m-1]]
            in Array [m] variances
       _ -> error "stdAxis only implemented for axis 1"

eq_ :: Eq a => Array a -> Array a -> Array Bool
eq_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (==) d1 d2)
  | otherwise = error "Shape mismatch"

neq_ :: Eq a => Array a -> Array a -> Array Bool
neq_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (/=) d1 d2)
  | otherwise = error "Shape mismatch"

lt_ :: Ord a => Array a -> Array a -> Array Bool
lt_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (<) d1 d2)
  | otherwise = error "Shape mismatch"

gt_ :: Ord a => Array a -> Array a -> Array Bool
gt_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (>) d1 d2)
  | otherwise = error "Shape mismatch"

lte_ :: Ord a => Array a -> Array a -> Array Bool
lte_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (<=) d1 d2)
  | otherwise = error "Shape mismatch"

gte_ :: Ord a => Array a -> Array a -> Array Bool
gte_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (>=) d1 d2)
  | otherwise = error "Shape mismatch"

and_ :: Array Bool -> Array Bool -> Array Bool
and_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (&&) d1 d2)
  | otherwise = error "Shape mismatch"

or_ :: Array Bool -> Array Bool -> Array Bool
or_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (||) d1 d2)
  | otherwise = error "Shape mismatch"

not_ :: Array Bool -> Array Bool
not_ (Array sh dat) = Array sh (map P.not dat)

xor_ :: Array Bool -> Array Bool -> Array Bool
xor_ (Array sh1 d1) (Array sh2 d2)
  | sh1 == sh2 = Array sh1 (zipWith (/=) d1 d2)
  | otherwise = error "Shape mismatch"

concatenate :: [Array a] -> Int -> Array a
concatenate arrs axis
  | null arrs = error "Need at least one array"
  | axis == 0 && all (\arr -> length (arrayShape arr) == 2) arrs =
      let shapes = map arrayShape arrs
          cols = head $ map (!! 1) shapes
          totalRows = P.sum $ map head shapes
          allData = concatMap arrayData arrs
      in Array [totalRows, cols] allData
  | otherwise = error "concatenate only implemented for axis=0 with 2D arrays"

stack :: [Array a] -> Int -> Array a
stack arrs axis
  | null arrs = error "Need at least one array"
  | axis == 0 =
      let sh = arrayShape (head arrs)
          allData = concatMap arrayData arrs
      in Array (length arrs : sh) allData
  | otherwise = error "stack only implemented for axis=0"

split_ :: Array a -> Int -> [Array a]
split_ (Array sh dat) n
  | length sh /= 1 = error "split only works on 1D arrays"
  | head sh `P.mod` n /= 0 = error "Array cannot be evenly split"
  | otherwise =
      let chunkSize = head sh `P.div` n
      in [Array [chunkSize] (P.take chunkSize $ P.drop (i*chunkSize) dat)
         | i <- [0..n-1]]

tile_ :: Array a -> Int -> Array a
tile_ (Array sh dat) n = Array [head sh * n] (concat $ replicate n dat)

repeat_ :: Array a -> Int -> Array a
repeat_ arr n = tile_ arr n

clip :: Ord a => a -> a -> Array a -> Array a
clip minVal maxVal (Array sh dat) =
  Array sh (map (P.max minVal . P.min maxVal) dat)

where_ :: Array Bool -> Array a -> Array a -> Array a
where_ (Array sh cond) (Array sh1 d1) (Array sh2 d2)
  | sh == sh1 && sh == sh2 =
      Array sh (zipWith3 (\c x y -> if c then x else y) cond d1 d2)
  | otherwise = error "Shape mismatch"

unique_ :: Eq a => Array a -> Array a
unique_ (Array sh dat) =
  let uniqueData = nub dat
  in Array [length uniqueData] uniqueData

sort_ :: Ord a => Array a -> Array a
sort_ (Array sh dat) = Array sh (L.sort dat)

argsort_ :: Ord a => Array a -> Array Int
argsort_ (Array sh dat) =
  let indexed = zip [0..] dat
      sorted = sortBy (comparing snd) indexed
  in Array sh (map fst sorted)

cumsum_ :: Num a => Array a -> Array a
cumsum_ (Array sh dat) = Array sh (scanl1 (+) dat)

cumprod_ :: Num a => Array a -> Array a
cumprod_ (Array sh dat) = Array sh (scanl1 (*) dat)

diff_ :: Num a => Array a -> Array a
diff_ (Array [n] dat) = Array [n-1] (zipWith (-) (tail dat) dat)
diff_ _ = error "diff only works on 1D arrays"
