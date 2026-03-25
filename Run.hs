{-# LANGUAGE BangPatterns #-}

module Main where

import Control.Monad (forM, forM_, unless, when)
import Data.Array.IO
import Data.Array.Base (unsafeRead, unsafeWrite)
import Data.Bits
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, isPrint, isSpace, ord)
import Data.Function (on)
import GHC.Float (castWord32ToFloat)
import Data.Int (Int32)
import Data.Int (Int64)
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32, Word64, Word8)
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peekElemOff)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hFlush, hPutStrLn, stderr, stdout)

data Config = Config
  { cfgDim :: !Int
  , cfgHiddenDim :: !Int
  , cfgLayers :: !Int
  , cfgHeads :: !Int
  , cfgKvHeads :: !Int
  , cfgVocabSize :: !Int
  , cfgSeqLen :: !Int
  } deriving (Show)

data Weights = Weights
  { wTokenEmbedding :: !Int
  , wRmsAtt :: !Int
  , wWq :: !Int
  , wWk :: !Int
  , wWv :: !Int
  , wWo :: !Int
  , wRmsFfn :: !Int
  , wW1 :: !Int
  , wW2 :: !Int
  , wW3 :: !Int
  , wRmsFinal :: !Int
  , wCls :: !Int
  } deriving (Show)

data Transformer = Transformer
  { trConfig :: !Config
  , trBytes :: !BS.ByteString
  , trFp :: !(ForeignPtr Word8)
  , trByteOffset :: !Int
  , trWeights :: !Weights
  }

data Tokenizer = Tokenizer
  { tkVocab :: !(IOArray Int String)
  , tkScores :: !(IOArray Int Float)
  , tkLookup :: !(Map.Map String Int)
  , tkVocabSize :: !Int
  , tkMaxTokenLength :: !Int
  }

data RunState = RunState
  { rsX :: !(IOUArray Int Float)
  , rsXb :: !(IOUArray Int Float)
  , rsXb2 :: !(IOUArray Int Float)
  , rsHb :: !(IOUArray Int Float)
  , rsHb2 :: !(IOUArray Int Float)
  , rsQ :: !(IOUArray Int Float)
  , rsAtt :: !(IOUArray Int Float)
  , rsLogits :: !(IOUArray Int Float)
  , rsKeyCache :: !(IOUArray Int Float)
  , rsValueCache :: !(IOUArray Int Float)
  , rsRopeReal :: !(IOUArray Int Float)
  , rsRopeImag :: !(IOUArray Int Float)
  }

data Sampler = Sampler
  { spVocabSize :: !Int
  , spTemperature :: !Float
  , spTopP :: !Float
  , spState :: !(IOUArray Int Word64)
  }

data Options = Options
  { optCheckpoint :: !FilePath
  , optTokenizer :: !FilePath
  , optTemperature :: !Float
  , optTopP :: !Float
  , optSeed :: !Word64
  , optSteps :: !Int
  , optPrompt :: !(Maybe String)
  }

data ProbIndex = ProbIndex !Float !Int

main :: IO ()
main = do
  args <- getArgs
  opts <- parseArgs args
  transformer <- loadTransformer (optCheckpoint opts)
  let cfg = trConfig transformer
      steps0 = optSteps opts
      steps = if steps0 <= 0 || steps0 > cfgSeqLen cfg then cfgSeqLen cfg else steps0
  tokenizer <- loadTokenizer (optTokenizer opts) (cfgVocabSize cfg)
  runState <- allocRunState cfg
  sampler <- buildSampler (cfgVocabSize cfg) (optTemperature opts) (optTopP opts) (optSeed opts)
  generate transformer runState tokenizer sampler (fromMaybe "" (optPrompt opts)) steps

usage :: IO a
usage =
  die $
    unlines
      [ "Usage:   runhs <checkpoint> [options]"
      , "Example: runhs stories15M.bin -n 64 -i \"Once upon a time\""
      , "Options:"
      , "  -t <float>  temperature in [0,inf], default 1.0"
      , "  -p <float>  p value in top-p sampling in [0,1], default 0.9"
      , "  -s <int>    random seed, default time(NULL)"
      , "  -n <int>    number of steps to run for, default 256. 0 = max_seq_len"
      , "  -i <string> input prompt"
      , "  -z <string> optional path to custom tokenizer"
      ]

parseArgs :: [String] -> IO Options
parseArgs [] = usage
parseArgs (checkpoint:rest) = do
  now <- round <$> getPOSIXTime
  go
    (Options checkpoint "tokenizer.bin" 1.0 0.9 now 256 Nothing)
    rest
 where
  go !opts [] = pure opts
  go !opts [flag] = do
    hPutStrLn stderr $ "missing value for flag: " ++ flag
    usage
  go !opts (flag:val:xs)
    | flag == "-t" = go opts{optTemperature = max 0 (read val)} xs
    | flag == "-p" =
        let p = read val
            p' = if p < 0 || p > 1 then 0.9 else p
         in go opts{optTopP = p'} xs
    | flag == "-s" = go opts{optSeed = fromIntegral (read val :: Int)} xs
    | flag == "-n" = go opts{optSteps = max 0 (read val)} xs
    | flag == "-i" = go opts{optPrompt = Just val} xs
    | flag == "-z" = go opts{optTokenizer = val} xs
    | otherwise = do
        hPutStrLn stderr $ "unknown flag: " ++ flag
        usage

loadTransformer :: FilePath -> IO Transformer
loadTransformer path = do
  bs <- BS.readFile path
  let cfg = parseConfig bs
      sharedWeights = cfgVocabSize cfg >= 0
      vocabSize = abs (cfgVocabSize cfg)
      cfg' = cfg{cfgVocabSize = vocabSize}
      (fp, off, _) = BSI.toForeignPtr bs
      weights = memoryMapWeights cfg' sharedWeights
  pure Transformer
    { trConfig = cfg'
    , trBytes = bs
    , trFp = fp
    , trByteOffset = off + 28
    , trWeights = weights
    }

parseConfig :: BS.ByteString -> Config
parseConfig bs =
  let ints = take 7 (readInts 0)
   in case ints of
        [a, b, c, d, e, f, g] -> Config a b c d e f g
        _ -> error "invalid checkpoint header"
 where
  readInts !i
    | i >= 28 = []
    | otherwise = readInt32LE bs i : readInts (i + 4)

memoryMapWeights :: Config -> Bool -> Weights
memoryMapWeights cfg sharedWeights =
  let dim = cfgDim cfg
      headSize = dim `div` cfgHeads cfg
      nLayers = cfgLayers cfg
      kvDim = dim * cfgKvHeads cfg `div` cfgHeads cfg
      step !ptr !count = let here = ptr in (here, ptr + count)
      (tokenEmbedding, p1) = step 0 (cfgVocabSize cfg * dim)
      (rmsAtt, p2) = step p1 (nLayers * dim)
      (wq, p3) = step p2 (nLayers * dim * dim)
      (wk, p4) = step p3 (nLayers * dim * kvDim)
      (wv, p5) = step p4 (nLayers * dim * kvDim)
      (wo, p6) = step p5 (nLayers * dim * dim)
      (rmsFfn, p7) = step p6 (nLayers * dim)
      (w1, p8) = step p7 (nLayers * dim * cfgHiddenDim cfg)
      (w2, p9) = step p8 (nLayers * cfgHiddenDim cfg * dim)
      (w3, p10) = step p9 (nLayers * dim * cfgHiddenDim cfg)
      (rmsFinal, p11) = step p10 dim
      p12 = p11 + cfgSeqLen cfg * headSize `div` 2
      p13 = p12 + cfgSeqLen cfg * headSize `div` 2
      wcls = if sharedWeights then tokenEmbedding else p13
   in Weights tokenEmbedding rmsAtt wq wk wv wo rmsFfn w1 w2 w3 rmsFinal wcls

loadTokenizer :: FilePath -> Int -> IO Tokenizer
loadTokenizer path vocabSize = do
  bs <- BL.readFile path
  let maxTokLen = fromIntegral (readWord32LELazy bs 0)
      entries = parseTokenizerEntries (BL.drop 4 bs) vocabSize
  vocab <- newListArray (0, vocabSize - 1) (map (\(_, _, s) -> s) entries)
  scores <- newListArray (0, vocabSize - 1) (map (\(x, _, _) -> x) entries)
  let lookupMap = Map.fromList [(s, i) | (_, i, s) <- entries]
  pure Tokenizer
    { tkVocab = vocab
    , tkScores = scores
    , tkLookup = lookupMap
    , tkVocabSize = vocabSize
    , tkMaxTokenLength = maxTokLen
    }

parseTokenizerEntries :: BL.ByteString -> Int -> [(Float, Int, String)]
parseTokenizerEntries bs n = go 0 bs []
 where
  go !i !rest !acc
    | i == n = reverse acc
    | otherwise =
        let scoreBits = readWord32LELazy rest 0
            score = wordToFloat scoreBits
            len = fromIntegral (readWord32LELazy rest 4)
            tokenBytes = BL.take (fromIntegral len) (BL.drop 8 rest)
            token = map (chr . fromIntegral) (BL.unpack tokenBytes)
            rest' = BL.drop (8 + fromIntegral len) rest
         in go (i + 1) rest' ((score, i, token) : acc)

allocRunState :: Config -> IO RunState
allocRunState cfg = do
  let dim = cfgDim cfg
      hiddenDim = cfgHiddenDim cfg
      kvDim = dim * cfgKvHeads cfg `div` cfgHeads cfg
      cacheSize = cfgLayers cfg * cfgSeqLen cfg * kvDim
  x <- newArray (0, dim - 1) 0
  xb <- newArray (0, dim - 1) 0
  xb2 <- newArray (0, dim - 1) 0
  hb <- newArray (0, hiddenDim - 1) 0
  hb2 <- newArray (0, hiddenDim - 1) 0
  q <- newArray (0, dim - 1) 0
  att <- newArray (0, cfgHeads cfg * cfgSeqLen cfg - 1) 0
  logits <- newArray (0, cfgVocabSize cfg - 1) 0
  keyCache <- newArray (0, cacheSize - 1) 0
  valueCache <- newArray (0, cacheSize - 1) 0
  ropeReal <- newArray (0, dim `div` 2 - 1) 0
  ropeImag <- newArray (0, dim `div` 2 - 1) 0
  pure RunState
    { rsX = x
    , rsXb = xb
    , rsXb2 = xb2
    , rsHb = hb
    , rsHb2 = hb2
    , rsQ = q
    , rsAtt = att
    , rsLogits = logits
    , rsKeyCache = keyCache
    , rsValueCache = valueCache
    , rsRopeReal = ropeReal
    , rsRopeImag = ropeImag
    }

buildSampler :: Int -> Float -> Float -> Word64 -> IO Sampler
buildSampler vocabSize temperature topP seed = do
  state <- newArray (0, 0) seed
  pure Sampler
    { spVocabSize = vocabSize
    , spTemperature = temperature
    , spTopP = topP
    , spState = state
    }

generate :: Transformer -> RunState -> Tokenizer -> Sampler -> String -> Int -> IO ()
generate transformer st tokenizer sampler prompt steps = do
  promptTokens <- encode tokenizer prompt True False
  when (null promptTokens) $ die "expected at least one prompt token"
  let firstTok = head promptTokens
      promptLen = length promptTokens
      finish !pos !startMs = do
        putStrLn ""
        when (pos > 1) $ do
          end <- timeMs
          let elapsed = maybe 1 (\s -> max 1 (end - s)) startMs
              toks = fromIntegral (pos - 1) * 1000 / fromIntegral elapsed :: Double
          hPutStrLn stderr ("achieved tok/s: " ++ show toks)
      loop !pos !token !promptIndex !startMs
        | pos >= steps = finish pos startMs
        | otherwise = do
            forwardBody transformer st token pos
            next <-
              if promptIndex < promptLen - 1
                then pure (promptTokens !! (promptIndex + 1))
                else
                  if spTemperature sampler == 0
                    then logitsArgmax transformer st
                    else do
                      writeLogits transformer st
                      sampleToken sampler (rsLogits st)
            let pos' = pos + 1
            if next == 1
              then finish pos' startMs
              else do
                piece <- decode tokenizer token next
                safePrint piece
                hFlush stdout
                nowStart <- case startMs of
                  Nothing -> Just <$> timeMs
                  Just x -> pure (Just x)
                loop pos' next (promptIndex + 1) nowStart
  loop 0 firstTok 0 Nothing

forwardBody :: Transformer -> RunState -> Int -> Int -> IO ()
forwardBody tr st token pos =
  withFloatPtr tr $ \basePtr -> do
    let cfg = trConfig tr
        w = trWeights tr
        dim = cfgDim cfg
        kvDim = dim * cfgKvHeads cfg `div` cfgHeads cfg
        kvMul = cfgHeads cfg `div` cfgKvHeads cfg
        hiddenDim = cfgHiddenDim cfg
        headSize = dim `div` cfgHeads cfg
        nLayers = cfgLayers cfg
    copyEmbedding basePtr (wTokenEmbedding w + token * dim) dim (rsX st)
    prepareRope st pos dim headSize
    let loopLayers !layer
          | layer == nLayers = pure ()
          | otherwise = do
              rmsnorm (rsXb st) (rsX st) basePtr (wRmsAtt w + layer * dim) dim
              let loff = layer * cfgSeqLen cfg * kvDim
                  kOff = loff + pos * kvDim
                  vOff = loff + pos * kvDim
              matmul basePtr (rsQ st) (rsXb st) (wWq w + layer * dim * dim) dim dim
              matmulIntoCache basePtr (rsKeyCache st) kOff (rsXb st) (wWk w + layer * dim * kvDim) dim kvDim
              matmulIntoCache basePtr (rsValueCache st) vOff (rsXb st) (wWv w + layer * dim * kvDim) dim kvDim
              applyRope st kvDim dim kOff
              attention cfg st layer pos kvDim kvMul headSize loff
              matmul basePtr (rsXb2 st) (rsXb st) (wWo w + layer * dim * dim) dim dim
              addArrays (rsX st) (rsXb2 st) dim
              rmsnorm (rsXb st) (rsX st) basePtr (wRmsFfn w + layer * dim) dim
              matmul basePtr (rsHb st) (rsXb st) (wW1 w + layer * dim * hiddenDim) dim hiddenDim
              matmul basePtr (rsHb2 st) (rsXb st) (wW3 w + layer * dim * hiddenDim) dim hiddenDim
              swiglu (rsHb st) (rsHb2 st) hiddenDim
              matmul basePtr (rsXb st) (rsHb st) (wW2 w + layer * dim * hiddenDim) hiddenDim dim
              addArrays (rsX st) (rsXb st) dim
              loopLayers (layer + 1)
    loopLayers 0
    rmsnorm (rsX st) (rsX st) basePtr (wRmsFinal w) dim
{-# INLINE forwardBody #-}

writeLogits :: Transformer -> RunState -> IO ()
writeLogits tr st =
  withFloatPtr tr $ \basePtr -> do
    let cfg = trConfig tr
        w = trWeights tr
    matmul basePtr (rsLogits st) (rsX st) (wCls w) dim (cfgVocabSize cfg)
 where
  cfg = trConfig tr
  w = trWeights tr
  dim = cfgDim cfg
{-# INLINE writeLogits #-}

logitsArgmax :: Transformer -> RunState -> IO Int
logitsArgmax tr st =
  withFloatPtr tr $ \basePtr -> do
    let cfg = trConfig tr
        w = trWeights tr
        dim = cfgDim cfg
        vocabSize = cfgVocabSize cfg
        weightOff = wCls w
    first <- dotRow basePtr weightOff dim (rsX st) 0
    go basePtr weightOff dim vocabSize 1 0 first
 where
  go !basePtr !weightOff !dim !vocabSize !i !bestIdx !bestVal
    | i == vocabSize = pure bestIdx
    | otherwise = do
        val <- dotRow basePtr (weightOff + i * dim) dim (rsX st) 0
        if val > bestVal
          then go basePtr weightOff dim vocabSize (i + 1) i val
          else go basePtr weightOff dim vocabSize (i + 1) bestIdx bestVal
{-# INLINE logitsArgmax #-}

dotRow :: Ptr Float -> Int -> Int -> IOUArray Int Float -> Int -> IO Float
dotRow basePtr weightOff n input row = go 0 0
 where
  rowOff = weightOff + row * n
  go !j !acc
    | j == n = pure acc
    | otherwise = do
        x <- unsafeRead input j
        w <- peekElemOff basePtr (rowOff + j)
        go (j + 1) (acc + w * x)
{-# INLINE dotRow #-}

copyEmbedding :: Ptr Float -> Int -> Int -> IOUArray Int Float -> IO ()
copyEmbedding basePtr weightOff size out = go 0
 where
  go !i
    | i == size = pure ()
    | otherwise = do
        v <- peekElemOff basePtr (weightOff + i)
        unsafeWrite out i v
        go (i + 1)

rmsnorm :: IOUArray Int Float -> IOUArray Int Float -> Ptr Float -> Int -> Int -> IO ()
rmsnorm out input basePtr weightOff size = do
  ss <- sumSquares input size
  let !scale = 1.0 / sqrt (ss / fromIntegral size + 1e-5)
  go 0 scale
 where
  go !i !scale
    | i == size = pure ()
    | otherwise = do
        x <- unsafeRead input i
        w <- peekElemOff basePtr (weightOff + i)
        unsafeWrite out i (w * scale * x)
        go (i + 1) scale

sumSquares :: IOUArray Int Float -> Int -> IO Float
sumSquares arr size = go 0 0
 where
  go !i !acc
    | i == size = pure acc
    | otherwise = do
        x <- unsafeRead arr i
        go (i + 1) (acc + x * x)

matmul :: Ptr Float -> IOUArray Int Float -> IOUArray Int Float -> Int -> Int -> Int -> IO ()
matmul basePtr out input weightOff n d = goRows 0
   where
    goRows !row
      | row == d = pure ()
      | otherwise = do
          val <- goDot row 0 0
          unsafeWrite out row val
          goRows (row + 1)
    goDot !row !j !acc
      | j == n = pure acc
      | otherwise = do
          x <- unsafeRead input j
          w <- peekElemOff basePtr (weightOff + row * n + j)
          goDot row (j + 1) (acc + w * x)
{-# INLINE matmul #-}

matmulIntoCache :: Ptr Float -> IOUArray Int Float -> Int -> IOUArray Int Float -> Int -> Int -> Int -> IO ()
matmulIntoCache basePtr cache cacheOff input weightOff n d = goRows 0
   where
    goRows !row
      | row == d = pure ()
      | otherwise = do
          val <- goDot row 0 0
          unsafeWrite cache (cacheOff + row) val
          goRows (row + 1)
    goDot !row !j !acc
      | j == n = pure acc
      | otherwise = do
          x <- unsafeRead input j
          w <- peekElemOff basePtr (weightOff + row * n + j)
          goDot row (j + 1) (acc + w * x)
{-# INLINE matmulIntoCache #-}

prepareRope :: RunState -> Int -> Int -> Int -> IO ()
prepareRope st pos dim headSize = go 0
 where
  go !i
    | i >= dim = pure ()
    | otherwise = do
        let headDim = i `mod` headSize
            freq = 1.0 / (10000.0 ** (fromIntegral headDim / fromIntegral headSize) :: Double)
            val = fromIntegral pos * freq
            j = i `quot` 2
        unsafeWrite (rsRopeReal st) j (realToFrac (cos val))
        unsafeWrite (rsRopeImag st) j (realToFrac (sin val))
        go (i + 2)
{-# INLINE prepareRope #-}

applyRope :: RunState -> Int -> Int -> Int -> IO ()
applyRope st kvDim dim kOff = go 0
 where
  go !i
    | i >= dim = pure ()
    | otherwise = do
        let j = i `quot` 2
        fcr <- unsafeRead (rsRopeReal st) j
        fci <- unsafeRead (rsRopeImag st) j
        rotatePair (rsQ st) i fcr fci
        when (i < kvDim) $
          rotatePairCache (rsKeyCache st) (kOff + i) fcr fci
        go (i + 2)
{-# INLINE applyRope #-}

rotatePair :: IOUArray Int Float -> Int -> Float -> Float -> IO ()
rotatePair arr idx fcr fci = do
  v0 <- unsafeRead arr idx
  v1 <- unsafeRead arr (idx + 1)
  unsafeWrite arr idx (v0 * fcr - v1 * fci)
  unsafeWrite arr (idx + 1) (v0 * fci + v1 * fcr)

rotatePairCache :: IOUArray Int Float -> Int -> Float -> Float -> IO ()
rotatePairCache arr idx fcr fci = do
  v0 <- unsafeRead arr idx
  v1 <- unsafeRead arr (idx + 1)
  unsafeWrite arr idx (v0 * fcr - v1 * fci)
  unsafeWrite arr (idx + 1) (v0 * fci + v1 * fcr)

attention :: Config -> RunState -> Int -> Int -> Int -> Int -> Int -> Int -> IO ()
attention cfg st _layer pos kvDim kvMul headSize loff = goHeads 0
 where
  nHeads = cfgHeads cfg
  seqLen = cfgSeqLen cfg
  !invSqrtHeadSize = recip (sqrt (fromIntegral headSize))
  goHeads !h
    | h == nHeads = pure ()
    | otherwise = do
        let attBase = h * seqLen
            xbBase = h * headSize
            kvHeadBase = (h `div` kvMul) * headSize
        goScores h attBase 0
        softmaxPrefix (rsAtt st) attBase (pos + 1)
        zeroXb xbBase 0
        goTimesteps attBase xbBase kvHeadBase 0
        goHeads (h + 1)
  goScores !h !attBase !t
    | t > pos = pure ()
    | otherwise = do
        score <- qkDot 0 0 h t
        unsafeWrite (rsAtt st) (attBase + t) (score * invSqrtHeadSize)
        goScores h attBase (t + 1)
  zeroXb !xbBase !i
    | i == headSize = pure ()
    | otherwise = do
        unsafeWrite (rsXb st) (xbBase + i) 0
        zeroXb xbBase (i + 1)
  goTimesteps !attBase !xbBase !kvHeadBase !t
    | t > pos = pure ()
    | otherwise = do
        a <- unsafeRead (rsAtt st) (attBase + t)
        let vBase = loff + t * kvDim + kvHeadBase
        accumulate xbBase vBase a 0
        goTimesteps attBase xbBase kvHeadBase (t + 1)
  accumulate !xbBase !vBase !a !i
    | i == headSize = pure ()
    | otherwise = do
        old <- unsafeRead (rsXb st) (xbBase + i)
        v <- unsafeRead (rsValueCache st) (vBase + i)
        unsafeWrite (rsXb st) (xbBase + i) (old + a * v)
        accumulate xbBase vBase a (i + 1)
  qkDot !i !acc h t
    | i == headSize = pure acc
    | otherwise = do
        q <- unsafeRead (rsQ st) (h * headSize + i)
        k <- unsafeRead (rsKeyCache st) (loff + t * kvDim + (h `div` kvMul) * headSize + i)
        qkDot (i + 1) (acc + q * k) h t

softmaxPrefix :: IOUArray Int Float -> Int -> Int -> IO ()
softmaxPrefix arr off size = do
  maxVal <- foldRead arr off size max (-1 / 0)
  sumExp <- goExp 0 0 maxVal
  goNorm 0 sumExp
 where
  goExp !i !acc !maxVal
    | i == size = pure acc
    | otherwise = do
        x <- unsafeRead arr (off + i)
        let ex = exp (x - maxVal)
        unsafeWrite arr (off + i) ex
        goExp (i + 1) (acc + ex) maxVal
  goNorm !i !sumExp
    | i == size = pure ()
    | otherwise = do
        x <- unsafeRead arr (off + i)
        unsafeWrite arr (off + i) (x / sumExp)
        goNorm (i + 1) sumExp

foldRead :: IOUArray Int Float -> Int -> Int -> (Float -> Float -> Float) -> Float -> IO Float
foldRead arr off size f z = go 0 z
 where
  go !i !acc
    | i == size = pure acc
    | otherwise = do
        x <- unsafeRead arr (off + i)
        go (i + 1) (f acc x)

addArrays :: IOUArray Int Float -> IOUArray Int Float -> Int -> IO ()
addArrays dst src size = go 0
 where
  go !i
    | i == size = pure ()
    | otherwise = do
        a <- unsafeRead dst i
        b <- unsafeRead src i
        unsafeWrite dst i (a + b)
        go (i + 1)

swiglu :: IOUArray Int Float -> IOUArray Int Float -> Int -> IO ()
swiglu hb hb2 hiddenDim = go 0
 where
  go !i
    | i == hiddenDim = pure ()
    | otherwise = do
        x <- unsafeRead hb i
        x2 <- unsafeRead hb2 i
        let silu = x * (1 / (1 + exp (-x)))
        unsafeWrite hb i (silu * x2)
        go (i + 1)
{-# INLINE swiglu #-}

decode :: Tokenizer -> Int -> Int -> IO String
decode tk prevToken token = do
  piece0 <- readArray (tkVocab tk) token
  let piece1 = if prevToken == 1 && not (null piece0) && head piece0 == ' ' then tail piece0 else piece0
  pure $
    case parseByteToken piece1 of
      Just b -> [chr (fromIntegral b)]
      Nothing -> piece1

parseByteToken :: String -> Maybe Word8
parseByteToken s =
  case s of
    ['<','0','x',a,b,'>'] -> Just (fromIntegral (hex a * 16 + hex b))
    _ -> Nothing
 where
  hex c
    | '0' <= c && c <= '9' = ord c - ord '0'
    | 'A' <= c && c <= 'F' = ord c - ord 'A' + 10
    | 'a' <= c && c <= 'f' = ord c - ord 'a' + 10
    | otherwise = 0

safePrint :: String -> IO ()
safePrint [] = pure ()
safePrint [c]
  | isPrint c || isSpace c = putChar c
  | otherwise = pure ()
safePrint s = putStr s

encode :: Tokenizer -> String -> Bool -> Bool -> IO [Int]
encode tk text bos eos = do
  let bosTokens = [1 | bos]
      prefixTokens =
        if null text
          then []
          else maybe [] (: []) (Map.lookup " " (tkLookup tk))
  initial <- pure (bosTokens ++ prefixTokens ++ concatMap encodeChar text)
  merged <- mergeLoop tk initial
  pure (merged ++ [2 | eos])
 where
  encodeChar c =
    let s = [c]
     in case Map.lookup s (tkLookup tk) of
          Just tok -> [tok]
          Nothing -> [ord c + 3]

mergeLoop :: Tokenizer -> [Int] -> IO [Int]
mergeLoop tk toks = do
  best <- bestPair toks 0 Nothing
  case best of
    Nothing -> pure toks
    Just (idx, tokId) -> mergeLoop tk (take idx toks ++ [tokId] ++ drop (idx + 2) toks)
 where
  bestPair (a:b:rest) idx best = do
    sa <- readArray (tkVocab tk) a
    sb <- readArray (tkVocab tk) b
    let merged = sa ++ sb
    best' <-
      case Map.lookup merged (tkLookup tk) of
        Nothing -> pure best
        Just tokId -> do
          score <- readArray (tkScores tk) tokId
          pure $ case best of
            Nothing -> Just (idx, tokId, score)
            Just (_, _, bestScore)
              | score > bestScore -> Just (idx, tokId, score)
              | otherwise -> best
    bestPair (b : rest) (idx + 1) best'
  bestPair _ _ best = pure $ fmap (\(i, tokId, _) -> (i, tokId)) best

sampleToken :: Sampler -> IOUArray Int Float -> IO Int
sampleToken sampler logits
  | spTemperature sampler == 0 = sampleArgmax logits (spVocabSize sampler)
  | otherwise = do
      forM_ [0 .. spVocabSize sampler - 1] $ \i -> do
        x <- readArray logits i
        writeArray logits i (x / spTemperature sampler)
      softmaxPrefix logits 0 (spVocabSize sampler)
      coin <- randomF32 (spState sampler)
      if spTopP sampler <= 0 || spTopP sampler >= 1
        then sampleMult logits (spVocabSize sampler) coin
        else sampleTopP logits (spVocabSize sampler) (spTopP sampler) coin

sampleArgmax :: IOUArray Int Float -> Int -> IO Int
sampleArgmax arr size = go 1 0 =<< unsafeRead arr 0
 where
  go !i !bestIdx !bestVal
    | i == size = pure bestIdx
    | otherwise = do
        x <- unsafeRead arr i
        if x > bestVal
          then go (i + 1) i x
          else go (i + 1) bestIdx bestVal

sampleMult :: IOUArray Int Float -> Int -> Float -> IO Int
sampleMult arr size coin = go 0 0
 where
  go !i !cdf
    | i == size - 1 = pure i
    | otherwise = do
        p <- readArray arr i
        let cdf' = cdf + p
        if coin < cdf' then pure i else go (i + 1) cdf'

sampleTopP :: IOUArray Int Float -> Int -> Float -> Float -> IO Int
sampleTopP arr size topp coin = do
  let cutoff = (1 - topp) / fromIntegral (size - 1)
  candidates <-
    fmap catProb $
      forM [0 .. size - 1] $ \i -> do
        p <- readArray arr i
        pure $ if p >= cutoff then Just (ProbIndex p i) else Nothing
  let sorted = sortBy (flip compare `on` probOf) candidates
      (picked, cumulative) = takeUntil sorted 0 []
      target = coin * cumulative
  pickTarget picked target 0
 where
  catProb = foldr (\x acc -> maybe acc (: acc) x) []
  probOf (ProbIndex p _) = p
  takeUntil [] !acc xs = (reverse xs, acc)
  takeUntil (p@(ProbIndex prob _):xs) !acc kept
    | acc + prob > topp = (reverse (p : kept), acc + prob)
    | otherwise = takeUntil xs (acc + prob) (p : kept)
  pickTarget [] _ _ = pure (size - 1)
  pickTarget [ProbIndex _ idx] _ _ = pure idx
  pickTarget (ProbIndex p idx:xs) target cdf
    | target < cdf + p = pure idx
    | otherwise = pickTarget xs target (cdf + p)

randomF32 :: IOUArray Int Word64 -> IO Float
randomF32 st = do
  x0 <- readArray st 0
  let x1 = x0 `xor` (x0 `shiftR` 12)
      x2 = x1 `xor` (x1 `shiftL` 25)
      x3 = x2 `xor` (x2 `shiftR` 27)
      result :: Word32
      result = fromIntegral ((x3 * 0x2545F4914F6CDD1D) `shiftR` 32)
  writeArray st 0 x3
  pure (fromIntegral (result `shiftR` 8) / 16777216.0)

timeMs :: IO Integer
timeMs = do
  t <- getPOSIXTime
  pure (round (t * 1000))

withFloatPtr :: Transformer -> (Ptr Float -> IO a) -> IO a
withFloatPtr tr action =
  withForeignPtr (trFp tr) $ \raw ->
    action (castPtr (raw `plusPtr` trByteOffset tr))

readInt32LE :: BS.ByteString -> Int -> Int
readInt32LE bs i =
  fromIntegral (fromIntegral word :: Int32)
 where
  b0 = fromIntegral (BS.index bs i) :: Word32
  b1 = fromIntegral (BS.index bs (i + 1)) `shiftL` 8
  b2 = fromIntegral (BS.index bs (i + 2)) `shiftL` 16
  b3 = fromIntegral (BS.index bs (i + 3)) `shiftL` 24
  word = b0 .|. b1 .|. b2 .|. b3

readWord32LELazy :: BL.ByteString -> Int64 -> Word32
readWord32LELazy bs i =
  let b0 = fromIntegral (BL.index bs i) :: Word32
      b1 = fromIntegral (BL.index bs (i + 1)) `shiftL` 8
      b2 = fromIntegral (BL.index bs (i + 2)) `shiftL` 16
      b3 = fromIntegral (BL.index bs (i + 3)) `shiftL` 24
   in b0 .|. b1 .|. b2 .|. b3

wordToFloat :: Word32 -> Float
wordToFloat = castWord32ToFloat
