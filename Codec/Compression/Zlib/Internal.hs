{-# LANGUAGE CPP, RankNTypes, BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE Trustworthy #-}
-----------------------------------------------------------------------------
-- |
-- Copyright   :  (c) 2006-2015 Duncan Coutts
-- License     :  BSD-style
--
-- Maintainer  :  duncan@community.haskell.org
--
-- Pure and IO stream based interfaces to lower level zlib wrapper
--
-----------------------------------------------------------------------------
module Codec.Compression.Zlib.Internal (

  -- * Pure interface
  compress,
  decompress,

  -- ** [ZLIB-DBG] labelled variants
  -- | Identical to 'compress' \/ 'decompress' except that the given label is
  -- included in the one-line @[ZLIB-DBG]@ record for the operation, so the
  -- calling API can be identified in the log.
  compressTagged,
  decompressTagged,

  -- * Monadic incremental interface
  -- $incremental-compression

  -- ** Using incremental compression
  -- $using-incremental-compression

  CompressStream(..),
  compressST,
  compressIO,
  foldCompressStream,
  foldCompressStreamWithInput,

  -- ** Using incremental decompression
  -- $using-incremental-decompression

  DecompressStream(..),
  DecompressError(..),
  decompressST,
  decompressIO,
  foldDecompressStream,
  foldDecompressStreamWithInput,

  -- * The compression parameter types
  CompressParams(..),
  defaultCompressParams,
  DecompressParams(..),
  defaultDecompressParams,
  Stream.Format,
    Stream.gzipFormat,
    Stream.zlibFormat,
    Stream.rawFormat,
    Stream.gzipOrZlibFormat,
  Stream.CompressionLevel(..),
    Stream.defaultCompression,
    Stream.noCompression,
    Stream.bestSpeed,
    Stream.bestCompression,
    Stream.compressionLevel,
  Stream.Method,
    Stream.deflateMethod,
  Stream.WindowBits(..),
    Stream.defaultWindowBits,
    Stream.windowBits,
  Stream.MemoryLevel(..),
    Stream.defaultMemoryLevel,
    Stream.minMemoryLevel,
    Stream.maxMemoryLevel,
    Stream.memoryLevel,
  Stream.CompressionStrategy,
    Stream.defaultStrategy,
    Stream.filteredStrategy,
    Stream.huffmanOnlyStrategy,
    Stream.rleStrategy,
    Stream.fixedStrategy,

  ) where

import Prelude hiding (length)
import Control.Concurrent (MVar, myThreadId, newMVar, withMVar)
import Control.Monad (when)
import Control.Exception (Exception, throw, assert)
import Control.Monad.ST.Lazy hiding (stToIO)
import Control.Monad.ST.Strict (stToIO)
import qualified Control.Monad.ST.Unsafe as Unsafe (unsafeIOToST)
import GHC.Generics (Generic)
import Data.Bits (toIntegralSized, (.&.), shiftR, shiftL)
import qualified Data.ByteString.Lazy as L
import qualified Data.ByteString.Lazy.Internal as L
import qualified Data.ByteString          as S
import qualified Data.ByteString.Internal as S
import Data.IORef (IORef, newIORef, readIORef, modifyIORef', atomicModifyIORef')
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Foreign.C (CUInt)
import GHC.IO (noDuplicate)
import Numeric (showHex)
import System.IO.Unsafe (unsafePerformIO)

import qualified Codec.Compression.Zlib.Stream as Stream
import Codec.Compression.Zlib.ByteStringCompat (mkBS, withBS)
import Codec.Compression.Zlib.Stream (Stream)
import qualified Control.Exception as ForkLogE
import qualified System.IO as ForkLogIO
-- This module does @import Prelude hiding (length)@, so the emitter has to
-- reach for 'ForkLogP.length' explicitly. (Without this the fork did not even
-- typecheck, which is how it was found.)
import qualified Prelude as ForkLogP

-- | The full set of parameters for compression. The defaults are
-- 'defaultCompressParams'.
--
-- The 'compressBufferSize' is the size of the first output buffer containing
-- the compressed data. If you know an approximate upper bound on the size of
-- the compressed data then setting this parameter can save memory. The default
-- compression output buffer size is @16k@. If your estimate is wrong it does
-- not matter too much, the default buffer size will be used for the remaining
-- chunks.
--
data CompressParams = CompressParams {
  compressLevel       :: !Stream.CompressionLevel,
  compressMethod      :: !Stream.Method,
  compressWindowBits  :: !Stream.WindowBits,
  compressMemoryLevel :: !Stream.MemoryLevel,
  compressStrategy    :: !Stream.CompressionStrategy,
  compressBufferSize  :: !Int,
  compressDictionary  :: Maybe S.ByteString
  } deriving
  ( Eq       -- ^ @since 0.7.0.0
  , Ord      -- ^ @since 0.7.0.0
  , Show
  , Generic  -- ^ @since 0.7.0.0
  )

-- | The full set of parameters for decompression. The defaults are
-- 'defaultDecompressParams'.
--
-- The 'decompressBufferSize' is the size of the first output buffer,
-- containing the uncompressed data. If you know an exact or approximate upper
-- bound on the size of the decompressed data then setting this parameter can
-- save memory. The default decompression output buffer size is @32k@. If your
-- estimate is wrong it does not matter too much, the default buffer size will
-- be used for the remaining chunks.
--
-- One particular use case for setting the 'decompressBufferSize' is if you
-- know the exact size of the decompressed data and want to produce a strict
-- 'Data.ByteString.ByteString'. The compression and decompression functions
-- use lazy 'Data.ByteString.Lazy.ByteString's but if you set the
-- 'decompressBufferSize' correctly then you can generate a lazy
-- 'Data.ByteString.Lazy.ByteString' with exactly one chunk, which can be
-- converted to a strict 'Data.ByteString.ByteString' in @O(1)@ time using
-- @'Data.ByteString.concat' . 'Data.ByteString.Lazy.toChunks'@.
--
data DecompressParams = DecompressParams {
  decompressWindowBits :: !Stream.WindowBits,
  decompressBufferSize :: !Int,
  decompressDictionary :: Maybe S.ByteString,
  decompressAllMembers :: Bool
  } deriving
  ( Eq       -- ^ @since 0.7.0.0
  , Ord      -- ^ @since 0.7.0.0
  , Show
  , Generic  -- ^ @since 0.7.0.0
  )

-- | The default set of parameters for compression. This is typically used with
-- 'Codec.Compression.GZip.compressWith' or 'Codec.Compression.Zlib.compressWith'
-- with specific parameters overridden.
--
defaultCompressParams :: CompressParams
defaultCompressParams = CompressParams {
  compressLevel       = Stream.defaultCompression,
  compressMethod      = Stream.deflateMethod,
  compressWindowBits  = Stream.defaultWindowBits,
  compressMemoryLevel = Stream.defaultMemoryLevel,
  compressStrategy    = Stream.defaultStrategy,
  compressBufferSize  = cuint2int defaultCompressBufferSize,
  compressDictionary  = Nothing
}

-- | The default set of parameters for decompression. This is typically used with
-- 'Codec.Compression.GZip.decompressWith' or 'Codec.Compression.Zlib.decompressWith'
-- with specific parameters overridden.
--
defaultDecompressParams :: DecompressParams
defaultDecompressParams = DecompressParams {
  decompressWindowBits = Stream.defaultWindowBits,
  decompressBufferSize = cuint2int defaultDecompressBufferSize,
  decompressDictionary = Nothing,
  decompressAllMembers = True
}

-- | The default chunk sizes for the output of compression and decompression
-- are 16k and 32k respectively (less a small accounting overhead).
--
defaultCompressBufferSize, defaultDecompressBufferSize :: CUInt
defaultCompressBufferSize   = 16 * 1024 - int2cuint L.chunkOverhead
defaultDecompressBufferSize = 32 * 1024 - int2cuint L.chunkOverhead

-- | The unfolding of the decompression process, where you provide a sequence
-- of compressed data chunks as input and receive a sequence of uncompressed
-- data chunks as output. The process is incremental, in that the demand for
-- input and provision of output are interleaved.
--
-- To indicate the end of the input supply an empty input chunk. Note that
-- for 'Stream.gzipFormat' with the default 'decompressAllMembers' @True@ you will
-- have to do this, as the decompressor will look for any following members.
-- With 'decompressAllMembers' @False@ the decompressor knows when the data
-- ends and will produce 'DecompressStreamEnd' without you having to supply an
-- empty chunk to indicate the end of the input.
--
data DecompressStream m =

     DecompressInputRequired {
         decompressSupplyInput :: S.ByteString -> m (DecompressStream m)
       }

   | DecompressOutputAvailable {
         decompressOutput :: !S.ByteString,
         decompressNext   :: m (DecompressStream m)
       }

   -- | Includes any trailing unconsumed /input/ data.
   | DecompressStreamEnd {
         decompressUnconsumedInput :: S.ByteString
       }

   -- | An error code
   | DecompressStreamError {
         decompressStreamError :: DecompressError
       }

-- | The possible error cases when decompressing a stream.
--
-- This can be 'show'n to give a human readable error message.
--
data DecompressError =
     -- | The compressed data stream ended prematurely. This may happen if the
     -- input data stream was truncated.
     TruncatedInput

     -- | It is possible to do zlib compression with a custom dictionary. This
     -- allows slightly higher compression ratios for short files. However such
     -- compressed streams require the same dictionary when decompressing. This
     -- error is for when we encounter a compressed stream that needs a
     -- dictionary, and it's not provided.
   | DictionaryRequired

     -- | If the stream requires a dictionary and you provide one with the
     -- wrong 'Stream.DictionaryHash' then you will get this error.
   | DictionaryMismatch

     -- | If the compressed data stream is corrupted in any way then you will
     -- get this error, for example if the input data just isn't a compressed
     -- zlib data stream. In particular if the data checksum turns out to be
     -- wrong then you will get all the decompressed data but this error at the
     -- end, instead of the normal successful 'Stream.StreamEnd'.
   | DataFormatError String
  deriving
  ( Eq
  , Ord     -- ^ @since 0.7.0.0
  , Generic -- ^ @since 0.7.0.0
           )

instance Show DecompressError where
  show TruncatedInput     = modprefix "premature end of compressed data stream"
  show DictionaryRequired = modprefix "compressed data stream requires custom dictionary"
  show DictionaryMismatch = modprefix "given dictionary does not match the expected one"
  show (DataFormatError detail) = modprefix ("compressed data stream format error (" ++ detail ++ ")")

modprefix :: ShowS
modprefix = ("Codec.Compression.Zlib: " ++)

instance Exception DecompressError

-- | A fold over the 'DecompressStream' in the given monad.
--
-- One way to look at this is that it runs the stream, using callback functions
-- for the four stream events.
--
foldDecompressStream :: Monad m
                     => ((S.ByteString -> m a) -> m a)
                     -> (S.ByteString -> m a -> m a)
                     -> (S.ByteString -> m a)
                     -> (DecompressError -> m a)
                     -> DecompressStream m -> m a
foldDecompressStream input output end err = fold
  where
    fold (DecompressInputRequired next) =
      input (\x -> next x >>= fold)

    fold (DecompressOutputAvailable outchunk next) =
      output outchunk (next >>= fold)

    fold (DecompressStreamEnd inchunk) = end inchunk
    fold (DecompressStreamError derr)  = err derr

-- | A variant on 'foldCompressStream' that is pure rather than operating in a
-- monad and where the input is provided by a lazy 'L.ByteString'. So we only
-- have to deal with the output, end and error parts, making it like a foldr on
-- a list of output chunks.
--
-- For example:
--
-- > toChunks = foldDecompressStreamWithInput (:) [] throw
--
foldDecompressStreamWithInput :: (S.ByteString -> a -> a)
                              -> (L.ByteString -> a)
                              -> (DecompressError -> a)
                              -> (forall s. DecompressStream (ST s))
                              -> L.ByteString
                              -> a
foldDecompressStreamWithInput chunk end err = \s lbs ->
    runST (fold s (toLimitedChunks lbs))
  where
    fold (DecompressInputRequired next) [] =
      next S.empty >>= \strm -> fold strm []

    fold (DecompressInputRequired next) (inchunk:inchunks) =
      next inchunk >>= \s -> fold s inchunks

    fold (DecompressOutputAvailable outchunk next) inchunks = do
      r <- next >>= \s -> fold s inchunks
      return $ chunk outchunk r

    fold (DecompressStreamEnd inchunk) inchunks =
      return $ end (L.fromChunks (inchunk:inchunks))

    fold (DecompressStreamError derr) _ =
      return $ err derr


-- $incremental-compression
-- The pure 'Codec.Compression.Zlib.Internal.compress' and
-- 'Codec.Compression.Zlib.Internal.decompress' functions are streaming in the sense
-- that they can produce output without demanding all input, however they need
-- the input data stream as a lazy 'L.ByteString'. Having the input data
-- stream as a lazy 'L.ByteString' often requires using lazy I\/O which is not
-- appropriate in all circumstances.
--
-- For these cases an incremental interface is more appropriate. This interface
-- allows both incremental input and output. Chunks of input data are supplied
-- one by one (e.g. as they are obtained from an input source like a file or
-- network source). Output is also produced chunk by chunk.
--
-- The incremental input and output is managed via the 'CompressStream' and
-- 'DecompressStream' types. They represents the unfolding of the process of
-- compressing and decompressing. They operates in either the 'ST' or 'IO'
-- monads. They can be lifted into other incremental abstractions like pipes or
-- conduits, or they can be used directly in the following style.

-- $using-incremental-compression
--
-- In a loop:
--
--  * Inspect the status of the stream
--
--  * When it is 'CompressInputRequired' then you should call the action,
--    passing a chunk of input (or 'BS.empty' when no more input is available)
--    to get the next state of the stream and continue the loop.
--
--  * When it is 'CompressOutputAvailable' then do something with the given
--    chunk of output, and call the action to get the next state of the stream
--    and continue the loop.
--
--  * When it is 'CompressStreamEnd' then terminate the loop.
--
-- Note that you cannot stop as soon as you have no more input, you need to
-- carry on until all the output has been collected, i.e. until you get to
-- 'CompressStreamEnd'.
--
-- Here is an example where we get input from one file handle and send the
-- compressed output to another file handle.
--
-- > go :: Handle -> Handle -> CompressStream IO -> IO ()
-- > go inh outh (CompressInputRequired next) = do
-- >    inchunk <- BS.hGet inh 4096
-- >    go inh outh =<< next inchunk
-- > go inh outh (CompressOutputAvailable outchunk next) =
-- >    BS.hPut outh outchunk
-- >    go inh outh =<< next
-- > go _ _ CompressStreamEnd = return ()
--
-- The same can be achieved with 'foldCompressStream':
--
-- > foldCompressStream
-- >   (\next -> do inchunk <- BS.hGet inh 4096; next inchunk)
-- >   (\outchunk next -> do BS.hPut outh outchunk; next)
-- >   (return ())

-- $using-incremental-decompression
--
-- The use of 'DecompressStream' is very similar to 'CompressStream' but with
-- a few differences:
--
-- * There is the extra possibility of a 'DecompressStreamError'
--
-- * There can be extra trailing data after a compressed stream, and the
--   'DecompressStreamEnd' includes that.
--
-- Otherwise the same loop style applies, and there are fold functions.

-- | The unfolding of the compression process, where you provide a sequence
-- of uncompressed data chunks as input and receive a sequence of compressed
-- data chunks as output. The process is incremental, in that the demand for
-- input and provision of output are interleaved.
--
data CompressStream m =
     CompressInputRequired {
         compressSupplyInput :: S.ByteString -> m (CompressStream m)
       }

   | CompressOutputAvailable {
        compressOutput :: !S.ByteString,
        compressNext   :: m (CompressStream m)
      }

   | CompressStreamEnd

-- | A fold over the 'CompressStream' in the given monad.
--
-- One way to look at this is that it runs the stream, using callback functions
-- for the three stream events.
--
foldCompressStream :: Monad m
                   => ((S.ByteString -> m a) -> m a)
                   -> (S.ByteString -> m a -> m a)
                   -> m a
                   -> CompressStream m -> m a
foldCompressStream input output end = fold
  where
    fold (CompressInputRequired next) =
      input (\x -> next x >>= fold)

    fold (CompressOutputAvailable outchunk next) =
      output outchunk (next >>= fold)

    fold CompressStreamEnd =
      end

-- | A variant on 'foldCompressStream' that is pure rather than operating in a
-- monad and where the input is provided by a lazy 'L.ByteString'. So we only
-- have to deal with the output and end parts, making it just like a foldr on a
-- list of output chunks.
--
-- For example:
--
-- > toChunks = foldCompressStreamWithInput (:) []
--
foldCompressStreamWithInput :: (S.ByteString -> a -> a)
                            -> a
                            -> (forall s. CompressStream (ST s))
                            -> L.ByteString
                            -> a
foldCompressStreamWithInput chunk end = \s lbs ->
    runST (fold s (toLimitedChunks lbs))
  where
    fold (CompressInputRequired next) [] =
      next S.empty >>= \strm -> fold strm []

    fold (CompressInputRequired next) (inchunk:inchunks) =
      next inchunk >>= \s -> fold s inchunks

    fold (CompressOutputAvailable outchunk next) inchunks = do
      r <- next >>= \s -> fold s inchunks
      return $ chunk outchunk r

    fold CompressStreamEnd _inchunks =
      return end


-- | Compress a data stream provided as a lazy 'L.ByteString'.
--
-- There are no expected error conditions. All input data streams are valid. It
-- is possible for unexpected errors to occur, such as running out of memory,
-- or finding the wrong version of the zlib C library, these are thrown as
-- exceptions.
--
compress   :: Stream.Format -> CompressParams -> L.ByteString -> L.ByteString

-- | Incremental compression in the 'ST' monad. Using 'ST' makes it possible
-- to write pure /lazy/ functions while making use of incremental compression.
--
-- Chunk size must fit into t'CUInt'.
compressST :: Stream.Format -> CompressParams -> CompressStream (ST s)

-- | Incremental compression in the 'IO' monad.
--
-- Chunk size must fit into t'CUInt'.
compressIO :: Stream.Format -> CompressParams -> CompressStream IO

compress                 = compressTagged "Internal.compress"
compressST format params = compressStreamST  format params
compressIO format params = compressStreamIO  format params

-- | [ZLIB-DBG] 'compress' carrying a label for the calling API. The label,
-- the parameters actually in force and the input\/output sizes are reported
-- as a single log line when the compressed stream is fully consumed.
--
-- The returned 'L.ByteString' is byte-for-byte and chunk-for-chunk what
-- upstream 'compress' returns, and is exactly as lazy: 'dbgTap' only observes
-- a chunk at the moment the consumer pattern matches on it. If the caller
-- never forces the stream to its final 'L.Empty' - e.g. it stops early - no
-- line is emitted, which is the intended trade (a logger may lose a line; it
-- may not force something the program would not have forced).
compressTagged :: String -> Stream.Format -> CompressParams
               -> L.ByteString -> L.ByteString
compressTagged api format params input = unsafePerformIO $ do
    inRef  <- dbgNewCounter
    outRef <- dbgNewCounter
    let output = foldCompressStreamWithInput
                   L.Chunk L.Empty
                   (compressStreamST format params)
                   (dbgTap inRef (return ()) input)
    -- Nothing is forced here: the taps only observe chunks at the moment the
    -- compressor / the consumer would have forced them anyway.
    return (dbgTap outRef
                   (dbgReportCompress api format params inRef outRef)
                   output)
{-# NOINLINE compressTagged #-}

-- | Chunk size must fit into t'CUInt'.
compressStream :: Stream.Format -> CompressParams -> S.ByteString
               -> Stream (CompressStream Stream)
compressStream format (CompressParams compLevel method bits memLevel
                                strategy initChunkSize mdict) =

    \chunk -> do
      Stream.deflateInit format compLevel method bits memLevel strategy
      setDictionary mdict
      withBS chunk $ \inFPtr length ->
        if length == 0
          then fillBuffers 20   --gzip header is 20 bytes, others even smaller
          else do
            Stream.pushInputBuffer inFPtr 0 (int2cuint length)
            fillBuffers (int2cuint_capped initChunkSize)

  where
    -- we flick between two states:
    --   * where one or other buffer is empty
    --       - in which case we refill one or both
    --   * where both buffers are non-empty
    --       - in which case we compress until a buffer is empty

  fillBuffers :: CUInt -> Stream (CompressStream Stream)
  fillBuffers outChunkSize = do
#ifdef DEBUG
    Stream.consistencyCheck
#endif

    -- in this state there are two possibilities:
    --   * no output buffer space is available
    --       - in which case we must make more available
    --   * no input buffer is available
    --       - in which case we must supply more
    inputBufferEmpty <- Stream.inputBufferEmpty
    outputBufferFull <- Stream.outputBufferFull

    assert (inputBufferEmpty || outputBufferFull) $ return ()

    when outputBufferFull $ do
      outFPtr <- Stream.unsafeLiftIO (S.mallocByteString (cuint2int outChunkSize))
      Stream.pushOutputBuffer outFPtr 0 outChunkSize

    if inputBufferEmpty
      then return $ CompressInputRequired $ flip withBS $ \inFPtr length ->
           if length == 0
             then drainBuffers True
             else do
                Stream.pushInputBuffer inFPtr 0 (int2cuint length)
                drainBuffers False
      else drainBuffers False


  drainBuffers :: Bool -> Stream (CompressStream Stream)
  drainBuffers lastChunk = do

    inputBufferEmpty' <- Stream.inputBufferEmpty
    outputBufferFull' <- Stream.outputBufferFull
    assert(not outputBufferFull'
       && (lastChunk || not inputBufferEmpty')) $ return ()
    -- this invariant guarantees we can always make forward progress
    -- and that therefore a BufferError is impossible

    let flush = if lastChunk then Stream.Finish else Stream.NoFlush
    status <- Stream.deflate flush

    case status of
      Stream.Ok -> do
        outputBufferFull <- Stream.outputBufferFull
        if outputBufferFull
          then do (outFPtr, offset, length) <- Stream.popOutputBuffer
                  let chunk = mkBS outFPtr offset length
                  return $ CompressOutputAvailable chunk $ do
                    fillBuffers defaultCompressBufferSize
          else do fillBuffers defaultCompressBufferSize

      Stream.StreamEnd -> do
        inputBufferEmpty <- Stream.inputBufferEmpty
        assert inputBufferEmpty $ return ()
        outputBufferBytesAvailable <- Stream.outputBufferBytesAvailable
        if outputBufferBytesAvailable > 0
          then do (outFPtr, offset, length) <- Stream.popOutputBuffer
                  let chunk = mkBS outFPtr offset length
                  Stream.finalise
                  return $ CompressOutputAvailable chunk (return CompressStreamEnd)
          else do Stream.finalise
                  return CompressStreamEnd

      Stream.Error code msg -> case code of
        Stream.BufferError  -> fail "BufferError should be impossible!"
        Stream.NeedDict _   -> fail "NeedDict is impossible!"
        _                   -> fail msg

  -- Set the custom dictionary, if we were provided with one
  -- and if the format supports it (zlib and raw, not gzip).
  setDictionary :: Maybe S.ByteString -> Stream ()
  setDictionary (Just dict)
    | Stream.formatSupportsDictionary format = case int2cuint_safe (S.length dict) of
      Nothing ->
        fail "error when setting deflate dictionary, its length does not fit into CUInt"
      Just{} -> do
        status <- Stream.deflateSetDictionary dict
        case status of
          Stream.Ok          -> return ()
          Stream.Error _ msg -> fail msg
          _                  -> fail "error when setting deflate dictionary"
  setDictionary _ = return ()


-- | Decompress a data stream provided as a lazy 'L.ByteString'.
--
-- It will throw an exception if any error is encountered in the input data.
-- If you need more control over error handling then use one the incremental
-- versions, 'decompressST' or 'decompressIO'.
--
decompress   :: Stream.Format -> DecompressParams -> L.ByteString -> L.ByteString

-- | Incremental decompression in the 'ST' monad. Using 'ST' makes it possible
-- to write pure /lazy/ functions while making use of incremental decompression.
--
-- Chunk size must fit into t'CUInt'.
decompressST :: Stream.Format -> DecompressParams -> DecompressStream (ST s)

-- | Incremental decompression in the 'IO' monad.
--
-- Chunk size must fit into t'CUInt'.
decompressIO :: Stream.Format -> DecompressParams -> DecompressStream IO

decompress                 = decompressTagged "Internal.decompress"
decompressST format params = decompressStreamST  format params
decompressIO format params = decompressStreamIO  format params

-- | [ZLIB-DBG] 'decompress' carrying a label for the calling API. Reports a
-- single log line when the decompressed stream is fully consumed, or when the
-- stream fails (in which case the 'DecompressError' message is included and
-- the error is rethrown exactly as before).
decompressTagged :: String -> Stream.Format -> DecompressParams
                 -> L.ByteString -> L.ByteString
decompressTagged api format params input = unsafePerformIO $ do
    inRef  <- dbgNewCounter
    outRef <- dbgNewCounter
    -- Upstream passes 'throw' straight in as the error continuation. The only
    -- change is that the report runs first; 'derr' is then thrown unmodified,
    -- so a caller's 'DecompressError' handler still sees exactly what it saw
    -- before. (The instrumentation introduces no throw of its own.)
    let onError derr =
          dbgTrace (dbgReportDecompress api format params inRef outRef (Just derr))
                   (throw derr)
        output = foldDecompressStreamWithInput
                   L.Chunk (const L.Empty) onError
                   (decompressStreamST format params)
                   (dbgTap inRef (return ()) input)
    return (dbgTap outRef
                   (dbgReportDecompress api format params inRef outRef Nothing)
                   output)
{-# NOINLINE decompressTagged #-}

-- | Chunk size must fit into t'CUInt'.
decompressStream :: Stream.Format -> DecompressParams
                 -> Bool -> S.ByteString
                 -> Stream (DecompressStream Stream)
decompressStream format (DecompressParams bits initChunkSize mdict allMembers)
                 resume =

    \chunk -> do
      inputBufferEmpty <- Stream.inputBufferEmpty
      outputBufferFull <- Stream.outputBufferFull
      assert inputBufferEmpty $
        if resume then assert (format == Stream.gzipFormat && allMembers) $
                       Stream.inflateReset
                  else assert outputBufferFull $
                       Stream.inflateInit format bits
      withBS chunk $ \inFPtr length ->
        if length == 0
          then do
            -- special case to avoid demanding more input again
            -- always an error anyway
            when outputBufferFull $ do
              outFPtr <- Stream.unsafeLiftIO (S.mallocByteString 1)
              Stream.pushOutputBuffer outFPtr 0 1
            drainBuffers True
          else do
            Stream.pushInputBuffer inFPtr 0 (int2cuint length)
            -- Normally we start with no output buffer (so counts as full) but
            -- if we're resuming then we'll usually still have output buffer
            -- space available
            assert (if not resume then outputBufferFull else True) $ return ()
            if outputBufferFull
              then fillBuffers (int2cuint_capped initChunkSize)
              else drainBuffers False

  where
    -- we flick between two states:
    --   * where one or other buffer is empty
    --       - in which case we refill one or both
    --   * where both buffers are non-empty
    --       - in which case we compress until a buffer is empty

  fillBuffers :: CUInt
              -> Stream (DecompressStream Stream)
  fillBuffers outChunkSize = do
#ifdef DEBUG
    Stream.consistencyCheck
#endif

    -- in this state there are two possibilities:
    --   * no output buffer space is available
    --       - in which case we must make more available
    --   * no input buffer is available
    --       - in which case we must supply more
    inputBufferEmpty <- Stream.inputBufferEmpty
    outputBufferFull <- Stream.outputBufferFull

    assert (inputBufferEmpty || outputBufferFull) $ return ()

    when outputBufferFull $ do
      outFPtr <- Stream.unsafeLiftIO (S.mallocByteString (cuint2int outChunkSize))
      Stream.pushOutputBuffer outFPtr 0 outChunkSize

    if inputBufferEmpty
      then return $ DecompressInputRequired $ \chunk ->
           withBS chunk $ \inFPtr length ->
             if length == 0
               then drainBuffers True
               else do
                 Stream.pushInputBuffer inFPtr 0 (int2cuint length)
                 drainBuffers False
      else drainBuffers False


  drainBuffers :: Bool -> Stream (DecompressStream Stream)
  drainBuffers lastChunk = do

    inputBufferEmpty' <- Stream.inputBufferEmpty
    outputBufferFull' <- Stream.outputBufferFull
    assert(not outputBufferFull'
       && (lastChunk || not inputBufferEmpty')) $ return ()
    -- this invariant guarantees we can always make forward progress or at
    -- least if a BufferError does occur that it must be due to a premature EOF

    status <- Stream.inflate Stream.NoFlush

    case status of
      Stream.Ok -> do
        outputBufferFull <- Stream.outputBufferFull
        if outputBufferFull
          then do (outFPtr, offset, length) <- Stream.popOutputBuffer
                  let chunk = mkBS outFPtr offset length
                  return $ DecompressOutputAvailable chunk $ do
                    fillBuffers defaultDecompressBufferSize
          else do fillBuffers defaultDecompressBufferSize

      Stream.StreamEnd      -> do
        -- The decompressor tells us we're done.
        -- Note that there may be input bytes still available if the stream is
        -- embedded in some other data stream, so we return any trailing data.
        inputBufferEmpty <- Stream.inputBufferEmpty
        if inputBufferEmpty
          then do finish (DecompressStreamEnd S.empty)
          else do (inFPtr, offset, length) <- Stream.popRemainingInputBuffer
                  let inchunk = mkBS inFPtr offset length
                  finish (DecompressStreamEnd inchunk)

      Stream.Error code msg -> case code of
        Stream.BufferError  -> finish (DecompressStreamError TruncatedInput)
        Stream.NeedDict adler -> do
          err <- setDictionary adler mdict
          case err of
            Just streamErr  -> finish streamErr
            Nothing         -> drainBuffers lastChunk
        Stream.DataError    -> finish (DecompressStreamError (DataFormatError msg))
        _                   -> fail msg

  -- Note even if we end with an error we still try to flush the last chunk if
  -- there is one. The user just has to decide what they want to trust.
  finish end = do
    outputBufferBytesAvailable <- Stream.outputBufferBytesAvailable
    if outputBufferBytesAvailable > 0
      then do (outFPtr, offset, length) <- Stream.popOutputBuffer
              return (DecompressOutputAvailable (mkBS outFPtr offset length) (return end))
      else return end

  setDictionary :: Stream.DictionaryHash -> Maybe S.ByteString
                -> Stream (Maybe (DecompressStream Stream))
  setDictionary _adler Nothing =
    return $ Just (DecompressStreamError DictionaryRequired)
  setDictionary _adler (Just dict) = case int2cuint_safe (S.length dict) of
    Nothing ->
      fail "error when setting inflate dictionary, its length does not fit into CUInt"
    Just{} -> do
      status <- Stream.inflateSetDictionary dict
      case status of
        Stream.Ok -> return Nothing
        Stream.Error Stream.DataError _   ->
          return $ Just (DecompressStreamError DictionaryMismatch)
        _ -> fail "error when setting inflate dictionary"

------------------------------------------------------------------------------

mkStateST :: ST s (Stream.State s)
mkStateIO :: IO (Stream.State RealWorld)
mkStateST = strictToLazyST Stream.mkState
mkStateIO = stToIO Stream.mkState

runStreamST :: Stream a -> Stream.State s -> ST s (a, Stream.State s)
runStreamIO :: Stream a -> Stream.State RealWorld -> IO (a, Stream.State RealWorld)
runStreamST strm zstate = strictToLazyST (Unsafe.unsafeIOToST noDuplicate >> Stream.runStream strm zstate)
runStreamIO strm zstate = stToIO (Stream.runStream strm zstate)

-- | Chunk size must fit into t'CUInt'.
compressStreamIO :: Stream.Format -> CompressParams -> CompressStream IO
compressStreamIO format params =
    CompressInputRequired {
      compressSupplyInput = \chunk -> do
        zstate <- mkStateIO
        let next = compressStream format params
        (strm', zstate') <- runStreamIO (next chunk) zstate
        return (go strm' zstate')
    }
  where
    go :: CompressStream Stream -> Stream.State RealWorld -> CompressStream IO
    go (CompressInputRequired next) zstate =
      CompressInputRequired {
        compressSupplyInput = \chunk -> do
          (strm', zstate') <- runStreamIO (next chunk) zstate
          return (go strm' zstate')
      }

    go (CompressOutputAvailable chunk next) zstate =
      CompressOutputAvailable chunk $ do
        (strm', zstate') <- runStreamIO next zstate
        return (go strm' zstate')

    go CompressStreamEnd _ = CompressStreamEnd

-- | Chunk size must fit into t'CUInt'.
compressStreamST :: Stream.Format -> CompressParams -> CompressStream (ST s)
compressStreamST format params =
    CompressInputRequired {
      compressSupplyInput = \chunk -> do
        zstate <- mkStateST
        let next = compressStream format params
        (strm', zstate') <- runStreamST (next chunk) zstate
        return (go strm' zstate')
    }
  where
    go :: CompressStream Stream -> Stream.State s -> CompressStream (ST s)
    go (CompressInputRequired next) zstate =
      CompressInputRequired {
        compressSupplyInput = \chunk -> do
          (strm', zstate') <- runStreamST (next chunk) zstate
          return (go strm' zstate')
      }

    go (CompressOutputAvailable chunk next) zstate =
      CompressOutputAvailable chunk $ do
        (strm', zstate') <- runStreamST next zstate
        return (go strm' zstate')

    go CompressStreamEnd _ = CompressStreamEnd


-- | Chunk size must fit into t'CUInt'.
decompressStreamIO :: Stream.Format -> DecompressParams -> DecompressStream IO
decompressStreamIO format params =
      DecompressInputRequired $ \chunk -> do
        zstate <- mkStateIO
        let next = decompressStream format params False
        (strm', zstate') <- runStreamIO (next chunk) zstate
        go strm' zstate' (S.null chunk)
  where
    go :: DecompressStream Stream -> Stream.State RealWorld -> Bool
       -> IO (DecompressStream IO)
    go (DecompressInputRequired next) zstate !_ =
      return $ DecompressInputRequired $ \chunk -> do
        (strm', zstate') <- runStreamIO (next chunk) zstate
        go strm' zstate' (S.null chunk)

    go (DecompressOutputAvailable chunk next) zstate !eof =
      return $ DecompressOutputAvailable chunk $ do
        (strm', zstate') <- runStreamIO next zstate
        go strm' zstate' eof

    go (DecompressStreamEnd unconsumed) zstate !eof
      | format == Stream.gzipFormat
      , decompressAllMembers params
      , not eof    = tryFollowingStream unconsumed zstate
      | otherwise  = finaliseStreamEnd unconsumed zstate

    go (DecompressStreamError err) zstate !_ = finaliseStreamError err zstate

    tryFollowingStream :: S.ByteString -> Stream.State RealWorld -> IO (DecompressStream IO)
    tryFollowingStream chunk zstate = case S.length chunk of
      0 -> return $ DecompressInputRequired $ \chunk' -> case S.length chunk' of
         0 -> finaliseStreamEnd S.empty zstate
         1 | S.head chunk' /= 0x1f
           -> finaliseStreamEnd chunk' zstate
         1 -> return $ DecompressInputRequired $ \chunk'' -> case S.length chunk'' of
            0 -> finaliseStreamEnd chunk' zstate
            _ -> checkHeaderSplit (S.head chunk') chunk'' zstate
         _    -> checkHeader chunk' zstate
      1 -> return $ DecompressInputRequired $ \chunk' -> case S.length chunk' of
         0    -> finaliseStreamEnd chunk zstate
         _    -> checkHeaderSplit (S.head chunk) chunk' zstate
      _       -> checkHeader chunk zstate

    checkHeaderSplit :: Word8 -> S.ByteString -> Stream.State RealWorld -> IO (DecompressStream IO)
    checkHeaderSplit 0x1f chunk zstate
      | S.head chunk == 0x8b = do
        let resume = decompressStream format params True (S.pack [0x1f, 0x8b])
        if S.length chunk > 1
          then do
            -- have to handle the remaining data in this chunk
            (DecompressInputRequired next, zstate') <- runStreamIO resume zstate
            (strm', zstate'') <- runStreamIO (next (S.tail chunk)) zstate'
            go strm' zstate'' False
          else do
            -- subtle special case when the chunk tail is empty
            -- yay for QC tests
            (strm, zstate') <- runStreamIO resume zstate
            go strm zstate' False
    checkHeaderSplit byte chunk zstate =
        finaliseStreamEnd (S.cons byte chunk) zstate

    checkHeader :: S.ByteString -> Stream.State RealWorld -> IO (DecompressStream IO)
    checkHeader chunk zstate
      | S.index chunk 0 == 0x1f
      , S.index chunk 1 == 0x8b = do
        let resume = decompressStream format params True chunk
        (strm', zstate') <- runStreamIO resume zstate
        go strm' zstate' False
    checkHeader chunk zstate = finaliseStreamEnd chunk zstate

    finaliseStreamEnd unconsumed zstate = do
        _ <- runStreamIO Stream.finalise zstate
        return (DecompressStreamEnd unconsumed)

    finaliseStreamError err zstate = do
        _ <- runStreamIO Stream.finalise zstate
        return (DecompressStreamError err)


-- | Chunk size must fit into t'CUInt'.
decompressStreamST :: Stream.Format -> DecompressParams -> DecompressStream (ST s)
decompressStreamST format params =
      DecompressInputRequired $ \chunk -> do
        zstate <- mkStateST
        let next = decompressStream format params False
        (strm', zstate') <- runStreamST (next chunk) zstate
        go strm' zstate' (S.null chunk)
  where
    go :: DecompressStream Stream -> Stream.State s -> Bool
       -> ST s (DecompressStream (ST s))
    go (DecompressInputRequired next) zstate !_ =
      return $ DecompressInputRequired $ \chunk -> do
        (strm', zstate') <- runStreamST (next chunk) zstate
        go strm' zstate' (S.null chunk)

    go (DecompressOutputAvailable chunk next) zstate !eof =
      return $ DecompressOutputAvailable chunk $ do
        (strm', zstate') <- runStreamST next zstate
        go strm' zstate' eof

    go (DecompressStreamEnd unconsumed) zstate !eof
      | format == Stream.gzipFormat
      , decompressAllMembers params
      , not eof    = tryFollowingStream unconsumed zstate
      | otherwise  = finaliseStreamEnd unconsumed zstate

    go (DecompressStreamError err) zstate !_ = finaliseStreamError err zstate


    tryFollowingStream :: S.ByteString -> Stream.State s -> ST s (DecompressStream (ST s))
    tryFollowingStream chunk zstate =
      case S.length chunk of
      0 -> return $ DecompressInputRequired $ \chunk' -> case S.length chunk' of
         0 -> finaliseStreamEnd S.empty zstate
         1 | S.head chunk' /= 0x1f
           -> finaliseStreamEnd chunk' zstate
         1 -> return $ DecompressInputRequired $ \chunk'' -> case S.length chunk'' of
            0 -> finaliseStreamEnd chunk' zstate
            _ -> checkHeaderSplit (S.head chunk') chunk'' zstate
         _    -> checkHeader chunk' zstate
      1 -> return $ DecompressInputRequired $ \chunk' -> case S.length chunk' of
         0    -> finaliseStreamEnd chunk zstate
         _    -> checkHeaderSplit (S.head chunk) chunk' zstate
      _       -> checkHeader chunk zstate

    checkHeaderSplit :: Word8 -> S.ByteString -> Stream.State s -> ST s (DecompressStream (ST s))
    checkHeaderSplit 0x1f chunk zstate
      | S.head chunk == 0x8b = do
        let resume = decompressStream format params True (S.pack [0x1f, 0x8b])
        if S.length chunk > 1
          then do
            -- have to handle the remaining data in this chunk
            (x, zstate') <- runStreamST resume zstate
            let next = case x of
                  DecompressInputRequired n -> n
                  _ -> error "checkHeaderSplit: unexpected result of runStreamST"
            (strm', zstate'') <- runStreamST (next (S.tail chunk)) zstate'
            go strm' zstate'' False
          else do
            -- subtle special case when the chunk tail is empty
            -- yay for QC tests
            (strm, zstate') <- runStreamST resume zstate
            go strm zstate' False
    checkHeaderSplit byte chunk zstate =
        finaliseStreamEnd (S.cons byte chunk) zstate

    checkHeader :: S.ByteString -> Stream.State s -> ST s (DecompressStream (ST s))
    checkHeader chunk zstate
      | S.index chunk 0 == 0x1f
      , S.index chunk 1 == 0x8b = do
        let resume = decompressStream format params True chunk
        (strm', zstate') <- runStreamST resume zstate
        go strm' zstate' False
    checkHeader chunk zstate = finaliseStreamEnd chunk zstate

    finaliseStreamEnd unconsumed zstate = do
        _ <- runStreamST Stream.finalise zstate
        return (DecompressStreamEnd unconsumed)

    finaliseStreamError err zstate = do
        _ <- runStreamST Stream.finalise zstate
        return (DecompressStreamError err)

-- | This one should not fail on 64-bit arch.
cuint2int :: CUInt -> Int
cuint2int n = fromMaybe (error $ "cuint2int: cannot cast " ++ show n) $ toIntegralSized n

-- | This one could and will fail if chunks of ByteString are longer than 4G.
int2cuint :: Int -> CUInt
int2cuint n = fromMaybe (error $ "int2cuint: cannot cast " ++ show n) $ toIntegralSized n

int2cuint_capped :: Int -> CUInt
int2cuint_capped = fromMaybe maxBound . toIntegralSized . max 0

int2cuint_safe :: Int -> Maybe CUInt
int2cuint_safe = toIntegralSized

toLimitedChunks :: L.ByteString -> [S.ByteString]
toLimitedChunks L.Empty = []
toLimitedChunks (L.Chunk x xs) = case int2cuint_safe (S.length x) of
  Nothing -> let (y, z) = S.splitAt (cuint2int (maxBound :: CUInt)) x in
    y : toLimitedChunks (L.Chunk z xs)
  Just{} -> x : toLimitedChunks xs

------------------------------------------------------------------------------
-- [ZLIB-DBG] always-on instrumentation
--
-- Exactly one line on stdout per compress / decompress operation, emitted when
-- the (lazy) result stream is fully consumed or fails. This package is also
-- used for HTTP content-encoding, so NO payload bytes are logged: only sizes,
-- the parameters in force, and - for the zlib format only - the two byte
-- RFC 1950 header (CMF/FLG), which is what identifies the window size and
-- compression level to a strict peer.
------------------------------------------------------------------------------

-- | Master switch for @[ZLIB-DBG]@ logging. Deliberately a top-level literal
-- constant: no environment variable, no CPP flag, no runtime configuration.
zlibDbgEnabled :: Bool
zlibDbgEnabled = True

-- | Version of this package, kept in step with @zlib.cabal@ by hand. Only
-- used for the one-shot provenance banner.
zlibDbgVersion :: String
zlibDbgVersion = "0.7.1.1"

-- | Hard cap on a whole rendered log line. 'forkSafeEmitLine' forces the line
-- with 'length' before writing it, so an unbounded renderer would be a HANG,
-- not an exception; the cap makes that impossible even for an infinite string.
zlibDbgMaxLine :: Int
zlibDbgMaxLine = 4000

-- | Hard cap on any single interpolated field (the caller supplied @api@
-- label, a zlib error message, ...).
zlibDbgMaxField :: Int
zlibDbgMaxField = 200

-- | Bounded, total 'take'. Never inspects more than @n+1@ cells, so it is
-- safe on an infinite string and on a string whose tail is bottom.
dbgClip :: Int -> String -> String
dbgClip n0 = go n0
  where
    go :: Int -> String -> String
    go _ []     = []
    go n (c:cs)
      | n <= 0    = "..<clipped>"
      | otherwise = c : go (n - 1) cs

-- | One-shot cell for the provenance banner. 'atomicModifyIORef'' is
-- lock-free and never blocks, so concurrent first calls cannot deadlock and
-- exactly one of them wins the race and emits.
zlibDbgBannerShown :: IORef Bool
zlibDbgBannerShown = unsafePerformIO (newIORef False)
{-# NOINLINE zlibDbgBannerShown #-}

-- | Proof that the instrumented fork - and not Hackage @zlib@ - is what got
-- linked into the deployed binary. Emitted at most once, immediately before
-- the first @[ZLIB-DBG]@ record.
zlibDbgBanner :: IO ()
zlibDbgBanner = do
    firstTime <- atomicModifyIORef' zlibDbgBannerShown (\shown -> (True, not shown))
    when firstTime $
      forkSafeEmitLine $
           "[ZLIB-DBG] BUILD-PROVENANCE pkg=zlib version=" ++ zlibDbgVersion
        ++ " build=instrumented-fork tag=[ZLIB-DBG]"
        ++ " logger=Codec.Compression.Zlib.Internal"
        ++ " purpose=euler-api-gateway-outbound-mtls-diagnostics"

-- | Emit one @[ZLIB-DBG]@ line on stdout.
--
-- Never throws a synchronous exception: the message is rendered, escaped,
-- clipped and forced entirely inside 'forkSafeEmitLine's handler. Asynchronous
-- exceptions ('ThreadKilled', 'System.Timeout.Timeout', heap\/stack overflow)
-- are deliberately NOT swallowed - see 'forkIsAsyncException'.
zlibDbgLog :: String -> IO ()
zlibDbgLog msg
  | not zlibDbgEnabled = return ()
  | otherwise          = do
      zlibDbgBanner
      forkSafeEmitLine ("[ZLIB-DBG] " ++ msg)

-- | Run a logging action for effect only.
--
-- Synchronous failures are discarded - a logger must never change the
-- behaviour of the program it observes. Asynchronous exceptions are RETHROWN:
-- swallowing 'ThreadKilled' or 'System.Timeout.Timeout' would silently break
-- the host application's cancellation and timeout semantics (the @tls@ fork
-- runs its post-handshake probe under 'System.Timeout.timeout').
dbgSafeIO :: IO () -> IO ()
dbgSafeIO act = do
    r <- ForkLogE.try act
    case (r :: Either ForkLogE.SomeException ()) of
      Right _ -> return ()
      Left e
        | forkIsAsyncException e -> ForkLogE.throwIO e
        | otherwise              -> return ()

-- | Run a logging action when (and only when) the value is forced, then hand
-- the value back untouched. Same shape as 'Debug.Trace.trace', so it adds no
-- strictness of its own. Every logging effect in this module goes through
-- here, so every one of them is covered by 'dbgSafeIO'.
--
-- Note on the async rethrow inside 'unsafePerformIO': re-raising here turns
-- what was an asynchronous exception into a synchronous one, so GHC updates
-- this thunk with the exception instead of restoring it the way @raiseAsync@
-- would. In the (very narrow) case where the same lazy 'L.ByteString' cell is
-- later forced by a different, still-live thread, that thread would see the
-- 'ForkLogE.ThreadKilled' too. That is accepted deliberately: silently eating
-- a cancellation would break @timeout@ and @killThread@ for the whole host
-- application, which is far worse than poisoning one thunk of a value whose
-- producing thread is being torn down anyway.
dbgTrace :: IO () -> a -> a
dbgTrace act x = unsafePerformIO (dbgSafeIO act >> return x)
{-# NOINLINE dbgTrace #-}

-- | Bytes seen so far, plus the first two bytes of the stream.
data DbgCounter = DbgCounter !Int ![Word8]

dbgNewCounter :: IO (IORef DbgCounter)
dbgNewCounter = newIORef (DbgCounter 0 [])

-- Total and bounded: at most two 'Word8's are ever retained, and both are
-- forced, so the counter can neither grow nor accumulate thunks no matter how
-- many chunks go past.
dbgCount :: IORef DbgCounter -> S.ByteString -> IO ()
dbgCount ref bs = modifyIORef' ref bump
  where
    bump (DbgCounter n hd) = DbgCounter (n + S.length bs) (extend hd)

    extend hd = case hd of
      (a:b:_) -> a `seq` b `seq` [a, b]
      [a]     -> case S.unpack (S.take 1 bs) of
                   (b:_) -> a `seq` b `seq` [a, b]
                   _     -> a `seq` [a]
      _       -> case S.unpack (S.take 2 bs) of
                   (a:b:_) -> a `seq` b `seq` [a, b]
                   [a]     -> a `seq` [a]
                   _       -> []

dbgReadCounter :: IORef DbgCounter -> IO (Int, [Word8])
dbgReadCounter ref = do
    DbgCounter n hd <- readIORef ref
    return (n, hd)

-- | Lazily tee a lazy 'L.ByteString': count the bytes the consumer actually
-- demands, remember the first two, and run @atEnd@ when the consumer forces
-- past the final chunk. Chunk boundaries and laziness are preserved exactly;
-- if the stream is never fully consumed, nothing is logged.
dbgTap :: IORef DbgCounter -> IO () -> L.ByteString -> L.ByteString
dbgTap ref atEnd = go
  where
    go L.Empty        = dbgTrace atEnd L.Empty
    go (L.Chunk c cs) = dbgTrace (dbgCount ref c) (L.Chunk c (go cs))
{-# NOINLINE dbgTap #-}

dbgReportCompress :: String -> Stream.Format -> CompressParams
                  -> IORef DbgCounter -> IORef DbgCounter -> IO ()
dbgReportCompress api format params inRef outRef = do
    (inLen,  _)      <- dbgReadCounter inRef
    (outLen, outHdr) <- dbgReadCounter outRef
    tid <- myThreadId
    zlibDbgLog $ "compress api=" ++ dbgClip zlibDbgMaxField api
      ++ " fmt=" ++ dbgFormatName format
      ++ " level=" ++ dbgLevel (compressLevel params)
      ++ " method=" ++ show (compressMethod params)
      ++ dbgWindowBits format (compressWindowBits params)
      ++ " memLevel=" ++ dbgMemLevel (compressMemoryLevel params)
      ++ " strategy=" ++ show (compressStrategy params)
      ++ " dict=" ++ dbgDict (compressDictionary params)
      ++ " in=" ++ show inLen
      ++ " out=" ++ show outLen
      ++ " ratio=" ++ dbgRatio inLen outLen
      ++ dbgHeaderInfo format outHdr
      ++ " tid=" ++ show tid

dbgReportDecompress :: String -> Stream.Format -> DecompressParams
                    -> IORef DbgCounter -> IORef DbgCounter
                    -> Maybe DecompressError -> IO ()
dbgReportDecompress api format params inRef outRef merr = do
    (inLen,  inHdr) <- dbgReadCounter inRef
    (outLen, _)     <- dbgReadCounter outRef
    tid <- myThreadId
    zlibDbgLog $ "decompress api=" ++ dbgClip zlibDbgMaxField api
      ++ " fmt=" ++ dbgFormatName format
      ++ dbgWindowBits format (decompressWindowBits params)
      ++ " dict=" ++ dbgDict (decompressDictionary params)
      ++ " allMembers=" ++ show (decompressAllMembers params)
      ++ " in=" ++ show inLen
      ++ " out=" ++ show outLen
      ++ " ratio=" ++ dbgRatio inLen outLen
      ++ dbgHeaderInfo format inHdr
      ++ (case merr of
            Nothing   -> " status=ok"
            -- 'DataFormatError' carries a message that ultimately comes from
            -- the C library, so it is clipped rather than trusted.
            Just derr -> " status=error err=" ++ dbgClip zlibDbgMaxField (show derr))
      ++ " tid=" ++ show tid

dbgFormatName :: Stream.Format -> String
dbgFormatName format
  | format == Stream.zlibFormat       = "zlib"
  | format == Stream.gzipFormat       = "gzip"
  | format == Stream.rawFormat        = "raw"
  | format == Stream.gzipOrZlibFormat = "gzipOrZlib"
  | otherwise                         = "unknown"

dbgLevel :: Stream.CompressionLevel -> String
dbgLevel (Stream.CompressionLevel n) = show n

dbgMemLevel :: Stream.MemoryLevel -> String
dbgMemLevel (Stream.MemoryLevel n) = show n

-- | Both the requested window bits and the value actually handed to
-- @deflateInit2@ \/ @inflateInit2@ (the format shifts it: +16 gzip,
-- +32 auto-detect, negated for raw).
dbgWindowBits :: Stream.Format -> Stream.WindowBits -> String
dbgWindowBits format wb@(Stream.WindowBits n) =
    " windowBits=" ++ show n ++ " zWindowBits=" ++ show (dbgEffWindowBits format wb)

dbgEffWindowBits :: Stream.Format -> Stream.WindowBits -> Int
dbgEffWindowBits format (Stream.WindowBits n)
  | format == Stream.gzipFormat       = n + 16
  | format == Stream.gzipOrZlibFormat = n + 32
  | format == Stream.rawFormat        = negate n
  | otherwise                         = n

-- | Length only - dictionary bytes are never logged.
dbgDict :: Maybe S.ByteString -> String
dbgDict Nothing     = "none"
dbgDict (Just dict) = "set/" ++ show (S.length dict) ++ "B"

-- | out\/in, to three decimal places, without going via 'Double'.
-- The @inLen <= 0@ guard is what keeps 'div' \/ 'mod' total here.
dbgRatio :: Int -> Int -> String
dbgRatio inLen outLen
  | inLen <= 0 = "n/a"
  | otherwise  = show (thou `div` 1000) ++ "." ++ pad3 (thou `mod` 1000)
  where
    thou = (outLen * 1000 + inLen `div` 2) `div` inLen
    pad3 n | n < 10    = "00" ++ show n
           | n < 100   = "0"  ++ show n
           | otherwise = show n

-- | The only payload bytes ever logged: the 2 byte RFC 1950 header.
dbgHeaderInfo :: Stream.Format -> [Word8] -> String
dbgHeaderInfo format hdr
  | format == Stream.zlibFormat = dbgZlibHeader hdr
  | otherwise                   = " hdr=" ++ dbgHex hdr

dbgZlibHeader :: [Word8] -> String
dbgZlibHeader (cmf:flg:_) =
     " cmf=" ++ dbgHexByte cmf
  ++ " flg=" ++ dbgHexByte flg
  ++ " cm=" ++ show (cmf .&. 0x0f)
  ++ " cinfo=" ++ show cinfo
  -- 'shiftL' rather than '^': totality does not then depend on @cinfo >= 0@.
  ++ " win=" ++ show ((1 :: Int) `shiftL` (cinfo + 8))
  ++ " fdict=" ++ show ((flg `shiftR` 5) .&. 0x01)
  ++ " flevel=" ++ show (flg `shiftR` 6)
  ++ " hdrcheck=" ++ (if hdrWord `mod` 31 == 0 then "ok" else "BAD")
  where
    cinfo   = fromIntegral (cmf `shiftR` 4) :: Int
    hdrWord = fromIntegral cmf * 256 + fromIntegral flg :: Int
dbgZlibHeader hdr = " hdr=" ++ dbgHex hdr

dbgHex :: [Word8] -> String
dbgHex [] = "none"
dbgHex ws = unwords (map dbgHexByte ws)

dbgHexByte :: Word8 -> String
dbgHexByte w = case showHex w "" of
                 s@[_] -> '0' : s
                 s     -> s


--------------------------------------------------------------------------------
-- (fork) Total, encoding-safe line emitter.
--
-- Two faults took the application down in production; both are fixed here.
--
--   * A container with no LANG set gives stdout an ASCII encoding.  A
--     certificate subject holding a non-ASCII character -- e.g. the Hungarian
--     NetLock CA in \/etc\/ssl\/certs\/ca-bundle.crt -- then makes 'putStrLn'
--     fail /mid-write/ with @commitBuffer: invalid argument@, leaving a
--     truncated line.  'forkAsciiOnly' escapes everything outside printable
--     ASCII, so the write no longer depends on the pod's locale.
--
--   * That exception escaped the logger and propagated through the very code
--     being instrumented, killing the process.  A logger must never change the
--     behaviour of the program it observes, so every SYNCHRONOUS failure is
--     swallowed here.
--
-- Four further properties this emitter has to have, and does:
--
--   * ASYNCHRONOUS exceptions are rethrown, never swallowed.  A blanket
--     @try \@SomeException@ also catches 'ThreadKilled', 'AsyncException' and
--     'System.Timeout.Timeout'; eating those would silently break the host
--     application's @timeout@ and @killThread@ semantics.
--
--   * The line is clipped to 'zlibDbgMaxLine' characters.  The line is forced
--     with 'length' before it is written, so an unbounded renderer would be a
--     HANG rather than an exception; clipping first makes even an infinite
--     string safe.
--
--   * The line is fully rendered, escaped and forced BEFORE the stdout handle
--     is touched, and before 'forkWriteLock' is taken.  So (a) a bottom inside
--     an interpolated value cannot produce a half-written line, and (b) no user
--     thunk is ever forced while the handle or the lock is held, which is what
--     would otherwise make a re-entrant emit from inside a lazily forced value
--     deadlock.
--
--   * No single physical write exceeds @PIPE_BUF@.  A larger @write(2)@ blocks
--     inside a @safe@ foreign call where no asynchronous exception can be
--     delivered, so @timeout@ and @killThread@ stop working and the emitting
--     thread wedges for as long as the log consumer is stalled.  Long lines are
--     split into 'forkWriteChunkChars' sized chunks, serialised by
--     'forkWriteLock' - see 'forkWriteChunkChars'.
--------------------------------------------------------------------------------

-- | True for exceptions that MUST NOT be swallowed by a logger, because they
-- are the host application's control-flow, not a logging failure:
--
--   * anything wrapped in 'ForkLogE.SomeAsyncException' - which is how
--     'System.Timeout.Timeout' is delivered, and how @async@ delivers
--     cancellation;
--   * any 'ForkLogE.AsyncException' - 'ForkLogE.ThreadKilled',
--     'ForkLogE.UserInterrupt', 'ForkLogE.StackOverflow',
--     'ForkLogE.HeapOverflow'.
forkIsAsyncException :: ForkLogE.SomeException -> Bool
forkIsAsyncException e = wrapped || bare
  where
    wrapped = case ForkLogE.fromException e :: Maybe ForkLogE.SomeAsyncException of
                Just _  -> True
                Nothing -> False
    bare    = case ForkLogE.fromException e :: Maybe ForkLogE.AsyncException of
                Just _  -> True
                Nothing -> False

-- | Escape to printable ASCII. Total: 'forkHexDigit' cannot index out of
-- range, and every branch of @esc@ is covered.
--
-- Note that this also makes @length@ a DEEP force of the escaped string: to
-- produce each output cell @esc@ must inspect the corresponding input
-- character, so forcing the spine forces every character that gets printed.
forkAsciiOnly :: String -> String
forkAsciiOnly = concatMap esc
  where
    esc c
        | c == '\n' || c == '\r' || c == '\t' = " "
        | c >= ' ' && c <= '~' = [c]
        | otherwise =
            let n = fromEnum c
             in if n <= 0xFF
                    then [ '\\', 'x'
                         , forkHexDigit (n `div` 16)
                         , forkHexDigit n
                         ]
                    else
                        [ '\\'
                        , 'u'
                        , forkHexDigit (n `div` 4096)
                        , forkHexDigit (n `div` 256)
                        , forkHexDigit (n `div` 16)
                        , forkHexDigit n
                        ]

-- | Total replacement for @\"0123456789abcdef\" !! k@: @mod@ by a positive
-- divisor yields a non-negative result for every 'Int', including negatives
-- and 'minBound', and the fallthrough covers the impossible case anyway.
forkHexDigit :: Int -> Char
forkHexDigit k = case drop (k `mod` 16) "0123456789abcdef" of
    (c:_) -> c
    []    -> '?'

-- | The line writer. Deliberately taken with a lazy pattern: if this module
-- ever acquires @Strict@\/@StrictData@ (it has neither today - see the
-- @LANGUAGE@ header and @zlib.cabal@, which set only @CPP@, @RankNTypes@,
-- @BangPatterns@, @DeriveGeneric@ and @Trustworthy@), a plain binder would
-- force the message to WHNF on entry, i.e. OUTSIDE the handler below.
forkSafeEmitLine :: String -> IO ()
forkSafeEmitLine = \(~s) -> do
    r <- ForkLogE.try (forkEmitNow s)
    case (r :: Either ForkLogE.SomeException ()) of
        Right _ -> return ()
        Left e
            | forkIsAsyncException e -> ForkLogE.throwIO e
            | otherwise              -> return ()

-- | Largest number of characters handed to a single 'putStrLn'.
--
-- This is not a cosmetic limit; it is what keeps the logger cancellable.
--
-- In a container, stdout is a pipe to the log collector. @PIPE_BUF@ is 4096
-- bytes on Linux, and the kernel reports a pipe writable only once at least
-- @PIPE_BUF@ bytes are free. A @write(2)@ of no more than @PIPE_BUF@ bytes
-- therefore never blocks once @poll@ says the fd is ready: GHC does the waiting
-- in 'GHC.Conc.threadWaitWrite', an ordinary interruptible operation.
--
-- A larger write behaves completely differently. On Linux a blocking write of
-- @n > PIPE_BUF@ bytes to a pipe does not return until all @n@ bytes have been
-- transferred, so it blocks INSIDE the @safe@ foreign call to @write(2)@ that
-- GHC's threaded RTS uses for the (blocking) standard handles - and a thread
-- inside a safe foreign call cannot be delivered an asynchronous exception.
-- Neither 'System.Timeout.timeout' nor 'Control.Concurrent.killThread' can
-- rescue it. Every emit here fires from 'dbgTrace', i.e. while a request thread
-- is forcing a lazy 'L.ByteString' cell, so a stalled log consumer would wedge
-- that request thread permanently and every other thread that logs would then
-- queue behind it on the stdout handle.
--
-- 'zlibDbgMaxLine' already clips a line to 4000 characters BEFORE the
-- \"..\<clipped\>\" marker is appended, so a clipped line is a little over this
-- bound; the split below is what actually guarantees it, and it also keeps the
-- guarantee if that cap is ever raised. 4000 leaves room for the newline and
-- for 'forkContPrefix' within @PIPE_BUF@.
--
-- 'forkAsciiOnly' has already reduced the line to printable ASCII, so one
-- character is exactly one byte here whatever encoding stdout carries.
forkWriteChunkChars :: Int
forkWriteChunkChars = 4000

-- | Marks the continuation of a line that had to be split across several
-- physical writes. Keeping the @[ZLIB-DBG]@ prefix means a continuation is
-- still picked up by a grep for the tag; reassembly is concatenation after
-- dropping this prefix.
forkContPrefix :: String
forkContPrefix = "[ZLIB-DBG] (cont) "

-- | Split a fully rendered, ASCII-only line into physical writes that each stay
-- within @PIPE_BUF@. Total and terminating: the chunk size is at least 1 and
-- the input has already been clipped and forced by 'forkEmitNow'.
forkSplitForWrite :: String -> [String]
forkSplitForWrite s0 = case splitAt forkWriteChunkChars s0 of
    (hd, []) -> [hd]
    (hd, tl) -> hd : goCont tl
  where
    contChunk = max 1 (forkWriteChunkChars - ForkLogP.length forkContPrefix)
    goCont [] = []
    goCont s  = case splitAt contChunk s of
        (hd, []) -> [forkContPrefix ++ hd]
        (hd, tl) -> (forkContPrefix ++ hd) : goCont tl

-- | Serializes the chunks of one logical line.
--
-- Without it the continuations of two concurrent lines interleave. (GHC already
-- releases the stdout handle lock between the internal buffer commits of one
-- long 'putStrLn', so long lines interleave today; this makes them contiguous.)
--
-- It cannot deadlock against the instrumented code: it is private to this
-- module, nothing outside 'forkEmitNow' can take it, nothing but the stdout
-- writes runs while it is held, it is never acquired reentrantly - the line is
-- fully forced before it is taken, so a re-entrant emit from inside a lazily
-- forced value has already fired - and 'withMVar' releases it on any exception,
-- including an asynchronous one. A thread waiting here would otherwise be
-- waiting on the stdout handle's own lock.
forkWriteLock :: MVar ()
forkWriteLock = unsafePerformIO (newMVar ())
{-# NOINLINE forkWriteLock #-}

-- | Only ever called from inside 'forkSafeEmitLine's handler, so every step -
-- rendering, escaping, clipping, forcing, writing and flushing - is covered.
forkEmitNow :: String -> IO ()
forkEmitNow s = do
    let t = dbgClip zlibDbgMaxLine (forkAsciiOnly s)
    _ <- ForkLogE.evaluate (ForkLogP.length t)
    withMVar forkWriteLock $ \_ -> mapM_ forkPutChunk (forkSplitForWrite t)

-- | One physical write. The 'ForkLogIO.hFlush' per chunk is what keeps the
-- handle's own buffer from coalescing two chunks into one oversized @write(2)@.
forkPutChunk :: String -> IO ()
forkPutChunk c = do
    putStrLn c
    ForkLogIO.hFlush ForkLogIO.stdout
