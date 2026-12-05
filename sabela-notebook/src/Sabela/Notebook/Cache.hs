{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The kernel half of Sabela's persistent cell cache.

A cell marked @-- cache: persist@ has the values it binds written to disk
after it runs, and on a later replay (a kernel restart, a compile @:load@)
Sabela binds them straight back instead of running the cell again. The server
decides when; this module does the in-kernel work it asks for:

* 'store' encodes a finished cell's values into the directory it is given,
  on the main GHCi thread, so a Stop interrupts it like any other statement;
* 'restore' binds one value back, taking its type from the cell's own
  source (the second argument is never run on a hit), and refuses a value
  whose recorded type differs from the one the cell now gives it;
* 'prefetch' decodes the values a replay is about to restore on background
  threads, a few at a time, so restoring them later only waits for its own.

Nothing here prints to the cell's output: a failed restore raises
'cacheMiss', which the server turns into a normal run of the cell.
-}
module Sabela.Notebook.Cache (
    -- * Codecs
    CellCodec (..),

    -- * Storing and restoring
    Slot,
    slot,
    store,
    restore,
    cacheMiss,
    cacheMissTag,

    -- * Prefetching
    registerRawDecoder,
    prefetch,
    discardPrefetched,
) where

import Control.Concurrent (forkIO, getNumCapabilities)
import Control.Concurrent.MVar (
    MVar,
    newEmptyMVar,
    putMVar,
    readMVar,
 )
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (
    ErrorCall (..),
    SomeException,
    bracket_,
    evaluate,
    throwIO,
    try,
 )
import Control.Monad (forM_, void, when)
import Data.Binary (Binary, decodeOrFail, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Typeable (Typeable, typeRep)
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.RTS.Flags (GCFlags (..), getGCFlags)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import System.IO.Unsafe (unsafePerformIO)

{- | How a value goes to disk and comes back. The default goes through
'Binary', so any type with a 'Binary' instance needs only an empty instance
declaration; a data frame overrides it with Parquet.
-}
class (Typeable a) => CellCodec a where
    -- | The on-disk format; also the file extension and the prefetcher to use.
    codecName :: Proxy a -> String
    codecName _ = "bin"

    -- | Write the value, forcing it fully.
    encodeTo :: FilePath -> a -> IO ()
    default encodeTo :: (Binary a) => FilePath -> a -> IO ()
    encodeTo path v = BL.writeFile path (encode v)

    -- | Read a value back.
    decodeFrom :: FilePath -> IO a
    default decodeFrom :: (Binary a) => FilePath -> IO a
    decodeFrom path = BS.readFile path >>= either throwIO pure . decodeBytes

    -- | Turn a payload 'prefetch' already read into a value.
    fromRaw :: Dynamic -> Maybe a
    default fromRaw :: (Binary a) => Dynamic -> Maybe a
    fromRaw d = fromDynamic d >>= either (const Nothing) Just . decodeBytes

    -- | Whether what was written reads back as the same value, as far as cheaply checkable.
    roundTrips :: FilePath -> a -> IO Bool
    roundTrips _ _ = pure True

decodeBytes :: (Binary a) => BS.ByteString -> Either ErrorCall a
decodeBytes bs = case decodeOrFail (BL.fromStrict bs) of
    Right (rest, _, v) | BL.null rest -> Right v
    Right _ -> Left (ErrorCall "trailing bytes")
    Left (_, _, msg) -> Left (ErrorCall msg)

instance CellCodec ()
instance CellCodec Bool
instance CellCodec Char
instance CellCodec Int
instance CellCodec Int8
instance CellCodec Int16
instance CellCodec Int32
instance CellCodec Int64
instance CellCodec Word
instance CellCodec Word8
instance CellCodec Word16
instance CellCodec Word32
instance CellCodec Word64
instance CellCodec Integer
instance CellCodec Float
instance CellCodec Double
instance CellCodec Ordering
instance CellCodec T.Text where
    encodeTo path = BL.writeFile path . encode . T.unpack
    decodeFrom path = T.pack <$> decodeFrom path
    fromRaw d = T.pack <$> fromRaw d
instance CellCodec BS.ByteString
instance CellCodec BL.ByteString
instance (Binary a, Typeable a) => CellCodec [a]
instance (Binary a, Typeable a) => CellCodec (Maybe a)
instance (Binary a, Binary b, Typeable a, Typeable b) => CellCodec (Either a b)
instance (Binary a, Binary b, Typeable a, Typeable b) => CellCodec (a, b)
instance (Binary a, Binary b, Binary c, Typeable a, Typeable b, Typeable c) => CellCodec (a, b, c)
instance (Binary k, Binary v, Ord k, Typeable k, Typeable v) => CellCodec (M.Map k v)
instance (Binary a, Ord a, Typeable a) => CellCodec (Set.Set a)
instance (Binary a, Typeable a) => CellCodec (IM.IntMap a)

-- | One value a cell bound, under the slot name the server gave it.
data Slot = forall a. (CellCodec a) => Slot String a

slot :: (CellCodec a) => String -> a -> Slot
slot = Slot

{- | Write each slot to @dir/<slot>.<codec>@ and report it on a line of its own,
which the server reads back (the statement's output is never shown):

> <!-- SABELA-CACHE-SLOT v0 parquet ok DataFrame -->

The status is @ok@, or @mismatch@ when the value did not read back the same.
-}
store :: FilePath -> [Slot] -> IO ()
store dir slots = forM_ slots $ \(Slot name v) -> do
    let codec = codecName (proxyOf v)
        path = dir ++ "/" ++ name ++ "." ++ codec
    encodeTo path v
    ok <- roundTrips path v
    putStrLn
        ( "<!-- SABELA-CACHE-SLOT "
            ++ name
            ++ " "
            ++ codec
            ++ (if ok then " ok " else " mismatch ")
            ++ show (typeRep (proxyOf v))
            ++ " -->"
        )
  where
    proxyOf :: a -> Proxy a
    proxyOf _ = Proxy

{- | Bind a stored value back. @expected@ is the type the value had when it was
stored; the type it gets now comes from @_witness@ (the cell's own code, never
run here), so a cell whose type has since changed misses instead of
misreading bytes.
-}
restore :: forall a. (CellCodec a) => FilePath -> String -> IO a -> IO a
restore path expected _witness = do
    when (show (typeRep (Proxy :: Proxy a)) /= expected) (cacheMiss path)
    pre <- takePrefetched path
    fromPrefetch <- case pre of
        Nothing -> pure Nothing
        Just var -> either (const Nothing) fromRaw <$> readMVar var
    case fromPrefetch of
        Just v -> pure v
        Nothing -> do
            r <- try (decodeFrom path >>= evaluate)
            either (\(_ :: SomeException) -> cacheMiss path) pure r

-- | The text a failed restore raises, which the server looks for.
cacheMissTag :: String
cacheMissTag = "SABELA_CACHE_MISS"

cacheMiss :: FilePath -> IO b
cacheMiss path = throwIO (ErrorCall (cacheMissTag ++ " " ++ path))

-- Prefetching ---------------------------------------------------------------

{-# NOINLINE rawDecoders #-}
rawDecoders :: IORef (M.Map String (FilePath -> IO Dynamic))
rawDecoders =
    unsafePerformIO (newIORef (M.singleton "bin" (fmap toDyn . BS.readFile)))

{-# NOINLINE prefetched #-}
prefetched :: IORef (M.Map FilePath (MVar (Either SomeException Dynamic)))
prefetched = unsafePerformIO (newIORef M.empty)

{- | Teach the prefetcher a format: how to read a file of it without knowing the
value's type yet. Display blocks for optional packages register theirs.
-}
registerRawDecoder :: String -> (FilePath -> IO Dynamic) -> IO ()
registerRawDecoder codec dec =
    atomicModifyIORef' rawDecoders (\m -> (M.insert codec dec m, ()))

{- | Start reading these files — (path, codec, size in bytes) — on background
threads and return at once. Parquet reads are already parallel inside, so at
most two run together; plain reads get one thread per capability. A file is
left for 'restore' to read itself when its format has no decoder, or when it
would not fit in the heap that is left.
-}
prefetch :: [(FilePath, String, Int)] -> IO ()
prefetch items = do
    decoders <- readIORef rawDecoders
    caps <- getNumCapabilities
    heavy <- newQSem 2
    light <- newQSem (max 1 caps)
    room <- headroom
    let go _ [] = pure ()
        go budget ((path, codec, size) : rest) = case M.lookup codec decoders of
            Just dec | fits budget size -> do
                var <- newEmptyMVar
                atomicModifyIORef' prefetched (\m -> (M.insert path var m, ()))
                let sem = if codec == "bin" then light else heavy
                void (forkIO (worker sem dec path var))
                go (fmap (subtract (3 * size)) budget) rest
            _ -> go budget rest
    go room items
  where
    fits budget size = maybe True (>= 3 * size) budget

worker ::
    QSem -> (FilePath -> IO Dynamic) -> FilePath -> MVar (Either SomeException Dynamic) -> IO ()
worker sem dec path var =
    bracket_ (waitQSem sem) (signalQSem sem) $
        try (dec path >>= evaluate) >>= putMVar var

{- | Heap still free under the @-M@ cap, when the RTS reports one; decoding
needs a few times a file's size while it runs.
-}
headroom :: IO (Maybe Int)
headroom = do
    flags <- getGCFlags
    let cap = fromIntegral (maxHeapSize flags) * 4096
    enabled <- getRTSStatsEnabled
    if cap == 0 || not enabled
        then pure Nothing
        else do
            stats <- getRTSStats
            let live = fromIntegral (gcdetails_live_bytes (gc stats))
            pure (Just (max 0 (cap - live)))

takePrefetched :: FilePath -> IO (Maybe (MVar (Either SomeException Dynamic)))
takePrefetched path =
    atomicModifyIORef' prefetched (\m -> (M.delete path m, M.lookup path m))

-- | Drop prefetched values no cell restored, so they can be collected.
discardPrefetched :: IO ()
discardPrefetched = atomicModifyIORef' prefetched (const (M.empty, ()))
