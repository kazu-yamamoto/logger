{-# LANGUAGE CPP #-}

-- | Where the bytes actually go.
--
-- The rest of fast-logger fills its own buffer and hands it here as a raw
-- pointer, so this is deliberately one layer below 'Handle': the point of
-- 'writeRawBufferPtr2FD' is that nothing buffers the bytes a second time.
--
-- On Windows an 'FD' is a 'System.IO.Handle'.  See the note on 'openFileFD'.
module System.Log.FastLogger.FileIO (
    FD,
    closeFD,
    openFileFD,
    getStderrFD,
    getStdoutFD,
    writeRawBufferPtr2FD,
    invalidFD,
    isFDValid,
) where

import Foreign.Ptr (Ptr)
#if defined(mingw32_HOST_OS)
import qualified System.IO as SIO
#else
import GHC.IO.Device (close)
import GHC.IO.FD (openFile, stderr, stdout, writeRawBufferPtr)
import qualified GHC.IO.FD as POSIX (FD (..))
import GHC.IO.IOMode (IOMode (..))
#endif

import System.Log.FastLogger.Imports

#if defined(mingw32_HOST_OS)

-- | On Windows, a 'SIO.Handle' standing in for a file descriptor.  It is
--   flushed after every write, so the bytes stay no more buffered than
--   with a descriptor.
data FD
    = ValidFD !SIO.Handle
    | InvalidFD

-- | Opening a log file for appending.
--
-- 'GHC.IO.FD.FD' does not work under the native I\/O manager: it cannot be
-- closed there.  'SIO.openFile' gives a handle that the running I\/O manager
-- owns, whichever it is.
openFileFD :: FilePath -> IO FD
openFileFD f = ValidFD <$> SIO.openFile f SIO.AppendMode

getStdoutFD :: IO FD
getStdoutFD = return $ ValidFD SIO.stdout

getStderrFD :: IO FD
getStderrFD = return $ ValidFD SIO.stderr

-- | Only ever called for a log file, never for a standard stream.
closeFD :: FD -> IO ()
closeFD (ValidFD h) = SIO.hClose h
closeFD InvalidFD = return ()

writeRawBufferPtr2FD :: IORef FD -> Ptr Word8 -> Int -> IO Int
writeRawBufferPtr2FD fdref bf len = do
    fd <- readIORef fdref
    case fd of
        -- 'SIO.hPutBuf' writes all of it or raises; there is no short write
        -- to report back.
        ValidFD h -> do
            SIO.hPutBuf h bf len
            SIO.hFlush h
            return len
        InvalidFD -> return (-1)

invalidFD :: FD
invalidFD = InvalidFD

isFDValid :: FD -> Bool
isFDValid (ValidFD _) = True
isFDValid InvalidFD = False

#else

type FD = POSIX.FD

closeFD :: FD -> IO ()
closeFD = close

openFileFD :: FilePath -> IO FD
openFileFD f = fst <$> openFile f AppendMode False

getStderrFD :: IO FD
getStderrFD = return stderr

getStdoutFD :: IO FD
getStdoutFD = return stdout

writeRawBufferPtr2FD :: IORef FD -> Ptr Word8 -> Int -> IO Int
writeRawBufferPtr2FD fdref bf len = do
    fd <- readIORef fdref
    if isFDValid fd
        then
            fromIntegral <$> writeRawBufferPtr "write" fd bf 0 (fromIntegral len)
        else
            return (-1)

invalidFD :: POSIX.FD
invalidFD = stdout{POSIX.fdFD = -1}

isFDValid :: POSIX.FD -> Bool
isFDValid fd = POSIX.fdFD fd /= -1

#endif
