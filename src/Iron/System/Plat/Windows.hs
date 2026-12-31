{-# LANGUAGE PatternSynonyms #-}

-- | Windows: a Win32 window scaled by GDI, and waveOut sound.
module Iron.System.Plat.Windows (openWindow) where

import Control.Monad
import Data.Bits
import Data.IORef
import Data.Int
import Data.Word
import Foreign hiding (void)
import Foreign.C
import Iron.Draw.Pixels (screenH, screenW)
import Iron.Rules.Input
import Iron.System.Audio (sampleRate)
import Iron.System.Memory
import Iron.System.Plat
import System.Directory
import System.Exit
import System.FilePath

type Handle' = Ptr ()

type WndProc = Handle' -> Word32 -> WordPtr -> IntPtr -> IO IntPtr

foreign import ccall "wrapper" onMessage :: WndProc -> IO (FunPtr WndProc)

-- Calls that can run the window procedure must be safe.

foreign import ccall safe "DefWindowProcW" defWindowProc :: WndProc

foreign import ccall unsafe "GetModuleHandleW" getModuleHandle :: CWString -> IO Handle'

foreign import ccall unsafe "SetProcessDPIAware" setProcessDPIAware :: IO CInt

foreign import ccall unsafe "LoadCursorW" loadCursor :: Handle' -> Ptr () -> IO Handle'

foreign import ccall unsafe "LoadIconW" loadIcon :: Handle' -> Ptr () -> IO Handle'

foreign import ccall unsafe "RegisterClassW" registerClass :: Ptr () -> IO Word16

foreign import ccall unsafe "SystemParametersInfoW" systemParametersInfo :: Word32 -> Word32 -> Ptr Int32 -> Word32 -> IO CInt

foreign import ccall unsafe "AdjustWindowRect" adjustWindowRect :: Ptr Int32 -> Word32 -> CInt -> IO CInt

foreign import ccall safe "CreateWindowExW" createWindow
  :: Word32 -> CWString -> CWString -> Word32 -> CInt -> CInt -> CInt -> CInt -> Handle' -> Handle' -> Handle' -> Ptr () -> IO Handle'

foreign import ccall safe "ShowWindow" showWindow :: Handle' -> CInt -> IO CInt

foreign import ccall safe "SetForegroundWindow" setForegroundWindow :: Handle' -> IO CInt

foreign import ccall safe "PeekMessageW" peekMessage :: Ptr () -> Handle' -> Word32 -> Word32 -> Word32 -> IO CInt

foreign import ccall safe "TranslateMessage" translateMessage :: Ptr () -> IO CInt

foreign import ccall safe "DispatchMessageW" dispatchMessage :: Ptr () -> IO IntPtr

foreign import ccall unsafe "GetClientRect" getClientRect :: Handle' -> Ptr Int32 -> IO CInt

foreign import ccall unsafe "GetCursorPos" getCursorPos :: Ptr Int32 -> IO CInt

foreign import ccall unsafe "ScreenToClient" screenToClient :: Handle' -> Ptr Int32 -> IO CInt

foreign import ccall safe "SetCapture" setCapture :: Handle' -> IO Handle'

foreign import ccall safe "ReleaseCapture" releaseCapture :: IO CInt

foreign import ccall unsafe "GetDC" getDC :: Handle' -> IO Handle'

foreign import ccall unsafe "ReleaseDC" releaseDC :: Handle' -> Handle' -> IO CInt

foreign import ccall safe "BeginPaint" beginPaint :: Handle' -> Ptr () -> IO Handle'

foreign import ccall safe "EndPaint" endPaint :: Handle' -> Ptr () -> IO CInt

foreign import ccall unsafe "GetStockObject" getStockObject :: CInt -> IO Handle'

foreign import ccall unsafe "FillRect" fillRect :: Handle' -> Ptr Int32 -> Handle' -> IO CInt

foreign import ccall unsafe "SetStretchBltMode" setStretchBltMode :: Handle' -> CInt -> IO CInt

foreign import ccall unsafe "StretchDIBits" stretchDIBits
  :: Handle' -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> Ptr Word32 -> Ptr () -> Word32 -> Word32 -> IO CInt

foreign import ccall unsafe "GetWindowLongW" getWindowLong :: Handle' -> CInt -> IO Int32

foreign import ccall safe "SetWindowLongW" setWindowLong :: Handle' -> CInt -> Int32 -> IO Int32

foreign import ccall safe "SetWindowPos" setWindowPos :: Handle' -> Handle' -> CInt -> CInt -> CInt -> CInt -> Word32 -> IO CInt

foreign import ccall unsafe "GetWindowPlacement" getWindowPlacement :: Handle' -> Ptr () -> IO CInt

foreign import ccall safe "SetWindowPlacement" setWindowPlacement :: Handle' -> Ptr () -> IO CInt

foreign import ccall unsafe "MonitorFromWindow" monitorFromWindow :: Handle' -> Word32 -> IO Handle'

foreign import ccall unsafe "GetMonitorInfoW" getMonitorInfo :: Handle' -> Ptr () -> IO CInt

foreign import ccall unsafe "Sleep" sleepMs :: Word32 -> IO ()

foreign import ccall unsafe "timeBeginPeriod" timeBeginPeriod :: Word32 -> IO Word32

foreign import ccall unsafe "GetTickCount" getTickCount :: IO Word32

foreign import ccall unsafe "GetCurrentProcessId" getCurrentProcessId :: IO Word32

foreign import ccall safe "waveOutOpen" waveOutOpen :: Ptr Handle' -> Word32 -> Ptr () -> WordPtr -> WordPtr -> Word32 -> IO Word32

foreign import ccall safe "waveOutPrepareHeader" waveOutPrepareHeader :: Handle' -> Ptr () -> Word32 -> IO Word32

foreign import ccall safe "waveOutWrite" waveOutWrite :: Handle' -> Ptr () -> Word32 -> IO Word32

-- Structures and constants from the Windows SDK, for 64-bit programs ---------------

-- | @WAVEFORMATEX@: the shape of the sound.
data WaveFormat

waveFormat :: Struct WaveFormat
waveFormat = struct 20

wfTag, wfChannels, wfBlockAlign, wfBits :: Field WaveFormat Word16
wfTag = field waveFormat 0
wfChannels = field waveFormat 2
wfBlockAlign = field waveFormat 12
wfBits = field waveFormat 14

wfRate, wfBytesPerSecond :: Field WaveFormat Word32
wfRate = field waveFormat 4
wfBytesPerSecond = field waveFormat 8

-- | @WAVEHDR@: one buffer of sound on its way to the device.
data WaveHeader

waveHeader :: Struct WaveHeader
waveHeader = struct 48

whData :: Field WaveHeader (Ptr Int16)
whData = field waveHeader 0

whLength, whFlags :: Field WaveHeader Word32
whLength = field waveHeader 8
whFlags = field waveHeader 24

-- | @BITMAPINFO@: how the frame is laid out in memory.
data BitmapInfo

bitmapInfo :: Struct BitmapInfo
bitmapInfo = struct 44

biSize :: Field BitmapInfo Word32
biSize = field bitmapInfo 0

biWidth, biHeight :: Field BitmapInfo Int32
biWidth = field bitmapInfo 4
biHeight = field bitmapInfo 8

biPlanes, biBitCount :: Field BitmapInfo Word16
biPlanes = field bitmapInfo 12
biBitCount = field bitmapInfo 14

-- | @WNDCLASSW@: what kind of window this is.
data WindowClass

windowClass :: Struct WindowClass
windowClass = struct 72

wcProc :: Field WindowClass (FunPtr WndProc)
wcProc = field windowClass 8

wcInstance, wcIcon, wcCursor :: Field WindowClass Handle'
wcInstance = field windowClass 24
wcIcon = field windowClass 32
wcCursor = field windowClass 40

wcName :: Field WindowClass CWString
wcName = field windowClass 64

-- | @MINMAXINFO@: Windows asks how small the window may get.
data MinMax

mmMinWidth, mmMinHeight :: Field MinMax Int32
mmMinWidth = field (struct 40) 24
mmMinHeight = field (struct 40) 28

-- | @MONITORINFO@: the monitor's edges, in the order left, top, right, bottom.
data MonitorInfo

monitorInfo :: Struct MonitorInfo
monitorInfo = struct 40

miSize :: Field MonitorInfo Word32
miSize = field monitorInfo 0

miEdge :: Int -> Field MonitorInfo Int32
miEdge n = field monitorInfo (4 + n * 4)

-- | @WINDOWPLACEMENT@: where the window goes back to after full screen.
data Placement

windowPlacement :: Struct Placement
windowPlacement = struct 44

wpSize :: Field Placement Word32
wpSize = field windowPlacement 0

pattern WM_ACTIVATE, WM_PAINT, WM_CLOSE, WM_ERASEBKGND, WM_GETMINMAXINFO, WM_KEYDOWN, WM_KEYUP, WM_SYSKEYDOWN, WM_SYSKEYUP :: Word32
pattern WM_ACTIVATE = 0x0006
pattern WM_PAINT = 0x000f
pattern WM_CLOSE = 0x0010
pattern WM_ERASEBKGND = 0x0014
pattern WM_GETMINMAXINFO = 0x0024
pattern WM_KEYDOWN = 0x0100
pattern WM_KEYUP = 0x0101
pattern WM_SYSKEYDOWN = 0x0104
pattern WM_SYSKEYUP = 0x0105

pattern WM_LBUTTONDOWN, WM_LBUTTONUP, WM_RBUTTONDOWN, WM_RBUTTONUP, WM_MOUSEWHEEL :: Word32
pattern WM_LBUTTONDOWN = 0x0201
pattern WM_LBUTTONUP = 0x0202
pattern WM_RBUTTONDOWN = 0x0204
pattern WM_RBUTTONUP = 0x0205
pattern WM_MOUSEWHEEL = 0x020a

-- Sound -------------------------------------------------------------------------

-- | Samples in one sound buffer, and how many take turns.
bufferLen, bufferCount :: Int
bufferLen = 441
bufferCount = 6

-- | Opens the sound device, or gives a silent one.
openAudio :: IO (IO Int, Ptr Int16 -> Int -> IO ())
openAudio = do
  out <- with0 waveFormat $ \f -> alloca $ \p -> do
    set f wfTag 1 -- PCM
    set f wfChannels 1
    set f wfRate (fromIntegral sampleRate)
    set f wfBytesPerSecond (fromIntegral (sampleRate * 2))
    set f wfBlockAlign 2
    set f wfBits 16
    r <- waveOutOpen p maxBound (castPtr f) 0 0 0
    if r == 0 then peek p else pure nullPtr
  headers <- replicateM bufferCount (new0 waveHeader)
  let header k = headers !! k
      flags k = get (header k) whFlags
      setFlags k = set (header k) whFlags
      -- bit 0 is set by Windows when a buffer has been played
      finished k = (`testBit` 0) <$> flags k
      size = structSize waveHeader
  when (out /= nullPtr) $ forM_ [0 .. bufferCount - 1] $ \k -> do
    pcm <- mallocBytes (bufferLen * 2)
    set (header k) whData pcm
    set (header k) whLength (fromIntegral (bufferLen * 2))
    _ <- waveOutPrepareHeader out (castPtr (header k)) size
    flags k >>= setFlags k . (.|. 1)
  turn <- newIORef 0
  let need
        | out == nullPtr = pure 0
        | otherwise = do
            busy <- length . filter not <$> mapM finished [0 .. bufferCount - 1]
            next <- readIORef turn >>= finished
            pure (if next && busy < bufferCount - 1 then bufferLen else 0)
      push p n = do
        k <- readIORef turn
        to <- get (header k) whData
        copyArray to p (min n bufferLen)
        flags k >>= setFlags k . (`clearBit` 0)
        r <- waveOutWrite out (castPtr (header k)) size
        when (r /= 0) $ flags k >>= setFlags k . (.|. 1)
        writeIORef turn ((k + 1) `rem` bufferCount)
  pure (need, push)

overlapped :: Word32
overlapped = 0x00cf0000

openWindow :: IO Plat
openWindow = do
  _ <- setProcessDPIAware
  keys <- newKeys
  quit <- newIORef False
  active <- newIORef True
  shown <- mallocBytes (screenW * screenH * 4) :: IO (Ptr Word32)
  fillBytes shown 0 (screenW * screenH * 4)
  info <- new0 bitmapInfo
  set info biSize 40
  set info biWidth (fromIntegral screenW)
  set info biHeight (negate (fromIntegral screenH)) -- top row first
  set info biPlanes 1
  set info biBitCount 32
  black <- getStockObject 4
  let client wnd = allocaArray 4 $ \r -> do
        _ <- getClientRect wnd r
        (\w h -> (fromIntegral w, fromIntegral h)) <$> peekElemOff r 2 <*> peekElemOff r 3 :: IO (Int, Int)
      paint wnd dc = do
        (cw, ch) <- client wnd
        let (x, y, w, h) = fit cw ch
            c = fromIntegral :: Int -> CInt
        forM_ [(0, 0, cw, y), (0, y + h, cw, ch), (0, y, x, y + h), (x + w, y, cw, y + h)] $ \(a, b, d, e) ->
          when (d > a && e > b) $ withArray (map fromIntegral [a, b, d, e]) $ \r -> void (fillRect dc r black)
        _ <- setStretchBltMode dc 3
        void $ stretchDIBits dc (c x) (c y) (c w) (c h) 0 0 (c screenW) (c screenH) shown (castPtr info) 0 0x00cc0020
      key code = keyEvent keys (keyCode (fromIntegral code))
      proc wnd m w l = case m of
        WM_CLOSE -> 0 <$ writeIORef quit True
        WM_KEYDOWN -> 0 <$ unless (testBit l 30) (key w True)
        WM_KEYUP -> 0 <$ key w False
        WM_SYSKEYDOWN | w /= 0x73 -> 0 <$ unless (testBit l 30) (key w True) -- system keys, but not Alt+F4
        WM_SYSKEYUP -> 0 <$ key w False
        WM_LBUTTONDOWN -> setCapture wnd >> 0 <$ keyEvent keys (Just kMouse) True
        WM_LBUTTONUP -> releaseCapture >> 0 <$ keyEvent keys (Just kMouse) False
        WM_RBUTTONDOWN -> 0 <$ keyEvent keys (Just kMouseRight) True
        WM_RBUTTONUP -> 0 <$ keyEvent keys (Just kMouseRight) False
        WM_MOUSEWHEEL -> 0 <$ setWheel keys (if (fromIntegral (w `shiftR` 16) :: Int16) > 0 then 1 else -1)
        WM_ACTIVATE -> do
          let on = w .&. 0xffff /= 0
          writeIORef active on
          0 <$ unless on (releaseAll keys)
        WM_ERASEBKGND -> pure 1 -- nothing to erase
        WM_PAINT -> allocaBytes 72 $ \ps -> do
          dc <- beginPaint wnd ps
          paint wnd dc
          0 <$ endPaint wnd ps
        WM_GETMINMAXINFO -> do
          let p = intPtrToPtr l
          set p mmMinWidth 660
          0 <$ set p mmMinHeight 400
        _ -> defWindowProc wnd m w l
  callback <- onMessage proc
  inst <- getModuleHandle nullPtr
  className <- newCWString "IronMeridian"
  title <- newCWString "Iron Meridian"
  cursor <- loadCursor nullPtr (nullPtr `plusPtr` 32512)
  icon <- loadIcon inst (nullPtr `plusPtr` 1)
  registered <- with0 windowClass $ \c -> do
    set c wcProc callback
    set c wcInstance inst
    set c wcIcon icon
    set c wcCursor cursor
    set c wcName className
    registerClass (castPtr c)
  when (registered == 0) exitFailure
  -- the largest whole multiple that fits the desktop
  area <- withArray [0, 0, 1280, 720] $ \r -> systemParametersInfo 0x30 0 r 0 >> peekArray 4 r
  let (left, top, wide, tall) = case map fromIntegral area of
        [a, b, c, d] -> (a, b, c - a, d - b)
        _ -> (0, 0, 1280, 720) :: (Int, Int, Int, Int)
      scale = last (1 : [k | k <- [2 .. 12], k * screenW + 20 <= wide, k * screenH + 50 <= tall])
  outer <- withArray [0, 0, fromIntegral (screenW * scale), fromIntegral (screenH * scale)] $ \r -> adjustWindowRect r overlapped 0 >> peekArray 4 r
  let (w0, h0) = case map fromIntegral outer of
        [a, b, c, d] -> (c - a, d - b)
        _ -> (screenW, screenH) :: (Int, Int)
      cint = fromIntegral :: Int -> CInt
  wnd <-
    createWindow 0 className title overlapped (cint (left + (wide - w0) `quot` 2)) (cint (top + (tall - h0) `quot` 2)) (cint w0) (cint h0) nullPtr nullPtr inst nullPtr
  when (wnd == nullPtr) exitFailure
  _ <- showWindow wnd 5
  _ <- setForegroundWindow wnd
  (need, push) <- openAudio
  _ <- timeBeginPeriod 1
  pace <- newPacer (\us -> sleepMs (fromIntegral (us `quot` 1000)))
  over <- frameLimit
  message <- mallocBytes 48
  placement <- new0 windowPlacement
  set placement wpSize (structSize windowPlacement)
  folder <- getXdgDirectory XdgData "IronMeridianHaskell"
  bot <- envInt "IRON_BOT" 0
  let messages = do
        more <- peekMessage message nullPtr 0 0 1
        when (more /= 0) $ translateMessage message >> dispatchMessage message >> messages
      pointer = withArray [0, 0] $ \p -> do
        ok <- getCursorPos p
        ok' <- screenToClient wnd p
        (cw, ch) <- client wnd
        when (ok /= 0 && ok' /= 0 && cw > 0 && ch > 0) $ do
          x <- fromIntegral <$> peek p
          y <- fromIntegral <$> peekElemOff p 1
          setMouse keys x y cw ch
          on <- readIORef active
          when (not on || x < 0 || y < 0 || x >= cw || y >= ch) $ mouseOut keys
      poll = do
        messages
        pointer
        s <- snapshot keys
        pace
        stop <- (||) <$> readIORef quit <*> over
        pure (if stop then Nothing else Just s)
      present p = do
        copyArray shown p (screenW * screenH)
        dc <- getDC wnd
        paint wnd dc
        void (releaseDC wnd dc)
      toggle = do
        style <- getWindowLong wnd (-16)
        if style .&. fromIntegral overlapped /= 0
          then with0 monitorInfo $ \mi -> do
            set mi miSize (structSize monitorInfo)
            kept <- getWindowPlacement wnd (castPtr placement)
            found <- monitorFromWindow wnd 1 >>= (`getMonitorInfo` castPtr mi)
            when (kept /= 0 && found /= 0) $ do
              a <- get mi (miEdge 0)
              b <- get mi (miEdge 1)
              c <- get mi (miEdge 2)
              d <- get mi (miEdge 3)
              _ <- setWindowLong wnd (-16) (style .&. complement (fromIntegral overlapped))
              void $ setWindowPos wnd nullPtr (fromIntegral a) (fromIntegral b) (fromIntegral (c - a)) (fromIntegral (d - b)) 0x0220
          else do
            _ <- setWindowLong wnd (-16) (style .|. fromIntegral overlapped)
            _ <- setWindowPlacement wnd (castPtr placement)
            void $ setWindowPos wnd nullPtr 0 0 0 0 0x0227
  pure
    Plat
      { platPoll = poll
      , platPresent = present
      , platAudioNeed = need
      , platAudioPush = push
      , platSeed = do
          t <- getTickCount
          pid <- getCurrentProcessId
          fromIntegral <$> envInt "IRON_SEED" (fromIntegral (t `xor` (pid `shiftL` 16)))
      , platToggleFull = toggle
      , platSave = if bot > 0 then const (pure True) else fileSave (folder </> "save.dat")
      , platLoad = fileLoad (folder </> "save.dat")
      , platBot = pure bot
      , platNote = noteTo (pure "")
      }

-- | The game's key for a Windows virtual key.
keyCode :: Int -> Maybe Key
keyCode v
  | v >= 0x30 && v <= 0x39 = Just (digit (v - 0x30))
  | v >= 0x41 && v <= 0x5a = Just (letter (toEnum v))
  | otherwise =
      lookup v
        [ (0x26, kUp), (0x28, kDown), (0x25, kLeft), (0x27, kRight), (0x20, kSpace), (0x0d, kEnter), (0x1b, kEsc), (0x09, kTab)
        , (0x10, kShift), (0x11, kCtrl), (0x7a, kF11)
        ]
