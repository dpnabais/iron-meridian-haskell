{-# LANGUAGE PatternSynonyms #-}

-- | Linux: an X11 window (also under XWayland) and ALSA sound, both opened at run time so that the
-- program starts without either library being linked in.
--
-- Sound goes to the ALSA device called "default". On a desktop running PipeWire or PulseAudio that
-- name leads to their mixer, so this is an ordinary client of the system's sound, like any other.
--
-- Both libraries are asked for by the version number that marks a stable interface (@.so.6@ and
-- @.so.2@), which distributions keep across upgrades.
module Iron.System.Plat.Linux (openWindow) where

import Control.Exception
import Control.Monad
import Data.Bits
import Data.IORef
import Data.Int
import Data.Word
import Foreign hiding (void)
import Foreign.C
import Iron.Base.Maths
import Iron.Draw.Pixels (screenH, screenW)
import Iron.Rules.Input
import Iron.System.Audio (sampleRate)
import Iron.System.Memory
import Iron.System.Plat
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.Posix.DynamicLinker

type Display = Ptr ()

type XID = CULong

-- Each type of library function we call needs one of these to turn its address into a Haskell function.

foreign import ccall safe "dynamic" fOpen :: FunPtr (CString -> IO Display) -> CString -> IO Display

foreign import ccall safe "dynamic" fDpy :: FunPtr (Display -> IO CInt) -> Display -> IO CInt

foreign import ccall safe "dynamic" fDpyInt :: FunPtr (Display -> CInt -> IO CInt) -> Display -> CInt -> IO CInt

foreign import ccall safe "dynamic" fDpyWord :: FunPtr (Display -> CInt -> IO CULong) -> Display -> CInt -> IO CULong

foreign import ccall safe "dynamic" fDpyPtr :: FunPtr (Display -> CInt -> IO (Ptr ())) -> Display -> CInt -> IO (Ptr ())

type Create = Display -> XID -> CInt -> CInt -> CUInt -> CUInt -> CUInt -> CULong -> CULong -> IO XID

foreign import ccall safe "dynamic" fCreate :: FunPtr Create -> Create

foreign import ccall safe "dynamic" fName :: FunPtr (Display -> XID -> CString -> IO CInt) -> Display -> XID -> CString -> IO CInt

foreign import ccall safe "dynamic" fHints :: FunPtr (Display -> XID -> Ptr () -> IO ()) -> Display -> XID -> Ptr () -> IO ()

foreign import ccall safe "dynamic" fSelect :: FunPtr (Display -> XID -> CLong -> IO CInt) -> Display -> XID -> CLong -> IO CInt

foreign import ccall safe "dynamic" fAtom :: FunPtr (Display -> CString -> CInt -> IO XID) -> Display -> CString -> CInt -> IO XID

foreign import ccall safe "dynamic" fProtocols :: FunPtr (Display -> XID -> Ptr XID -> CInt -> IO CInt) -> Display -> XID -> Ptr XID -> CInt -> IO CInt

foreign import ccall safe "dynamic" fRepeat :: FunPtr (Display -> CInt -> Ptr CInt -> IO CInt) -> Display -> CInt -> Ptr CInt -> IO CInt

foreign import ccall safe "dynamic" fGC :: FunPtr (Display -> XID -> CULong -> Ptr () -> IO (Ptr ())) -> Display -> XID -> CULong -> Ptr () -> IO (Ptr ())

foreign import ccall safe "dynamic" fMap :: FunPtr (Display -> XID -> IO CInt) -> Display -> XID -> IO CInt

foreign import ccall safe "dynamic" fNext :: FunPtr (Display -> Ptr () -> IO CInt) -> Display -> Ptr () -> IO CInt

foreign import ccall safe "dynamic" fKeysym :: FunPtr (Ptr () -> CInt -> IO CULong) -> Ptr () -> CInt -> IO CULong

type Query = Display -> XID -> Ptr XID -> Ptr XID -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CUInt -> IO CInt

foreign import ccall safe "dynamic" fQuery :: FunPtr Query -> Query

type MakeImage = Display -> Ptr () -> CUInt -> CInt -> CInt -> Ptr Word32 -> CUInt -> CUInt -> CInt -> CInt -> IO (Ptr ())

foreign import ccall safe "dynamic" fImage :: FunPtr MakeImage -> MakeImage

type PutImage = Display -> XID -> Ptr () -> Ptr () -> CInt -> CInt -> CInt -> CInt -> CUInt -> CUInt -> IO CInt

foreign import ccall safe "dynamic" fPut :: FunPtr PutImage -> PutImage

foreign import ccall safe "dynamic" fSend :: FunPtr (Display -> XID -> CInt -> CLong -> Ptr () -> IO CInt) -> Display -> XID -> CInt -> CLong -> Ptr () -> IO CInt

foreign import ccall safe "dynamic" fFree :: FunPtr (Ptr () -> IO CInt) -> Ptr () -> IO CInt

foreign import ccall safe "dynamic" fPcmOpen :: FunPtr (Ptr (Ptr ()) -> CString -> CInt -> CInt -> IO CInt) -> Ptr (Ptr ()) -> CString -> CInt -> CInt -> IO CInt

type Params = Ptr () -> CInt -> CInt -> CUInt -> CUInt -> CInt -> CUInt -> IO CInt

foreign import ccall safe "dynamic" fPcmParams :: FunPtr Params -> Params

foreign import ccall safe "dynamic" fPcmAvail :: FunPtr (Ptr () -> IO CLong) -> Ptr () -> IO CLong

foreign import ccall safe "dynamic" fPcmWrite :: FunPtr (Ptr () -> Ptr Int16 -> CULong -> IO CLong) -> Ptr () -> Ptr Int16 -> CULong -> IO CLong

foreign import ccall safe "dynamic" fPcmRecover :: FunPtr (Ptr () -> CInt -> CInt -> IO CInt) -> Ptr () -> CInt -> CInt -> IO CInt

foreign import ccall unsafe "usleep" usleep :: CUInt -> IO CInt

foreign import ccall unsafe "getpid" getpid :: IO CInt

-- The parts of Xlib we use ------------------------------------------------------

-- | From Xutil.h, the start of @XSizeHints@:
--
-- > long flags; int x, y; int width, height; int min_width, min_height; ...
data SizeHints

sizeHints :: Struct SizeHints
sizeHints = struct 80

hintFlags :: Field SizeHints CLong
hintFlags = field sizeHints 0

hintMinWidth, hintMinHeight :: Field SizeHints CInt
hintMinWidth = field sizeHints 24
hintMinHeight = field sizeHints 28

-- | @PMinSize@: the minimum size has been filled in.
pMinSize :: CLong
pMinSize = bit 4

-- | From Xlib.h, the @XEvent@ union. Its kind comes first and decides which of the rest are there.
data Event

anEvent :: Struct Event
anEvent = struct 192

eventKind :: Field Event CInt
eventKind = field anEvent 0

-- | In an @XButtonEvent@.
buttonNumber :: Field Event CUInt
buttonNumber = field anEvent 84

-- | In an @XConfigureEvent@.
newWidth, newHeight :: Field Event CInt
newWidth = field anEvent 56
newHeight = field anEvent 60

-- | @XClientMessageEvent@, the letters programs and the window manager send each other:
--
-- > int type; unsigned long serial; Bool send_event; Display *display; Window window;
-- > Atom message_type; int format; union { char b[20]; short s[10]; long l[5]; } data;
letterWindow, letterAbout :: Field Event XID
letterWindow = field anEvent 32
letterAbout = field anEvent 40

letterFormat :: Field Event CInt
letterFormat = field anEvent 48

-- | One of the five numbers in the letter.
letterData :: Int -> Field Event CULong
letterData n = field anEvent (56 + n * 8)

pattern KeyPress, KeyRelease, ButtonPress, ButtonRelease, FocusIn, FocusOut, ConfigureNotify, ClientMessage :: CInt
pattern KeyPress = 2
pattern KeyRelease = 3
pattern ButtonPress = 4
pattern ButtonRelease = 5
pattern FocusIn = 9
pattern FocusOut = 10
pattern ConfigureNotify = 22
pattern ClientMessage = 33

-- | Which events a window wants to hear about, from X.h.
keyPressMask, keyReleaseMask, buttonPressMask, buttonReleaseMask, exposureMask, structureNotifyMask, focusChangeMask :: CLong
keyPressMask = bit 0
keyReleaseMask = bit 1
buttonPressMask = bit 2
buttonReleaseMask = bit 3
exposureMask = bit 15
structureNotifyMask = bit 17
focusChangeMask = bit 21

-- | Who hears an event sent to the root window: the window manager.
substructureNotifyMask, substructureRedirectMask :: CLong
substructureNotifyMask = bit 19
substructureRedirectMask = bit 20

-- | From Xlib.h, @XImage@: how many bits each pixel takes.
data Image

imageBits :: Field Image CInt
imageBits = field (struct 136) 48

-- Opening things ----------------------------------------------------------------

die' :: String -> IO a
die' m = hPutStrLn stderr ("Iron Meridian: " ++ m) >> exitFailure

attempt :: IO a -> IO (Maybe a)
attempt = fmap (either (\e -> const Nothing (e :: IOException)) Just) . try

-- | Opens a library the game cannot do without, or passes on the loader's own explanation.
require :: String -> String -> IO DL
require name package = try (dlopen name [RTLD_NOW, RTLD_GLOBAL]) >>= either explain pure
  where
    explain e = die' ("cannot load " ++ name ++ ": " ++ show (e :: IOException) ++ "\nIf it is not installed, the package is usually called " ++ package ++ ".")

-- | Opens the sound device, or gives a silent one. The result is the same pair as on other systems.
openAudio :: IO (IO Int, Ptr Int16 -> Int -> IO ())
openAudio = fmap (maybe silent id) . attempt $ do
  lib <- dlopen "libasound.so.2" [RTLD_NOW]
  open' <- fPcmOpen <$> dlsym lib "snd_pcm_open"
  params <- fPcmParams <$> dlsym lib "snd_pcm_set_params"
  avail <- fPcmAvail <$> dlsym lib "snd_pcm_avail_update"
  write <- fPcmWrite <$> dlsym lib "snd_pcm_writei"
  recover <- fPcmRecover <$> dlsym lib "snd_pcm_recover"
  -- playback, non-blocking
  (ok, pcm) <- alloca $ \p -> withCString "default" $ \name -> do
    r <- open' p name 0 1
    if r < 0 then pure (False, nullPtr) else (,) True <$> peek p
  -- 16-bit little-endian, interleaved, mono, resampled if need be, 90 ms of latency
  ready <- if ok then (>= 0) <$> params pcm 2 3 1 (fromIntegral sampleRate) 1 90000 else pure False
  alive <- newIORef ready
  let mend code = do
        r <- recover pcm (fromIntegral code) 1
        when (r < 0) $ writeIORef alive False
      need = do
        on <- readIORef alive
        n <- if on then avail pcm else pure 0
        if n < 0 then 0 <$ mend n else pure (if n < 64 then 0 else min 1600 (fromIntegral n))
      push p n = do
        r <- write pcm p (fromIntegral n)
        when (r < 0 && r /= -11) $ mend r
  pure (need, push)
  where
    silent = (pure 0, \_ _ -> pure ())

-- | The window's own picture: size, pixels and the XImage around them.
data Surface = Surface {sfW, sfH :: !Int, sfPx :: !(Ptr Word32), sfImage :: !(Ptr ())}

openWindow :: IO Plat
openWindow = do
  lib <- require "libX11.so.6" "libx11-6 or libX11"
  let x :: (FunPtr a -> b) -> String -> IO b
      x how name = attempt (dlsym lib name) >>= maybe (die' ("libX11 lacks " ++ name)) (pure . how)
  dpy <- x fOpen "XOpenDisplay" >>= ($ nullPtr)
  when (dpy == nullPtr) $ die' "cannot open the display (is DISPLAY set?)"
  scr <- x fDpy "XDefaultScreen" >>= ($ dpy)
  dw <- fromIntegral <$> join ((\f -> f dpy scr) <$> x fDpyInt "XDisplayWidth")
  dh <- fromIntegral <$> join ((\f -> f dpy scr) <$> x fDpyInt "XDisplayHeight")
  depth <- join ((\f -> f dpy scr) <$> x fDpyInt "XDefaultDepth")
  root <- join ((\f -> f dpy scr) <$> x fDpyWord "XRootWindow")
  black <- join ((\f -> f dpy scr) <$> x fDpyWord "XBlackPixel")
  visual <- join ((\f -> f dpy scr) <$> x fDpyPtr "XDefaultVisual")
  let scale = last (1 : [k | k <- [2 .. 12], k * screenW <= dw, k * screenH + 80 <= dh])
      (w0, h0) = (screenW * scale, screenH * scale)
  create <- x fCreate "XCreateSimpleWindow"
  win <- create dpy root 0 0 (fromIntegral w0) (fromIntegral h0) 0 0 black
  name <- x fName "XStoreName"
  _ <- withCString "Iron Meridian" (name dpy win)
  hints <- x fHints "XSetWMNormalHints"
  with0 sizeHints $ \p -> do
    set p hintFlags pMinSize
    set p hintMinWidth (fromIntegral screenW)
    set p hintMinHeight (fromIntegral screenH)
    hints dpy win (castPtr p)
  select <- x fSelect "XSelectInput"
  _ <-
    select dpy win $
      foldl' (.|.) 0 [keyPressMask, keyReleaseMask, buttonPressMask, buttonReleaseMask, exposureMask, structureNotifyMask, focusChangeMask]
  atom <- (\f s -> withCString s (\c -> f dpy c 0)) <$> x fAtom "XInternAtom"
  closing <- atom "WM_DELETE_WINDOW"
  protocols <- x fProtocols "XSetWMProtocols"
  _ <- with closing $ \p -> protocols dpy win p 1
  detectable <- attempt (dlsym lib "XkbSetDetectableAutoRepeat")
  forM_ detectable $ \f -> fRepeat f dpy 1 nullPtr
  gc <- x fGC "XCreateGC" >>= \f -> f dpy win 0 nullPtr
  _ <- x fMap "XMapWindow" >>= \f -> f dpy win
  pending <- x fDpy "XPending"
  nextEvent <- x fNext "XNextEvent"
  keysym <- x fKeysym "XLookupKeysym"
  query <- x fQuery "XQueryPointer"
  makeImage <- x fImage "XCreateImage"
  putImage <- x fPut "XPutImage"
  sendEvent <- x fSend "XSendEvent"
  flush <- x fDpy "XFlush"
  xfree <- x fFree "XFree"
  keys <- newKeys
  quit <- newIORef False
  focused <- newIORef True
  surface <- newIORef (Surface 0 0 nullPtr nullPtr)
  event <- new0 anEvent
  (need, push) <- openAudio
  pace <- newPacer (void . usleep . fromIntegral)
  over <- frameLimit
  dataDir <- getXdgDirectory XdgData "iron-meridian-haskell"
  bot <- envInt "IRON_BOT" 0
  let resize w h = do
        old <- readIORef surface
        when ((w, h) /= (sfW old, sfH old)) $ do
          when (sfImage old /= nullPtr) $ void (xfree (sfImage old))
          free (sfPx old)
          px <- callocBytes (w * h * 4)
          image <- makeImage dpy visual (fromIntegral depth) 2 0 px (fromIntegral w) (fromIntegral h) 32 (fromIntegral (w * 4))
          bits <- if image == nullPtr then pure 0 else get (castPtr image) imageBits
          when (bits /= 32) $ die' "this display is not 24/32-bit colour"
          writeIORef surface (Surface w h px image)
      pressed isDown = do
        code <- keysym (castPtr event) 0
        keyEvent keys (keyCode (fromIntegral code)) isDown
      events = do
        n <- pending dpy
        when (n > 0) $ do
          _ <- nextEvent dpy (castPtr event)
          kind <- get event eventKind
          case kind of
            KeyPress -> pressed True
            KeyRelease -> pressed False
            ButtonPress -> get event buttonNumber >>= \case
              1 -> keyEvent keys (Just kMouse) True
              3 -> keyEvent keys (Just kMouseRight) True
              4 -> setWheel keys 1
              5 -> setWheel keys (-1)
              _ -> pure ()
            ButtonRelease -> get event buttonNumber >>= \case
              1 -> keyEvent keys (Just kMouse) False
              3 -> keyEvent keys (Just kMouseRight) False
              _ -> pure ()
            FocusIn -> writeIORef focused True
            FocusOut -> writeIORef focused False >> releaseAll keys
            ConfigureNotify -> do
              w <- fromIntegral <$> get event newWidth
              h <- fromIntegral <$> get event newHeight
              when (w > 0 && h > 0) $ resize w h
            ClientMessage -> do
              what <- get event (letterData 0)
              when (what == closing) $ writeIORef quit True
            _ -> pure ()
          events
      pointer = alloca $ \a -> alloca $ \b -> alloca $ \rx -> alloca $ \ry -> alloca $ \px -> alloca $ \py -> alloca $ \m -> do
        ok <- query dpy win a b rx ry px py m
        when (ok /= 0) $ do
          mx <- fromIntegral <$> peek px
          my <- fromIntegral <$> peek py
          s <- readIORef surface
          front <- readIORef focused
          setMouse keys mx my (sfW s) (sfH s)
          when (not front || mx < 0 || my < 0 || mx >= sfW s || my >= sfH s) $ mouseOut keys
      poll = do
        events
        pointer
        s <- snapshot keys
        pace
        stop <- (||) <$> readIORef quit <*> over
        pure (if stop then Nothing else Just s)
      present from = do
        s <- readIORef surface
        stretch from s
        _ <- putImage dpy win gc (sfImage s) 0 0 0 0 (fromIntegral (sfW s)) (fromIntegral (sfH s))
        void (flush dpy)
      -- Asks the window manager to toggle its full-screen state, as the "Extended Window Manager Hints"
      -- standard says: a letter about _NET_WM_STATE to the root window, holding the action (2 is
      -- toggle), the state, no second state, and 1 for "from an ordinary program".
      toggle = do
        state <- atom "_NET_WM_STATE"
        full <- atom "_NET_WM_STATE_FULLSCREEN"
        with0 anEvent $ \e -> do
          set e eventKind ClientMessage
          set e letterWindow win
          set e letterAbout state
          set e letterFormat 32
          zipWithM_ (set e . letterData) [0 ..] [2, full, 0, 1]
          void $ sendEvent dpy root 0 (substructureNotifyMask .|. substructureRedirectMask) (castPtr e)
  resize w0 h0
  pure
    Plat
      { platPoll = poll
      , platPresent = present
      , platAudioNeed = need
      , platAudioPush = push
      , platSeed = do
          pid <- getpid
          n <- newStamp
          fromIntegral <$> envInt "IRON_SEED" (fromIntegral (n `xor` (fromIntegral pid `shiftL` 16)))
      , platToggleFull = toggle
      , platSave = if bot > 0 then const (pure True) else fileSave (dataDir </> "save.dat")
      , platLoad = fileLoad (dataDir </> "save.dat")
      , platBot = pure bot
      , platNote = noteTo (pure "")
      }

-- | A number that changes from one start to the next.
newStamp :: IO Word32
newStamp = alloca $ \p -> clockGettime 0 p >> ((\n s -> n `xor` s) <$> (low <$> peekElemOff p 1) <*> (low <$> peek p))
  where
    low v = fromIntegral (v :: Int64)

foreign import ccall unsafe "clock_gettime" clockGettime :: CInt -> Ptr Int64 -> IO CInt

-- | Enlarges the frame into the window's picture, keeping square pixels where the size allows.
stretch :: Ptr Word32 -> Surface -> IO ()
stretch from s = range 0 h $ \j -> do
  let !src = j * screenH `quot` h
      !row = sfPx s `plusPtr` (((y + j) * sfW s + x) * 4) :: Ptr Word32
      !line' = from `plusPtr` (src * screenW * 4) :: Ptr Word32
  if j > 0 && (j - 1) * screenH `quot` h == src
    then copyBytes row (row `plusPtr` negate (sfW s * 4)) (w * 4)
    else range 0 w $ \i -> peekElemOff line' ((i * step) `unsafeShiftR` 16) >>= pokeElemOff row i
  where
    (x, y, w, h) = fit (sfW s) (sfH s)
    !step = (screenW `shiftL` 16) `quot` w

-- | The game's key for an X key symbol.
keyCode :: Int -> Maybe Key
keyCode s
  | s >= 0x30 && s <= 0x39 = Just (digit (s - 0x30))
  | s >= 0x61 && s <= 0x7a = Just (letter (toEnum (s - 0x61 + fromEnum 'A')))
  | otherwise =
      lookup s $
        [(0xff52, kUp), (0xff54, kDown), (0xff51, kLeft), (0xff53, kRight), (0x20, kSpace), (0xff0d, kEnter), (0xff8d, kEnter)]
          ++ [(0xff1b, kEsc), (0xff09, kTab), (0xffe1, kShift), (0xffe2, kShift), (0xffe3, kCtrl), (0xffe4, kCtrl), (0xffc8, kF11)]
