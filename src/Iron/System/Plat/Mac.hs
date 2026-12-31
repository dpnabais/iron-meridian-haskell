{-# LANGUAGE CPP #-}

-- | macOS: a Cocoa window scaled by Core Animation, and AudioQueue sound.
--
-- There is no Objective-C here. Methods are called through the runtime's @objc_msgSend@, and the
-- delegate and view classes are created at start-up with Haskell functions as their methods.
module Iron.System.Plat.Mac (openWindow) where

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
import System.FilePath

type Obj = Ptr ()

type Sel = Ptr ()

-- The Objective-C runtime -----------------------------------------------------

foreign import ccall unsafe "objc_getClass" objc_getClass :: CString -> IO Obj

foreign import ccall unsafe "sel_registerName" sel_registerName :: CString -> IO Sel

foreign import ccall unsafe "objc_allocateClassPair" objc_allocateClassPair :: Obj -> CString -> CSize -> IO Obj

foreign import ccall unsafe "objc_registerClassPair" objc_registerClassPair :: Obj -> IO ()

foreign import ccall unsafe "class_addMethod" class_addMethod :: Obj -> Sel -> FunPtr a -> CString -> IO CBool

foreign import ccall unsafe "objc_autoreleasePoolPush" poolPush :: IO Obj

foreign import ccall safe "objc_autoreleasePoolPop" poolPop :: Obj -> IO ()

-- One entry point, seen at each type we need. All calls are safe because they may call back.

foreign import ccall "&objc_msgSend" msgSend :: FunPtr (IO ())

foreign import ccall safe "dynamic" call0 :: FunPtr (Obj -> Sel -> IO Obj) -> Obj -> Sel -> IO Obj

foreign import ccall safe "dynamic" call1 :: FunPtr (Obj -> Sel -> Obj -> IO Obj) -> Obj -> Sel -> Obj -> IO Obj

foreign import ccall safe "dynamic" call3 :: FunPtr (Obj -> Sel -> Obj -> Obj -> Obj -> IO Obj) -> Obj -> Sel -> Obj -> Obj -> Obj -> IO Obj

foreign import ccall safe "dynamic" callEvent
  :: FunPtr (Obj -> Sel -> Word64 -> Obj -> Obj -> CBool -> IO Obj) -> Obj -> Sel -> Word64 -> Obj -> Obj -> CBool -> IO Obj

foreign import ccall safe "dynamic" callBool :: FunPtr (Obj -> Sel -> CBool -> IO ()) -> Obj -> Sel -> CBool -> IO ()

foreign import ccall safe "dynamic" getBool :: FunPtr (Obj -> Sel -> IO CBool) -> Obj -> Sel -> IO CBool

foreign import ccall safe "dynamic" callWord :: FunPtr (Obj -> Sel -> Word64 -> IO Obj) -> Obj -> Sel -> Word64 -> IO Obj

foreign import ccall safe "dynamic" getWord :: FunPtr (Obj -> Sel -> IO Word64) -> Obj -> Sel -> IO Word64

foreign import ccall safe "dynamic" getShort :: FunPtr (Obj -> Sel -> IO Word16) -> Obj -> Sel -> IO Word16

foreign import ccall safe "dynamic" getDouble :: FunPtr (Obj -> Sel -> IO Double) -> Obj -> Sel -> IO Double

foreign import ccall safe "dynamic" callSize :: FunPtr (Obj -> Sel -> Double -> Double -> IO ()) -> Obj -> Sel -> Double -> Double -> IO ()

-- A rectangle argument is four doubles. On Apple silicon they travel in registers. On Intel they
-- go on the stack, which eight unused doubles in front of them achieve.
#if defined(aarch64_HOST_ARCH)
type Rect r = Double -> Double -> Double -> Double -> r

withRect :: Rect r -> Double -> Double -> Double -> Double -> r
withRect f = f
#else
type Rect r = Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> r

withRect :: Rect r -> Double -> Double -> Double -> Double -> r
withRect f = f 0 0 0 0 0 0 0 0
#endif

foreign import ccall safe "dynamic" callWindow
  :: FunPtr (Obj -> Sel -> Rect (Word64 -> Word64 -> CBool -> IO Obj)) -> Obj -> Sel -> Rect (Word64 -> Word64 -> CBool -> IO Obj)

foreign import ccall safe "dynamic" callFrame :: FunPtr (Obj -> Sel -> Rect (IO Obj)) -> Obj -> Sel -> Rect (IO Obj)

foreign import ccall "wrapper" onObjBool :: (Obj -> Sel -> Obj -> IO CBool) -> IO (FunPtr (Obj -> Sel -> Obj -> IO CBool))

foreign import ccall "wrapper" onPlainBool :: (Obj -> Sel -> IO CBool) -> IO (FunPtr (Obj -> Sel -> IO CBool))

foreign import ccall "wrapper" onObjWord :: (Obj -> Sel -> Obj -> IO Word64) -> IO (FunPtr (Obj -> Sel -> Obj -> IO Word64))

foreign import ccall "wrapper" onObj :: (Obj -> Sel -> Obj -> IO ()) -> IO (FunPtr (Obj -> Sel -> Obj -> IO ()))

cls :: String -> IO Obj
cls name = withCString name objc_getClass

sel :: String -> IO Sel
sel name = withCString name sel_registerName

-- | Calls a method by name through one of the typed entry points.
send :: (FunPtr f -> Obj -> Sel -> r) -> Obj -> String -> IO r
send how o name = how (castFunPtr msgSend) o <$> sel name

msg :: Obj -> String -> IO Obj
msg o name = join (send call0 o name)

msg1 :: Obj -> String -> Obj -> IO Obj
msg1 o name a = send call1 o name >>= \f -> f a

flag :: Obj -> String -> Bool -> IO ()
flag o name b = send callBool o name >>= \f -> f (fromBool b)

word :: Obj -> String -> Word64 -> IO ()
word o name w = send callWord o name >>= \f -> void (f w)

nsString :: String -> IO Obj
nsString s = do
  c <- cls "NSString"
  f <- send callText c "stringWithUTF8String:"
  withCString s f >>= (`msg` "retain")

foreign import ccall safe "dynamic" callText :: FunPtr (Obj -> Sel -> CString -> IO Obj) -> Obj -> Sel -> CString -> IO Obj

-- | Reads a property whose type is a structure of doubles, by way of an NSValue.
doubles :: Int -> Obj -> Obj -> IO [Double]
doubles n o key = do
  v <- msg1 o "valueForKey:" key
  allocaArray n $ \p -> do
    get <- send callGet v "getValue:size:"
    get p (fromIntegral (n * 8))
    peekArray n p

foreign import ccall safe "dynamic" callGet :: FunPtr (Obj -> Sel -> Ptr Double -> Word64 -> IO ()) -> Obj -> Sel -> Ptr Double -> Word64 -> IO ()

-- | Creates a class with the given methods.
makeClass :: String -> String -> [(String, FunPtr (), String)] -> IO Obj
makeClass parent name methods = do
  p <- cls parent
  c <- withCString name $ \n -> objc_allocateClassPair p n 0
  forM_ methods $ \(m, f, types) -> do
    s <- sel m
    withCString types (class_addMethod c s f)
  objc_registerClassPair c
  pure c

pooled :: IO a -> IO a
pooled act = do
  p <- poolPush
  r <- act
  poolPop p
  pure r

-- Core Foundation, Core Graphics and AudioQueue -------------------------------

foreign import ccall "&NSApp" nsApp :: Ptr Obj

foreign import ccall "&kCFRunLoopDefaultMode" defaultMode :: Ptr Obj

foreign import ccall "&kCFRunLoopCommonModes" commonModes :: Ptr Obj

foreign import ccall "&kCAFilterNearest" filterNearest :: Ptr Obj

foreign import ccall "&kCAGravityResizeAspect" gravityAspect :: Ptr Obj

foreign import ccall "&kCGColorBlack" colorBlack :: Ptr Obj

foreign import ccall unsafe "CGColorGetConstantColor" cgConstantColor :: Obj -> IO Obj

foreign import ccall unsafe "CGColorSpaceCreateDeviceRGB" cgDeviceRGB :: IO Obj

foreign import ccall unsafe "CFDataCreate" cfDataCreate :: Obj -> Ptr Word32 -> CLong -> IO Obj

foreign import ccall unsafe "CFRelease" cfRelease :: Obj -> IO ()

foreign import ccall unsafe "CFRunLoopGetCurrent" cfRunLoop :: IO Obj

foreign import ccall safe "CFRunLoopRunInMode" cfRunInMode :: Obj -> Double -> CBool -> IO Int32

foreign import ccall unsafe "CGDataProviderCreateWithCFData" cgProvider :: Obj -> IO Obj

foreign import ccall unsafe "CGImageCreate" cgImage
  :: CSize -> CSize -> CSize -> CSize -> CSize -> Obj -> Word32 -> Obj -> Obj -> CBool -> Int32 -> IO Obj

foreign import ccall unsafe "usleep" usleep :: CUInt -> IO CInt

foreign import ccall unsafe "arc4random" arc4random :: IO Word32

type QueueCallback = Obj -> Obj -> Ptr () -> IO ()

foreign import ccall "wrapper" onQueue :: QueueCallback -> IO (FunPtr QueueCallback)

foreign import ccall safe "AudioQueueNewOutput" aqNewOutput
  :: Ptr () -> FunPtr QueueCallback -> Obj -> Obj -> Obj -> Word32 -> Ptr Obj -> IO Int32

foreign import ccall safe "AudioQueueAllocateBuffer" aqAllocate :: Obj -> Word32 -> Ptr (Ptr ()) -> IO Int32

foreign import ccall safe "AudioQueueEnqueueBuffer" aqEnqueue :: Obj -> Ptr () -> Word32 -> Ptr () -> IO Int32

foreign import ccall safe "AudioQueueStart" aqStart :: Obj -> Ptr () -> IO Int32

-- | From CoreAudioTypes.h, @AudioStreamBasicDescription@: the shape of the sound.
--
-- > Float64 mSampleRate; UInt32 mFormatID, mFormatFlags, mBytesPerPacket, mFramesPerPacket,
-- >   mBytesPerFrame, mChannelsPerFrame, mBitsPerChannel, mReserved;
data SoundFormat

soundFormat :: Struct SoundFormat
soundFormat = struct 40

sfRate :: Field SoundFormat Double
sfRate = field soundFormat 0

sfFormat, sfFlags, sfPacketBytes, sfPacketFrames, sfFrameBytes, sfChannels, sfBits :: Field SoundFormat Word32
sfFormat = field soundFormat 8
sfFlags = field soundFormat 12
sfPacketBytes = field soundFormat 16
sfPacketFrames = field soundFormat 20
sfFrameBytes = field soundFormat 24
sfChannels = field soundFormat 28
sfBits = field soundFormat 32

-- | From AudioQueue.h, the start of @AudioQueueBuffer@:
--
-- > const UInt32 mAudioDataBytesCapacity; void *const mAudioData; UInt32 mAudioDataByteSize; ...
data SoundBuffer

soundBuffer :: Struct SoundBuffer
soundBuffer = struct 56

sbData :: Field SoundBuffer (Ptr Int16)
sbData = field soundBuffer 8

sbBytes :: Field SoundBuffer Word32
sbBytes = field soundBuffer 16

-- | Samples in one sound buffer, and how many buffers take turns.
bufferLen, bufferCount :: Int
bufferLen = 441
bufferCount = 5

-- | Starts the sound device. The result says how many samples it wants and accepts them.
openAudio :: IO (IO Int, Ptr Int16 -> Int -> IO ())
openAudio = do
  spare <- newIORef []
  -- the queue hands buffers back through the run loop, so on this same thread
  done <- onQueue $ \_ _ b -> modifyIORef' spare (++ [b])
  loop <- cfRunLoop
  modes <- peek commonModes
  queue <- with0 soundFormat $ \f -> alloca $ \q -> do
    set f sfRate (fromIntegral sampleRate)
    set f sfFormat 0x6c70636d -- 'lpcm', plain samples
    set f sfFlags 12 -- signed integers, packed
    set f sfPacketBytes 2
    set f sfPacketFrames 1
    set f sfFrameBytes 2
    set f sfChannels 1
    set f sfBits 16
    r <- aqNewOutput (castPtr f) done nullPtr loop modes 0 q
    if r == 0 then peek q else pure nullPtr
  when (queue /= nullPtr) $ do
    replicateM_ bufferCount $ alloca $ \b -> do
      r <- aqAllocate queue (fromIntegral (bufferLen * 2)) b
      when (r == 0) $ peek b >>= \p -> modifyIORef' spare (p :)
    void $ aqStart queue nullPtr
  let need = (\s -> if null s then 0 else bufferLen) <$> readIORef spare
      push p n = readIORef spare >>= \case
        b : rest -> do
          writeIORef spare rest
          to <- get (castPtr b) sbData
          let fits = min n bufferLen
          copyArray to p fits
          set (castPtr b) sbBytes (fromIntegral (fits * 2))
          void $ aqEnqueue queue b 0 nullPtr
        [] -> pure ()
  pure (need, push)

-- The window ------------------------------------------------------------------

openWindow :: IO Plat
openWindow = pooled $ do
  keys <- newKeys
  quit <- newIORef False
  _ <- cls "NSApplication" >>= (`msg` "sharedApplication")
  app <- peek nsApp
  word app "setActivationPolicy:" 0
  delegate <- makeDelegate keys quit
  _ <- msg1 app "setDelegate:" delegate
  addMenu app
  screen <- cls "NSScreen" >>= (`msg` "mainScreen")
  visible <- nsString "visibleFrame" >>= doubles 4 screen
  let (sw, sh) = case visible of
        [_, _, a, b] -> (truncate a, truncate b)
        _ -> (1280, 720) :: (Int, Int)
      scale = last (1 : [k | k <- [2 .. 12], k * screenW <= sw, k * screenH + 30 <= sh])
      w = fromIntegral (screenW * scale) :: Double
      h = fromIntegral (screenH * scale) :: Double
  -- titled, closable, miniaturizable and resizable; buffered
  win <- do
    new <- cls "NSWindow" >>= (`msg` "alloc")
    make <- send callWindow new "initWithContentRect:styleMask:backing:defer:"
    withRect make 0 0 w h 15 2 0
  flag win "setReleasedWhenClosed:" False
  _ <- nsString "Iron Meridian" >>= msg1 win "setTitle:"
  _ <- msg1 win "setDelegate:" delegate
  minSize <- send callSize win "setContentMinSize:"
  minSize (fromIntegral screenW) (fromIntegral screenH)
  word win "setCollectionBehavior:" 128 -- may go full screen
  view <- do
    new <- makeView >>= (`msg` "alloc")
    make <- send callFrame new "initWithFrame:"
    withRect make 0 0 w h
  flag view "setWantsLayer:" True
  layer <- msg view "layer"
  _ <- peek colorBlack >>= cgConstantColor >>= msg1 layer "setBackgroundColor:"
  _ <- peek filterNearest >>= msg1 layer "setMagnificationFilter:"
  _ <- peek gravityAspect >>= msg1 layer "setContentsGravity:"
  _ <- msg1 win "setContentView:" view
  _ <- msg win "center"
  _ <- msg1 win "makeKeyAndOrderFront:" nullPtr
  _ <- msg1 win "makeFirstResponder:" view
  _ <- msg app "finishLaunching"
  flag app "activateIgnoringOtherApps:" True
  (need, push) <- openAudio
  space <- cgDeviceRGB
  transaction <- cls "CATransaction"
  pace <- newPacer (void . usleep . fromIntegral)
  over <- frameLimit
  savePath <- (\d -> d </> "Library/Application Support/IronMeridianHaskell/save.dat") <$> getHomeDirectory
  mode <- peek defaultMode
  frameKey <- nsString "frame"
  mouseKey <- nsString "mouseLocationOutsideOfEventStream"
  placeKey <- nsString "locationInWindow"
  wheel <- newIORef (0 :: Double)
  let toggle = void (msg1 win "toggleFullScreen:" nullPtr)
      viewSize = (\case [_, _, a, b] -> (a, b); _ -> (w, h)) <$> doubles 4 view frameKey
      within (vw, vh) = \case
        [x, y] -> x >= 0 && y >= 0 && x < vw && y < vh
        _ -> False
      events = do
        next <- send callEvent app "nextEventMatchingMask:untilDate:inMode:dequeue:"
        e <- next maxBound nullPtr mode 1
        unless (e == nullPtr) $ do
          kind <- join (send getWord e "type")
          mine <- (== win) <$> msg e "window"
          size <- viewSize
          inView <- if mine then within size <$> doubles 2 e placeKey else pure False
          pass <- event e kind inView
          when pass $ void (msg1 app "sendEvent:" e)
          events
      -- handles one event and says whether Cocoa should see it as well
      event e kind inView = case kind of
        1 -> True <$ when inView (keyEvent keys (Just kMouse) True)
        2 -> True <$ keyEvent keys (Just kMouse) False
        3 -> True <$ when inView (keyEvent keys (Just kMouseRight) True)
        4 -> True <$ keyEvent keys (Just kMouseRight) False
        10 -> key e True
        11 -> key e False
        12 -> do
          m <- modifiers e
          keyEvent keys (Just kShift) (testBit m 17)
          keyEvent keys (Just kCtrl) (testBit m 18)
          pure True
        22 -> True <$ when inView (scroll e)
        _ -> pure True
      modifiers e = join (send getWord e "modifierFlags")
      key e isDown = do
        m <- modifiers e
        code <- join (send getShort e "keyCode")
        if testBit m 20 -- Command
          then if isDown && code == 3 then False <$ toggle else pure True
          else do
            again <- if isDown then join (send getBool e "isARepeat") else pure 0
            when (again == 0) $ keyEvent keys (keyCode code) isDown
            pure False
      scroll e = do
        precise <- join (send getBool e "hasPreciseScrollingDeltas")
        d <- join (send getDouble e "scrollingDeltaY")
        sofar <- (+ (if precise /= 0 then d / 30 else d)) <$> readIORef wheel
        if abs sofar >= 1
          then setWheel keys (if sofar > 0 then 1 else -1) >> writeIORef wheel 0
          else writeIORef wheel sofar
      poll = pooled $ do
        _ <- cfRunInMode mode 0 0
        events
        size@(vw, vh) <- viewSize
        at' <- doubles 2 win mouseKey
        case at' of
          [x, y] -> setMouse keys (truncate x) (truncate (vh - y)) (truncate vw) (truncate vh)
          _ -> pure ()
        front <- join (send getBool win "isKeyWindow")
        when (front == 0 || not (within size at')) $ mouseOut keys
        s <- snapshot keys
        pace
        stop <- (||) <$> readIORef quit <*> over
        pure (if stop then Nothing else Just s)
      present p = pooled $ do
        let size n = fromIntegral (n :: Int)
        bytes <- cfDataCreate nullPtr p (fromIntegral (screenW * screenH * 4))
        provider <- cgProvider bytes
        -- 32-bit little-endian pixels whose first byte is unused
        image <- cgImage (size screenW) (size screenH) 8 32 (size (screenW * 4)) space 0x2006 provider nullPtr 0 0
        _ <- msg transaction "begin"
        flag transaction "setDisableActions:" True
        _ <- msg1 layer "setContents:" image
        _ <- msg transaction "commit"
        _ <- msg transaction "flush"
        mapM_ cfRelease [image, provider, bytes]
  bot <- envInt "IRON_BOT" 0
  pure
    Plat
      { platPoll = poll
      , platPresent = present
      , platAudioNeed = need
      , platAudioPush = push
      , platSeed = arc4random >>= \r -> fromIntegral <$> envInt "IRON_SEED" (fromIntegral r)
      , platToggleFull = toggle
      , platSave = if bot > 0 then const (pure True) else fileSave savePath
      , platLoad = fileLoad savePath
      , platBot = pure bot
      , platNote = noteTo (pure "")
      }

-- | Closing the window or choosing Quit only asks the game to stop; losing focus lets go of keys.
makeDelegate :: Keys -> IORef Bool -> IO Obj
makeDelegate keys quit = do
  terminate <- onObjWord (\_ _ _ -> 0 <$ writeIORef quit True)
  close <- onObjBool (\_ _ _ -> 0 <$ writeIORef quit True)
  blur <- onObj (\_ _ _ -> releaseAll keys)
  c <-
    makeClass
      "NSObject"
      "IronDelegate"
      [ ("applicationShouldTerminate:", castFunPtr terminate, "Q@:@")
      , ("windowShouldClose:", castFunPtr close, "B@:@")
      , ("windowDidResignKey:", castFunPtr blur, "v@:@")
      ]
  msg c "new"

-- | A view that takes the keyboard without beeping and reacts to the first click.
makeView :: IO Obj
makeView = do
  yes <- onPlainBool (\_ _ -> pure 1)
  yes1 <- onObjBool (\_ _ _ -> pure 1)
  ignore <- onObj (\_ _ _ -> pure ())
  makeClass
    "NSView"
    "IronView"
    [ ("acceptsFirstResponder", castFunPtr yes, "B@:")
    , ("acceptsFirstMouse:", castFunPtr yes1, "B@:@")
    , ("keyDown:", castFunPtr ignore, "v@:@")
    ]

addMenu :: Obj -> IO ()
addMenu app = do
  bar' <- cls "NSMenu" >>= (`msg` "new")
  menu <- cls "NSMenu" >>= (`msg` "new")
  item <- cls "NSMenuItem" >>= (`msg` "new")
  _ <- msg1 bar' "addItem:" item
  _ <- msg1 item "setSubmenu:" menu
  title <- nsString "Quit Iron Meridian"
  quitSel <- sel "terminate:"
  q <- nsString "q"
  add <- send call3 menu "addItemWithTitle:action:keyEquivalent:"
  _ <- add title quitSel q
  void $ msg1 app "setMainMenu:" bar'

-- | The game's key for a Mac virtual key code.
keyCode :: Word16 -> Maybe Key
keyCode code = lookup code table'
  where
    table' =
      [(126, kUp), (125, kDown), (123, kLeft), (124, kRight), (49, kSpace), (36, kEnter), (76, kEnter), (53, kEsc), (48, kTab), (103, kF11)]
        ++ zip [0, 11, 8, 2, 14, 3, 5, 4, 34, 38, 40, 37, 46, 45, 31, 35, 12, 15, 1, 17, 32, 9, 13, 7, 16, 6] (map letter ['A' ..])
        ++ zip [29, 18, 19, 20, 21, 23, 22, 26, 28, 25] (map digit [0 ..])
