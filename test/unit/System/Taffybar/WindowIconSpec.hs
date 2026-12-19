{-# OPTIONS_GHC -Wno-missing-fields #-}

module System.Taffybar.WindowIconSpec (spec, gtkSpec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar qualified as MV
import Control.Monad (replicateM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (runReaderT)
import Data.ByteString.Lazy.Char8 qualified as BL
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as M
import Data.Set qualified as Set
import Data.Word (Word64)
import Foreign.ForeignPtr (newForeignPtr_)
import Foreign.Marshal.Array (withArray)
import GI.Gdk qualified as Gdk
import GI.GdkPixbuf.Objects.Pixbuf qualified as Gdk
import GI.Gtk qualified as Gtk
import Graphics.UI.GIGtkScalingImage (autoFillImage)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.Process.Typed (proc, readProcess)
import System.Taffybar.Context (Backend (..), Context (..))
import System.Taffybar.Hooks (bumpDesktopEntryCacheVersion)
import System.Taffybar.Information.EWMHDesktopInfo (EWMHIcon (..), withEWMHIcons)
import System.Taffybar.Test.UtilSpec (withSetEnv)
import System.Taffybar.Test.XvfbSpec (setDefaultDisplay_, withXvfb)
import System.Taffybar.WindowIcon
  ( WindowIconCache (..),
    WindowIconCacheKey (..),
    getCachedWindowIcon,
    getPixbufFromEWMHIcons,
    getWindowIconCache,
    pixBufFromColor,
    pruneEWMHWindowIconCacheEntries,
  )
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = aroundAll withXvfb $
  describe "WindowIcon caching and EWMH scaling" $
    it "caches missing theme lookups, prunes closed windows, and scales EWMH icons" $ \display ->
      setDefaultDisplay_ display $
        withSetEnv [("GDK_BACKEND", "x11"), ("TAFFYBAR_WINDOW_ICON_CHILD", "1")] $ do
          executable <- getExecutablePath
          result <- timeout 20000000 $ readProcess (proc executable [])
          case result of
            Just (code, out, err) -> unlessSuccess code out err
            Nothing -> expectationFailure "WindowIcon subprocess timed out"
  where
    unlessSuccess ExitSuccess _ _ = pure ()
    unlessSuccess code out err =
      expectationFailure $ show code ++ "\n" ++ BL.unpack out ++ "\n" ++ BL.unpack err

mkTestContext :: IO Context
mkTestContext = do
  state <- MV.newMVar M.empty
  pure Context {contextState = state, backend = BackendX11, x11ContextVar = Nothing}

gtkSpec :: Spec
gtkSpec = sequential $ describe "WindowIcon" $ do
  it "caches failed desktop-entry lookups and invalidates them on desktop-entry refresh" $ do
    ctx <- mkTestContext
    calls <- newIORef (0 :: Int)
    let key = DesktopEntryIconCacheKey 16 "missing-app"
        missingBuilder = do
          liftIO $ modifyIORef' calls (+ 1)
          pure Nothing
    (void <$> runReaderT (getCachedWindowIcon key missingBuilder) ctx) `shouldReturn` Nothing
    (void <$> runReaderT (getCachedWindowIcon key missingBuilder) ctx) `shouldReturn` Nothing
    readIORef calls `shouldReturn` 1

    runReaderT bumpDesktopEntryCacheVersion ctx
    pb <- pixBufFromColor 16 0xff0000ff
    let presentBuilder = do
          liftIO $ modifyIORef' calls (+ 1)
          pure (Just pb)
    found <- runReaderT (getCachedWindowIcon key presentBuilder) ctx
    void found `shouldBe` Just ()
    readIORef calls `shouldReturn` 2

    foundAgain <- runReaderT (getCachedWindowIcon key presentBuilder) ctx
    void foundAgain `shouldBe` Just ()
    readIORef calls `shouldReturn` 2

  it "caches failed class-icon lookups" $ do
    ctx <- mkTestContext
    calls <- newIORef (0 :: Int)
    let key = ClassIconCacheKey 16 "missing-class"
        missingBuilder = do
          liftIO $ modifyIORef' calls (+ 1)
          pure Nothing
    (void <$> runReaderT (getCachedWindowIcon key missingBuilder) ctx) `shouldReturn` Nothing
    (void <$> runReaderT (getCachedWindowIcon key missingBuilder) ctx) `shouldReturn` Nothing
    readIORef calls `shouldReturn` 1

  it "does not poison EWMH icon lookups on transient Nothing results" $ do
    ctx <- mkTestContext
    calls <- newIORef (0 :: Int)
    let key = EWMHIconCacheKey 16 42
        missingBuilder = do
          liftIO $ modifyIORef' calls (+ 1)
          pure Nothing
    (void <$> runReaderT (getCachedWindowIcon key missingBuilder) ctx) `shouldReturn` Nothing
    pb <- pixBufFromColor 16 0x00ff00ff
    let presentBuilder = do
          liftIO $ modifyIORef' calls (+ 1)
          pure (Just pb)
    found <- runReaderT (getCachedWindowIcon key presentBuilder) ctx
    void found `shouldBe` Just ()
    readIORef calls `shouldReturn` 2

    foundAgain <- runReaderT (getCachedWindowIcon key presentBuilder) ctx
    void foundAgain `shouldBe` Just ()
    readIORef calls `shouldReturn` 2

  it "prunes EWMH cache entries for closed windows while preserving live and theme entries" $ do
    ctx <- mkTestContext
    WindowIconCache {windowIconCacheEntries = entriesVar} <- runReaderT getWindowIconCache ctx
    pb1 <- pixBufFromColor 16 0xff0000ff
    pb2 <- pixBufFromColor 16 0x00ff00ff
    pb3 <- pixBufFromColor 16 0x0000ffff
    let liveKey = EWMHIconCacheKey 16 100
        closedKey = EWMHIconCacheKey 16 200
        themeKey = DesktopEntryIconCacheKey 16 "firefox"
    MV.modifyMVar_ entriesVar $
      pure
        . M.insert liveKey pb1
        . M.insert closedKey pb2
        . M.insert themeKey pb3
    pruneEWMHWindowIconCacheEntries entriesVar (Set.singleton 100)
    remaining <- M.keys <$> MV.readMVar entriesVar
    Set.fromList remaining `shouldBe` Set.fromList [liveKey, themeKey]

  it "scales large EWMH icons down to the requested size" $ do
    let w = 64
        h = 64
        pixels = replicate (w * h) (0xFF112233 :: Word64)
    withArray pixels $ \pxPtr -> do
      let icon = EWMHIcon {ewmhWidth = w, ewmhHeight = h, ewmhPixelsARGB = pxPtr}
      mPb <- getPixbufFromEWMHIcons 16 [icon]
      case mPb of
        Nothing -> expectationFailure "Expected a scaled EWMH pixbuf"
        Just pb -> do
          Gdk.pixbufGetWidth pb `shouldReturn` 16
          Gdk.pixbufGetHeight pb `shouldReturn` 16

  it "ignores malformed non-positive EWMH icon dimensions" $ do
    let malformed = [0, 16, 0xFF000000 :: Word64]
    withArray malformed $ \ptr -> do
      fptr <- newForeignPtr_ ptr
      icons <- withEWMHIcons (fptr, length malformed) pure
      icons `shouldBe` []

  it "keeps autoFillImage allocated at full size across initial show and hide/show cycles" $ do
    win <- Gtk.windowNew Gtk.WindowTypeToplevel
    Gtk.windowSetDefaultSize win 400 32
    box <- Gtk.boxNew Gtk.OrientationHorizontal 0
    wsBox <- Gtk.boxNew Gtk.OrientationHorizontal 0
    ebox <- Gtk.eventBoxNew
    da <- Gtk.drawingAreaNew
    pb <- pixBufFromColor 24 0xff0000ff
    refresh <- autoFillImage da (\_ -> pure (Just pb)) Gtk.OrientationHorizontal
    Gtk.widgetSetSizeRequest da 16 16
    Gtk.containerAdd ebox da
    Gtk.containerAdd wsBox ebox
    Gtk.containerAdd box wsBox
    Gtk.containerAdd win box
    Gtk.widgetShowAll win
    let pump = do
          hasPending <- Gtk.eventsPending
          when hasPending $ do
            _ <- Gtk.mainIterationDo False
            pump
        pumpTicks = replicateM_ 5 (pump >> threadDelay 20000 >> pump)
    pumpTicks
    alloc1 <- Gtk.widgetGetAllocation da
    Gdk.getRectangleWidth alloc1 `shouldReturn` 32
    Gdk.getRectangleHeight alloc1 `shouldReturn` 32

    Gtk.widgetHide wsBox
    pumpTicks
    styleCtx <- Gtk.widgetGetStyleContext wsBox
    Gtk.styleContextAddClass styleCtx "hidden"
    refresh
    pumpTicks
    Gtk.styleContextRemoveClass styleCtx "hidden"
    Gtk.styleContextAddClass styleCtx "active"
    Gtk.widgetShow wsBox
    pumpTicks
    alloc2 <- Gtk.widgetGetAllocation da
    Gdk.getRectangleWidth alloc2 `shouldReturn` 32
    Gdk.getRectangleHeight alloc2 `shouldReturn` 32
    Gtk.widgetDestroy win
