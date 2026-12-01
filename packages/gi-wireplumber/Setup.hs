{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

#if MIN_VERSION_haskell_gi(0,27,0)
import Data.GI.CodeGen.CabalHooks (TaggedOverride (..), TaggedPkgConfigVersions (..), setupBinding)
#else
import Data.GI.CodeGen.CabalHooks (TaggedOverride (..), setupBinding)
#endif
import qualified GI.GLib.Config as GLib
import qualified GI.GObject.Config as GObject
import qualified GI.Gio.Config as Gio

main :: IO ()
main = configureBinding $ setupBinding name version pkgName pkgVersion verbose overridesFile inheritedOverrides
  where
    name = "Wp"
    version = "0.5"
    pkgName = "gi-wireplumber"
    pkgVersion = "0.5.14.3"
    overridesFile = Just "Wp.overrides"
    verbose = False
    inheritedOverrides =
      [ TaggedOverride "inherited:GLib" GLib.overrides,
        TaggedOverride "inherited:GObject" GObject.overrides,
        TaggedOverride "inherited:Gio" Gio.overrides
      ]
#if MIN_VERSION_haskell_gi(0,27,0)
configureBinding :: ([TaggedPkgConfigVersions] -> Maybe FilePath -> IO ()) -> IO ()
configureBinding setup = setup [] Nothing
#else
configureBinding :: (Maybe FilePath -> IO ()) -> IO ()
configureBinding setup = setup Nothing
#endif
