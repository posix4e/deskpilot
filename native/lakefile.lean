import Lake
open Lake DSL

package «deskpilot_sys»

lean_lib «DeskPilotSys» where
  roots := #[`DeskPilotSys]

target dp_sys_dylib pkg : System.FilePath := do
  let dylibFile := pkg.staticLibDir / "libdeskpilot_sys_mac.dylib"
  let srcJob ← inputTextFile <| pkg.dir / "dp_sys.m"
  let hdrJob ← inputTextFile <| pkg.dir / "dp_sys.h"
  let depJob := srcJob.zipWith (fun s _ => s) hdrJob
  buildFileAfterDep dylibFile depJob fun srcFile => do
    createParentDirs dylibFile
    proc {
      cmd := "/usr/bin/clang"
      args := #["-dynamiclib", "-x", "objective-c", "-fobjc-arc", "-O2",
                "-I", pkg.dir.toString,
                "-install_name", "@rpath/libdeskpilot_sys_mac.dylib",
                "-framework", "Foundation",
                "-framework", "IOKit",
                "-framework", "CoreGraphics",
                "-framework", "ColorSync",
                "-framework", "AppKit",
                "-framework", "Security",
                "-framework", "ServiceManagement",
                "-o", dylibFile.toString, srcFile.toString]
    }

target dp_lean_ffi_o pkg : System.FilePath := do
  let oFile := pkg.buildDir / "c" / "dp_lean_ffi.o"
  let srcJob ← inputTextFile <| pkg.dir / "dp_lean_ffi.c"
  let hdrJob ← inputTextFile <| pkg.dir / "dp_sys.h"
  let depJob := srcJob.zipWith (fun s _ => s) hdrJob
  let leanInc := (← getLeanIncludeDir).toString
  buildFileAfterDep oFile depJob fun srcFile => do
    createParentDirs oFile
    proc {
      cmd := "/usr/bin/clang"
      args := #["-c", "-O2",
                "-I", leanInc,
                "-I", pkg.dir.toString,
                "-o", oFile.toString, srcFile.toString]
    }

extern_lib libdeskpilot_sys pkg := do
  let name := nameToStaticLib "deskpilot_sys"
  let dylib ← dp_sys_dylib.fetch
  let ffiO ← dp_lean_ffi_o.fetch
  let orderedFfi := ffiO.zipWith (fun o _ => o) dylib
  buildStaticLib (pkg.staticLibDir / name) #[orderedFfi]
