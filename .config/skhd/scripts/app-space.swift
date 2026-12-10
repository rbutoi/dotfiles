// app-space: print the space to switch to so an app's window is on screen.
//
// Usage: app-space /Applications/Foo.app
//
// Output is the 1-based number of a space (Mission Control order, on the
// active space's display) holding one of the app's windows, ready for
// `ISSCli index <n>`. It prints nothing, and exits 0, when no switch is
// needed or possible: the app has a window on the active space already, is not
// running, has no window, or its window is on another display. The caller then
// just runs `open`.
//
// Why this exists: ISSCli can switch to a space by number, but nothing in it
// (or in the macOS CLI tools) says which space an app's window is on. That
// lives in private CoreGraphics (CGS) calls, the same ones ISS and yabai use.
// They are declared by symbol name because no public header has them.

import AppKit

@_silgen_name("CGSMainConnectionID") func CGSMainConnectionID() -> Int32
@_silgen_name("CGSGetActiveSpace") func CGSGetActiveSpace(_ cid: Int32) -> UInt64
@_silgen_name("CGSCopyManagedDisplaySpaces") func CGSCopyManagedDisplaySpaces(_ cid: Int32) -> CFArray?
@_silgen_name("CGSCopySpacesForWindows") func CGSCopySpacesForWindows(_ cid: Int32, _ mask: Int32, _ windows: CFArray) -> CFArray?

guard CommandLine.arguments.count == 2 else { exit(2) }
let appPath = URL(fileURLWithPath: CommandLine.arguments[1]).resolvingSymlinksInPath().path

guard let app = NSWorkspace.shared.runningApplications.first(where: {
    $0.bundleURL?.resolvingSymlinksInPath().path == appPath
}) else { exit(0) }

// .optionAll includes windows on other spaces, which the default list omits.
// Layer 0 keeps real windows and drops menu-bar items, tooltips and the like.
guard let info = CGWindowListCopyWindowInfo([.optionAll], kCGNullWindowID) as? [[String: Any]] else { exit(0) }
let windowIDs = info.compactMap { w -> Int? in
    guard (w[kCGWindowOwnerPID as String] as? Int32) == app.processIdentifier,
          (w[kCGWindowLayer as String] as? Int) == 0,
          let b = w[kCGWindowBounds as String] as? [String: Double],
          (b["Width"] ?? 0) > 50, (b["Height"] ?? 0) > 50
    else { return nil }
    return w[kCGWindowNumber as String] as? Int
}

let cid = CGSMainConnectionID()
let active = CGSGetActiveSpace(cid)

// Mask 7 = all spaces. A minimized window belongs to none, so it contributes
// nothing; no windows at all gives an empty result and exits quietly below.
let windowSpaces = (CGSCopySpacesForWindows(cid, 7, windowIDs as CFArray) as? [UInt64]) ?? []
if windowSpaces.isEmpty || windowSpaces.contains(active) { exit(0) }

// Number the spaces on the active space's display. A window on a different
// display matches nothing here, and plain `open` handles that case.
guard let displays = CGSCopyManagedDisplaySpaces(cid) as? [[String: Any]] else { exit(0) }
let ids = displays.compactMap {
    ($0["Spaces"] as? [[String: Any]])?.compactMap { ($0["id64"] as? NSNumber)?.uint64Value }
}.first { $0.contains(active) } ?? []
if let target = ids.firstIndex(where: windowSpaces.contains) { print(target + 1) }
