// app-space: print how to reach an app's window with InstantSpaceSwitcher.
//
// Usage: app-space /Applications/Foo.app
//
// Output, on one line:
//   switch <n>   the app has no window on the active space, but one on space
//                <n> (1-based, in Mission Control order, same display as the
//                active space): run `ISSCli index <n>`.
//   here         the app already has a window on the active space.
//   (nothing)    unknown: not running, no windows, or the window is on
//                another display. Exit status is 1. The caller falls back.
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

func fail() -> Never { exit(1) }

guard CommandLine.arguments.count == 2 else { fail() }
let appPath = URL(fileURLWithPath: CommandLine.arguments[1]).resolvingSymlinksInPath().path

guard let app = NSWorkspace.shared.runningApplications.first(where: {
    $0.bundleURL?.resolvingSymlinksInPath().path == appPath
}) else { fail() }

// .optionAll includes windows on other spaces, which the default list omits.
// Layer 0 keeps real windows and drops menu-bar items, tooltips and the like.
guard let info = CGWindowListCopyWindowInfo([.optionAll], kCGNullWindowID) as? [[String: Any]] else { fail() }
let windowIDs = info.compactMap { w -> Int? in
    guard (w[kCGWindowOwnerPID as String] as? Int32) == app.processIdentifier,
          (w[kCGWindowLayer as String] as? Int) == 0,
          let b = w[kCGWindowBounds as String] as? [String: Double],
          (b["Width"] ?? 0) > 50, (b["Height"] ?? 0) > 50
    else { return nil }
    return w[kCGWindowNumber as String] as? Int
}
if windowIDs.isEmpty { fail() }

let cid = CGSMainConnectionID()
let active = CGSGetActiveSpace(cid)

// mask 7 = all spaces. A minimized window belongs to none, so it simply
// contributes nothing here.
var windowSpaces: [UInt64] = []
for id in windowIDs {
    if let s = CGSCopySpacesForWindows(cid, 7, [id] as CFArray) as? [UInt64] { windowSpaces += s }
}
if windowSpaces.isEmpty { fail() }
if windowSpaces.contains(active) { print("here"); exit(0) }

// Find the active space's display, then number the spaces on it.
guard let displays = CGSCopyManagedDisplaySpaces(cid) as? [[String: Any]] else { fail() }
for d in displays {
    guard let spaces = d["Spaces"] as? [[String: Any]] else { continue }
    let ids = spaces.compactMap { ($0["id64"] as? NSNumber)?.uint64Value }
    guard ids.contains(active) else { continue }
    if let target = ids.firstIndex(where: { windowSpaces.contains($0) }) {
        print("switch \(target + 1)")
        exit(0)
    }
    fail() // window is on another display: plain `open` handles that
}
fail()
