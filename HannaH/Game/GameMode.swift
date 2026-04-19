import SwiftUI

/// Phase-7 scaffold: declares a GameMode protocol and a `.none` default.
/// No concrete implementations ship now. Future modes (PaletteMatch,
/// BeautyHunt, etc.) plug in without touching camera/Metal/UI shell.
protocol GameMode: Sendable {
    associatedtype Goal: Sendable
    associatedtype Score: Sendable

    var kind: GameKind { get }
    func goal() -> Goal
    func score(snapshot: CaptureSnapshot, against: Goal) -> Score
}

enum GameKind: String, CaseIterable, Codable, Sendable {
    case none
    // case paletteMatch   // Phase later: target fingerprint match
    // case beautyHunt     // Phase later: high-Birkhoff seeking
}

struct NoGame: GameMode {
    typealias Goal = Void
    typealias Score = Void

    let kind: GameKind = .none
    func goal() -> Void {}
    func score(snapshot: CaptureSnapshot, against: Void) -> Void {}
}
