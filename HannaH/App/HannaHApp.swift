import SwiftUI

@main
struct HannaHApp: App {
    var body: some Scene {
        WindowGroup {
            PermissionGate {
                DNGPipelineView()
            }
            .preferredColorScheme(.dark)
            .statusBarHidden()
        }
    }
}
