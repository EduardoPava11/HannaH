import SwiftUI

@main
struct HannaHApp: App {
    @State private var environment = AppEnvironment()

    var body: some Scene {
        WindowGroup {
            ContentView()
                .environment(environment)
                .preferredColorScheme(.dark)
                .statusBarHidden()
        }
    }
}
