cask "rex" do
  version "1.0.0,2275"
  sha256 "6c3919eec1b5cca825a98fcbbcc49369d9663ae091cf3ec81db4a14d40a46dbd"

  url "https://blob.superlogical.com/public/rex-app/stable/Rex-#{version.csv.first}-#{version.csv.second}.dmg"
  name "Rex"
  desc "Terminal with a built-in multiplexer, built on libghostty"
  homepage "https://www.superlogical.com/rex"

  livecheck do
    url "https://blob.superlogical.com/public/rex-app/stable/appcast.xml"
    strategy :sparkle
  end

  auto_updates true
  depends_on macos: ">= :sequoia"

  app "Rex.app"
  binary "#{appdir}/Rex.app/Contents/Helpers/Rex Server.rex/Contents/MacOS/rex"

  zap trash: [
    "~/Library/Application Support/com.superlogical.rex",
    "~/Library/Application Support/rex",
    "~/Library/Caches/com.superlogical.rex",
    "~/Library/HTTPStorages/com.superlogical.rex",
    "~/Library/Preferences/com.superlogical.rex.plist",
    "~/Library/Saved Application State/com.superlogical.rex.savedState",
  ]
end
