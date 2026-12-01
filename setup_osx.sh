#!/bin/sh

set -ex

# c.f.
# http://rcmdnk.github.io/blog/2015/03/22/computer-mac/
# http://tukaikta.blog135.fc2.com/blog-entry-251.html

defaults write -g AppleShowAllExtensions -bool true

defaults write NSGlobalDomain AppleKeyboardUIMode -int 3

defaults write com.apple.dock showAppExposeGestureEnabled -bool true

# suppress .DS_Store
defaults write com.apple.desktopservices DSDontWriteNetworkStores -bool true
defaults write com.apple.desktopservices DSDontWriteUSBStores -bool true

defaults write com.apple.screencapture "disable-shadow" -bool yes
defaults write com.apple.screencapture location ~/Downloads
defaults write com.apple.screencapture "show-thumbnail" -bool no
defaults write com.apple.screencapture name scr

# text becomes selectable in quicklook
defaults write com.apple.finder QLEnableTextSelection -bool true

# more items on "recent folders"
defaults write -g NSNavRecentPlacesLimit -int 20

defaults write com.apple.dock autohide -bool true
defaults write com.apple.Dock autohide-delay -float 0.03

# change speed of mission control's animation speed
#defaults write com.apple.dock expose-animation-duration -float 0.25

# https://stackoverflow.com/questions/39972335/how-do-i-press-and-hold-a-key-and-have-it-repeat-in-vscode
defaults write com.microsoft.VSCode ApplePressAndHoldEnabled -bool false
defaults write com.microsoft.VSCodeInsiders ApplePressAndHoldEnabled -bool false

defaults write NSGlobalDomain NSAutomaticQuoteSubstitutionEnabled -bool false
defaults write NSGlobalDomain NSAutomaticDashSubstitutionEnabled -bool false

# https://x.com/shimamuraakio/status/1969673675478876236
defaults write -g NSAutoFillHeuristicControllerEnabled -bool FALSE

defaults write com.apple.dt.Xcode NSUserKeyEquivalents -dict-add 'Quit Xcode' '@~Q'
defaults write com.apple.Music NSUserKeyEquivalents -dict-add 'Show Artist in Library' '@$~L'

defaults write com.apple.loginwindow TALLogoutSavesState -bool false
defaults write com.apple.loginwindow LoginwindowLaunchesRelaunchApps -bool false

# show cmd+tab app switcher in display with dock
defaults write com.apple.dock appswitcher-dock-display -bool true

killall Dock
killall SystemUIServer
