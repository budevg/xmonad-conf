#!/bin/bash

IS_NIXOS=0
SW=""
if [ -f /etc/NIXOS ]; then
    IS_NIXOS=1
    SW="/run/current-system/sw"
fi

xdg-user-dirs-update
dbus-launch
exo-open $SW/etc/xdg/autostart/xfsettingsd.desktop
exo-open $SW/etc/xdg/autostart/xfce4-power-manager.desktop
# xscreensaver -no-splash &
# xfce4-panel &
monitor_width=$(xrandr --listactivemonitors | awk '$1 == "0:" { split($3, size, "/"); print size[1]; exit }')
tray_x=$(( ${monitor_width:-1920} - 12 * 16 ))
stalonetray --geometry "12x1+${tray_x}+0" --grow-gravity NE --icon-gravity NE \
            --icon-size 16 --slot-size 16x17 --window-strut top \
            --transparent --tint-color '#191970' --tint-level 127 &
nm-applet &
xcompmgr -n &
exo-open $SW/etc/xdg/autostart/polkit-gnome-authentication-agent-1.desktop
# exo-open $SW/etc/xdg/autostart/xfce4-notifyd.desktop
if [ $IS_NIXOS -eq 0 ]; then
    update-notifier &
fi
map_keys.sh

exec ~/.xmonad/xmonad-x86_64-linux


# xfce-base.sh
# xdg-user-dirs-update
# dbus-launch
# xfsettingsd
# xfce4-panel &

# xfce-extras.sh
# system-config-printer-applet &
# xfce4-volumed
# xfce4-power-manager
# xscreensaver -no-splash &
# update-notifier &
# nm-applet &
# /usr/lib/policykit-1-gnome/polkit-gnome-authentication-agent-1 &
