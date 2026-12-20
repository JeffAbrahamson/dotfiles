# Sway Helper Scripts

This directory contains scripts used by the Sway environment for idle handling, DPMS control, network state, and power notifications.

## Notable scripts

* [`sway-desktop-dpms-off`](sway-desktop-dpms-off), [`sway-desktop-dpms-on`](sway-desktop-dpms-on), and the [`sway-desktop-idle-*`](sway-desktop-idle-active) scripts coordinate display power and idle behavior.  [`sway-laptop-idle-active`](sway-laptop-idle-active) starts swayidle on the laptops, and [`sway-laptop-suspend`](sway-laptop-suspend) suspends them as closing the lid does.
* [`sway-idle-utils.sh`](sway-idle-utils.sh) is the shared shell glue for the desktop and laptop idle scripts, which log to `~/sway-idle`.
* [`sway-network-status`](sway-network-status), [`sway-power-monitor`](sway-power-monitor), and [`sway-power-status`](sway-power-status) feed status and notification information back into the desktop session. `sway-env-stats` also records kernel hwmon temperature channels as `temperature-*` time series, and [`sway-status`](sway-status) adds its latest readings and threshold colours to i3status's swaybar output.
