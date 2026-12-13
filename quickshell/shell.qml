//@ pragma IconTheme Papirus

import Quickshell
import Quickshell.Hyprland
import Quickshell.Io
import Quickshell.Wayland
import Quickshell.Services.SystemTray
import QtQuick
import QtQuick.Shapes

// Minimal Hyprland bar: power + workspaces + centered clock, themed to
// match the waybar style.css (gb-brand: cream text, green selection,
// amber attention, warm dark surface).

Scope {
  Variants {
  id: root

  model: Quickshell.screens

  delegate: Component {
    PanelWindow {
      id: bar
      required property var modelData
      screen: modelData
      readonly property HyprlandMonitor screenMonitor: Hyprland.monitorFor(screen)
      // Hide the bar on the small side monitor (HDMI-A-1, left of DP-1): it only
      // held a reduced module set, and the 4K DP-1 bar is the one that matters.
      visible: !screenMonitor || screenMonitor.name !== "HDMI-A-1"

      function cleanTitle(title) {
        if (!title) return ""
        title = title.replace(/ - Mozilla Firefox$/, "")
        title = title.replace(/ \u2014 Mozilla Firefox$/, "")
        title = title.replace(/ - Emacs$/, "")
        title = title.replace(/ \u2014 kitty$/, "")
        if (title.length > 64) title = title.substring(0, 64) + "..."
        return title
      }

      // Title of the focused window. The bar now renders only on DP-1, so show
      // the active window even when focus is on the small HDMI-A-1 monitor.
      readonly property string windowTitle: {
        var t = Hyprland.activeToplevel
        if (!t) return ""
        return cleanTitle(t.title)
      }

      readonly property string btScript: Quickshell.env("HOME") + "/git/gbastkowski/dotfiles/.config/waybar/scripts/bluetooth-status.sh"
      readonly property string volScript: Quickshell.env("HOME") + "/git/gbastkowski/dotfiles/.config/waybar/scripts/volume-status.sh"
      readonly property string sysScript: Quickshell.env("HOME") + "/.config/quickshell/scripts/system-status.sh"
      readonly property string monitorScript: Quickshell.env("HOME") + "/.local/bin/monitor-control"

      anchors {
        top: true
        left: true
        right: true
      }

      implicitHeight: 40
      color: Qt.rgba(44 / 255, 46 / 255, 43 / 255, 0.62)

      // Far left: power menu button (matches waybar `custom/shutdown`).
      Rectangle {
        id: powerButton
        anchors {
          left: parent.left
          leftMargin: 12
          verticalCenter: parent.verticalCenter
        }
        height: 28
        width: powerIcon.implicitWidth + 28 // waybar padding: 0 14px
        radius: 10
        color: powerMouse.containsMouse ? "#f0ad5a" : "transparent"

        Behavior on color {
          ColorAnimation { duration: 120 }
        }

        Text {
          id: powerIcon
          anchors.centerIn: parent
          text: "\uf011" //  nerd font power symbol
          color: powerMouse.containsMouse ? "#161411" : "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
          font.weight: Font.Bold

          Behavior on color {
            ColorAnimation { duration: 120 }
          }
        }

        MouseArea {
          id: powerMouse
          anchors.fill: parent
          hoverEnabled: true
          onClicked: Quickshell.execDetached(["/home/gunnar/.local/bin/power-menu"])
        }
      }

      // Left: workspaces (after power button)
      Row {
        id: workspaceRow
        anchors {
          left: powerButton.right
          leftMargin: 10
          verticalCenter: parent.verticalCenter
        }
        spacing: 3

        Repeater {
          model: Hyprland.workspaces

          delegate: Rectangle {
            required property var modelData
            visible: {
              if (modelData.monitor) {
                return screenMonitor && modelData.monitor.name === screenMonitor.name
              }
              // Special (scratchpad) workspaces have no monitor; show on the focused screen.
              return screenMonitor && screenMonitor.focused
            }
            height: 28
            radius: 1
            implicitWidth: label.implicitWidth + 20 // horizontal padding

            property bool active: modelData.active
            property bool urgent: modelData.urgent
            property bool hovered: mouseArea.containsMouse

            // Same frame language as the window switcher: the active workspace gets
            // the diagonal ff3d00 frame; inactive workspaces a subtle #514b44 frame.
            color: urgent ? "#c65d4a" : (hovered ? Qt.rgba(224 / 255, 170 / 255, 86 / 255, 0.20) : "transparent")

            Behavior on color {
              ColorAnimation { duration: 120 }
            }

            Shape {
              id: wsFrame
              anchors.fill: parent
              visible: active

              ShapePath {
                fillRule: ShapePath.OddEvenFill
                strokeWidth: 0

                fillGradient: LinearGradient {
                  x1: 0
                  y1: 0
                  x2: wsFrame.width
                  y2: wsFrame.height
                  GradientStop { position: 0.0; color: "#ff3d00" }
                  GradientStop { position: 0.33; color: Qt.rgba(255 / 255, 61 / 255, 0 / 255, 0.2) }
                  GradientStop { position: 0.66; color: Qt.rgba(255 / 255, 61 / 255, 0 / 255, 0.2) }
                  GradientStop { position: 1.0; color: "#ff3d00" }
                }

                startX: 0
                startY: 0
                PathLine { x: wsFrame.width; y: 0 }
                PathLine { x: wsFrame.width; y: wsFrame.height }
                PathLine { x: 0; y: wsFrame.height }
                PathLine { x: 0; y: 0 }

                PathMove { x: 2; y: 2 }
                PathLine { x: wsFrame.width - 2; y: 2 }
                PathLine { x: wsFrame.width - 2; y: wsFrame.height - 2 }
                PathLine { x: 2; y: wsFrame.height - 2 }
                PathLine { x: 2; y: 2 }
              }
            }

            Rectangle {
              anchors.fill: parent
              visible: !active && !urgent
              color: "transparent"
              border.width: 1
              border.color: "#514b44"
              radius: 1
            }

            Text {
              id: label
              anchors.centerIn: parent
              text: modelData.name === "special:magic" ? "M" : modelData.name
              color: urgent ? "#fff5f0" : "#f3efe5"
              font.family: "Ubuntu Nerd Font"
              font.pixelSize: 20
              font.bold: true
              font.weight: Font.Bold

              Behavior on color {
                ColorAnimation { duration: 120 }
              }
            }

            MouseArea {
              id: mouseArea
              anchors.fill: parent
              hoverEnabled: true
              onClicked: modelData.activate()
            }
          }
        }
      }

      // Current window title (matches waybar hyprland/window)
      Text {
        id: windowTitleLabel
        anchors {
          left: workspaceRow.right
          leftMargin: 12
          verticalCenter: parent.verticalCenter
        }
        text: windowTitle
        color: "#f3efe5"
        font.family: "Ubuntu Nerd Font"
        font.pixelSize: 20
        font.bold: true
        font.weight: Font.Bold
        elide: Text.ElideRight
        width: Math.min(implicitWidth, 420)
        maximumLineCount: 1
      }

      // Centered: clock + weather (matches waybar modules-center order)
      Row {
        id: centerRow
        anchors {
          horizontalCenter: parent.horizontalCenter
          verticalCenter: parent.verticalCenter
        }
        spacing: 32

        Text {
          id: clock
          text: "\uf017  --:-- | --/--"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
          font.bold: true
          font.weight: Font.Bold

          function update() {
            var now = new Date();
            clock.text = "\uf017  " + Qt.formatTime(now, "HH:mm") + " | " + Qt.formatDate(now, "MMM d");
          }

          Timer {
            interval: 1000
            running: true
            repeat: true
            onTriggered: clock.update()
            Component.onCompleted: clock.update()
          }
        }

        // Weather: icon + temp, refreshed every 15 minutes.
        Text {
          id: weatherLabel
          text: "\uf0c2  --"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
          font.bold: true
          font.weight: Font.Bold

          MouseArea {
            id: weatherMouse
            anchors.fill: parent
            hoverEnabled: true
          }
        }
      }
      // Weather data: run the shared weather-status.sh and parse its JSON.
      Process {
        id: weatherProcess
        command: ["bash", Quickshell.env("HOME") + "/git/gbastkowski/dotfiles/.config/waybar/scripts/weather-status.sh"]
        stdout: StdioCollector {
          onStreamFinished: {
            var parsed = null
            try {
              parsed = JSON.parse(text)
            } catch (e) {}
            if (parsed && parsed.text) {
              weatherLabel.text = parsed.text
              weatherTooltipText.text = parsed.tooltip || ""
            } else {
              weatherLabel.text = "\uf0c2  --"
              weatherTooltipText.text = ""
            }
          }
        }
      }

      Timer {
        interval: 900000 // 15 minutes
        running: true
        repeat: true
        onTriggered: weatherProcess.exec(["bash", Quickshell.env("HOME") + "/git/gbastkowski/dotfiles/.config/waybar/scripts/weather-status.sh"])
        Component.onCompleted: weatherProcess.exec(["bash", Quickshell.env("HOME") + "/git/gbastkowski/dotfiles/.config/waybar/scripts/weather-status.sh"])
      }

      // Hover tooltip with the full weather details.
      PopupWindow {
        id: weatherTooltip
        visible: weatherMouse.containsMouse && weatherTooltipText.text !== ""
        anchor.window: bar
        anchor.rect.x: weatherLabel.mapToItem(null, 0, 0).x
        anchor.rect.y: bar.height + 4
        color: Qt.rgba(44 / 255, 46 / 255, 43 / 255, 1.0)

        Text {
          id: weatherTooltipText
          text: ""
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 14
          padding: 10
        }
      }

      // Right: system modules (network, bluetooth, volume, disk, load, temp, cpu, memory)
      Row {
        id: sysRow
        anchors {
          right: trayRow.left
          rightMargin: 14
          verticalCenter: parent.verticalCenter
        }
        spacing: 14
        visible: screenMonitor && screenMonitor.name === "DP-1"
        // Portable monitor toggle (UPERFECT) — only on the main DP-1 bar.
        Text {
          id: monitorToggle
          text: "\uf108"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20

          MouseArea {
            id: monitorMouse
            anchors.fill: parent
            hoverEnabled: true
            onClicked: Quickshell.execDetached(["bash", monitorScript, "toggle"])
          }
        }

        Text {
          id: netLabel
          text: "\uf0ac"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
        }

        Text {
          id: bluetoothLabel
          text: "󰂲"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20

          MouseArea {
            id: bluetoothMouse
            anchors.fill: parent
            hoverEnabled: true
            onClicked: Quickshell.execDetached(["bash", btScript, "--toggle"])
          }
        }

        Text {
          id: volumeLabel
          text: "\uf028"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20

          MouseArea {
            id: volumeMouse
            anchors.fill: parent
            hoverEnabled: true
            onClicked: Quickshell.execDetached(["wpctl", "set-mute", "@DEFAULT_AUDIO_SINK@", "toggle"])
          }

          WheelHandler {
            onWheel: function (event) {
              if (event.angleDelta.y > 0)
                Quickshell.execDetached(["wpctl", "set-volume", "-l", "1.5", "@DEFAULT_AUDIO_SINK@", "5%+"])
              else
                Quickshell.execDetached(["wpctl", "set-volume", "@DEFAULT_AUDIO_SINK@", "5%-"])
            }
          }
        }

        Text {
          id: diskLabel
          text: "󰋊 --"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
        }

        Text {
          id: loadLabel
          text: "\uf080 --"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
        }

        Text {
          id: tempLabel
          text: "\uf2c9 --"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
        }

        Text {
          id: cpuLabel
          text: "\uf2db --"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
        }

        Text {
          id: memLabel
          text: "󰍛 --"
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 20
        }
      }

      // System stats: network, disk, load, temperature, cpu, memory (3s poll).
      Process {
        id: sysProcess
        command: ["bash", sysScript]
        stdout: StdioCollector {
          onStreamFinished: {
            var d = null
            try { d = JSON.parse(text) } catch (e) {}
            if (!d) return
            if (d.netTooltip === "Disconnected") {
              netLabel.text = "\uf0ac"
            } else {
              netLabel.text = d.netWifi ? "󰤨" : "󰈀"
            }
            diskLabel.text = "󰋊 " + d.diskPct + "%"
            loadLabel.text = "\uf080 " + d.load
            tempLabel.text = "\uf2c9 " + d.temp + "°C"
            cpuLabel.text = "\uf2db " + d.cpu + "%"
            memLabel.text = "󰍛 " + d.memPct + "%"
          }
        }
      }

      Timer {
        interval: 3000
        running: true
        repeat: true
        onTriggered: sysProcess.exec(["bash", sysScript])
        Component.onCompleted: sysProcess.exec(["bash", sysScript])
      }

      // Bluetooth status (5s poll) + tooltip.
      Process {
        id: bluetoothProcess
        command: ["bash", btScript]
        stdout: StdioCollector {
          onStreamFinished: {
            var d = null
            try { d = JSON.parse(text) } catch (e) {}
            if (d && d.text) {
              bluetoothLabel.text = d.text
              bluetoothTipText.text = d.tooltip || ""
            }
          }
        }
      }

      Timer {
        interval: 5000
        running: true
        repeat: true
        onTriggered: bluetoothProcess.exec(["bash", btScript])
        Component.onCompleted: bluetoothProcess.exec(["bash", btScript])
      }

      PopupWindow {
        id: bluetoothTooltip
        visible: bluetoothMouse.containsMouse && bluetoothTipText.text !== ""
        anchor.window: bar
        anchor.rect.x: bluetoothLabel.mapToItem(null, 0, 0).x
        anchor.rect.y: bar.height + 4
        color: Qt.rgba(44 / 255, 46 / 255, 43 / 255, 1.0)

        Text {
          id: bluetoothTipText
          text: ""
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 14
          padding: 10
        }
      }

      // Volume status (1s poll) + tooltip.
      Process {
        id: volumeProcess
        command: ["bash", volScript]
        stdout: StdioCollector {
          onStreamFinished: {
            var d = null
            try { d = JSON.parse(text) } catch (e) {}
            if (!d) return
            var label = d.text || "\uf028"
            var m = (d.tooltip || "").match(/Volume: (\d+)%/)
            if (m) label += " " + m[1] + "%"
            volumeLabel.text = label
            volumeTipText.text = d.tooltip || ""
          }
        }
      }

      Timer {
        interval: 1000
        running: true
        repeat: true
        onTriggered: volumeProcess.exec(["bash", volScript])
        Component.onCompleted: volumeProcess.exec(["bash", volScript])
      }

      PopupWindow {
        id: volumeTooltip
        visible: volumeMouse.containsMouse && volumeTipText.text !== ""
        anchor.window: bar
        anchor.rect.x: volumeLabel.mapToItem(null, 0, 0).x
        anchor.rect.y: bar.height + 4
        color: Qt.rgba(44 / 255, 46 / 255, 43 / 255, 1.0)

        Text {
          id: volumeTipText
          text: ""
          color: "#f3efe5"
          font.family: "Ubuntu Nerd Font"
          font.pixelSize: 14
          padding: 10
        }
      }

      // Right: system tray
      Row {
        id: trayRow
        anchors {
          right: parent.right
          rightMargin: 12
          verticalCenter: parent.verticalCenter
        }
        spacing: 6

        Repeater {
          model: SystemTray.items ? SystemTray.items.values : []

          delegate: Item {
            required property var modelData
            width: 22
            height: 22

            Image {
              id: trayIcon
              anchors.centerIn: parent
              width: 20
              height: 20
              source: modelData.icon
              smooth: true
              visible: status === Image.Ready
            }

            Text {
              anchors.centerIn: parent
              text: "?"
              color: "#d8d0bf"
              font.family: "Ubuntu Nerd Font"
              font.pixelSize: 14
              visible: trayIcon.status !== Image.Ready
            }

            MouseArea {
              anchors.fill: parent
              acceptedButtons: Qt.LeftButton | Qt.MiddleButton | Qt.RightButton
              onClicked: function (mouse) {
                if (!modelData) return
                if (mouse.button === Qt.LeftButton) modelData.activate()
                else if (mouse.button === Qt.MiddleButton) modelData.secondaryActivate()
              }
            }
          }
        }
      }
    }
  }
}

  // ── macOS-style window switcher (Super+Tab) ──────────────────────────────
  PanelWindow {
    id: switcher

    readonly property var targetScreen: {
      // Always show on the largest (4K) monitor, regardless of which has focus.
      var list = Quickshell.screens;
      var best = null;
      for (var i = 0; i < list.length; i++) {
        if (!best || (list[i].width * list[i].height) > (best.width * best.height))
          best = list[i];
      }
      return best;
    }

    screen: targetScreen
    anchors { top: true; bottom: true; left: true; right: true }
    color: "transparent"
    visible: false
    focusable: true
    exclusionMode: ExclusionMode.Ignore
    WlrLayershell.layer: WlrLayer.Overlay
    WlrLayershell.keyboardFocus: WlrKeyboardFocus.Exclusive

    property bool active: false
    property int selected: 0
    property var wins: []

    function iconFor(cls) {
      if (!cls) return "";
      var e = DesktopEntries.byId(cls);
      if (!e) e = DesktopEntries.heuristicLookup(cls);
      var icon = (e && e.icon) ? e.icon : cls;
      return Quickshell.iconPath(icon, true);
    }

    function rebuild() {
      var out = [];
      var vals = Hyprland.toplevels.values || [];
      for (var i = 0; i < vals.length; i++) {
        var t = vals[i];
        if (!t) continue;
        var ws = t.workspace;
        var wsname = ws && ws.name ? ws.name : "";
        if (wsname.indexOf("special:") === 0) continue;
        var ipc = t.lastIpcObject || {};
        out.push({
          address: t.address || "",
          title: t.title || ipc.class || "window",
          cls: ipc.class || "",
          focusId: (typeof ipc.focusHistoryID === "number" ? ipc.focusHistoryID : 9999)
        });
      }
      out.sort(function(a, b) { return a.focusId - b.focusId; });
      wins = out;
    }

    function showSwitcher() {
      rebuild();
      if (wins.length === 0) return;
      selected = wins.length > 1 ? 1 : 0;
      active = true;
      visible = true;
      keySink.forceActiveFocus();
    }

    function next() {
      if (!active) { showSwitcher(); return; }
      if (wins.length) selected = (selected + 1) % wins.length;
    }
    function prev() {
      if (!active) { showSwitcher(); return; }
      if (wins.length) selected = (selected - 1 + wins.length) % wins.length;
    }

    function commit() {
      if (!active) return;
      var w = wins[selected];
      active = false;
      if (w && w.address)
        Quickshell.execDetached(["hyprctl", "dispatch", "hl.dsp.focus({ window = 'address:0x" + w.address + "' })"]);
      visible = false;
    }
    function cancel() { active = false; visible = false; }


    Item {
      id: keySink
      anchors.fill: parent
      focus: true

      Keys.onPressed: function (event) {
        if (!switcher.active) return;
        if (event.key === Qt.Key_Tab) { switcher.next(); event.accepted = true; }
        else if (event.key === Qt.Key_Backtab) { switcher.prev(); event.accepted = true; }
        else if (event.key === Qt.Key_Escape) { switcher.cancel(); event.accepted = true; }
        else if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter) { switcher.commit(); event.accepted = true; }
        else if (event.key >= Qt.Key_1 && event.key <= Qt.Key_6) {
          var idx = event.key - Qt.Key_1;
          if (idx < switcher.wins.length) { switcher.selected = idx; switcher.commit(); }
          event.accepted = true;
        }
      }
      Keys.onReleased: function (event) {
        if (!switcher.active) return;
        if (event.key === Qt.Key_Super_L || event.key === Qt.Key_Super_R || event.key === Qt.Key_Meta) {
          switcher.commit();
          event.accepted = true;
        }
      }

      Rectangle { anchors.fill: parent; color: Qt.rgba(0, 0, 0, 0.45) }

      Row {
        anchors.centerIn: parent
        spacing: 20
        Repeater {
          model: switcher.wins
          delegate: Rectangle {
            required property var modelData
            required property int index
            width: 340
            height: 240
            radius: 1
            color: "transparent"

            // Active frame: diagonal top-left -> bottom-right ff3d00 gradient
            // (same colours as the Hyprland active border, 2px)
            Shape {
              id: frame
              anchors.fill: parent
              visible: index === switcher.selected

              ShapePath {
                fillRule: ShapePath.OddEvenFill
                strokeWidth: 0

                fillGradient: LinearGradient {
                  x1: 0
                  y1: 0
                  x2: frame.width
                  y2: frame.height
                  GradientStop { position: 0.0; color: "#ff3d00" }
                  GradientStop { position: 0.33; color: Qt.rgba(255 / 255, 61 / 255, 0 / 255, 0.2) }
                  GradientStop { position: 0.66; color: Qt.rgba(255 / 255, 61 / 255, 0 / 255, 0.2) }
                  GradientStop { position: 1.0; color: "#ff3d00" }
                }

                startX: 0
                startY: 0
                PathLine { x: frame.width; y: 0 }
                PathLine { x: frame.width; y: frame.height }
                PathLine { x: 0; y: frame.height }
                PathLine { x: 0; y: 0 }

                PathMove { x: 2; y: 2 }
                PathLine { x: frame.width - 2; y: 2 }
                PathLine { x: frame.width - 2; y: frame.height - 2 }
                PathLine { x: 2; y: frame.height - 2 }
                PathLine { x: 2; y: 2 }
              }
            }

            // Inactive frame
            Rectangle {
              anchors.fill: parent
              visible: index !== switcher.selected
              color: "transparent"
              border.width: 2
              border.color: "#514b44"
              radius: 1
            }

            Rectangle {
              anchors.fill: parent
              anchors.margins: 2
              radius: 1
              color: Qt.rgba(44 / 255, 46 / 255, 43 / 255, 0.97)
            }

            Image {
              anchors.horizontalCenter: parent.horizontalCenter
              y: 38
              width: 90
              height: 90
              source: switcher.iconFor(modelData.cls)
              visible: source !== ""
              smooth: true
            }

            Text {
              anchors.horizontalCenter: parent.horizontalCenter
              y: 142
              width: parent.width - 36
              text: modelData.title
              color: "#f3efe5"
              font.family: "Ubuntu Nerd Font"
              font.pixelSize: 24
              font.bold: true
              horizontalAlignment: Text.AlignHCenter
              elide: Text.ElideRight
              maximumLineCount: 2
              wrapMode: Text.Wrap
            }
          }
        }
      }
    }
  }

  IpcHandler {
    target: "switcher"
    function toggle(): void { if (switcher.active) switcher.next(); else switcher.showSwitcher(); }
    function next(): void { switcher.next(); }
    function prev(): void { switcher.prev(); }
    function commit(): void { switcher.commit(); }
    function cancel(): void { switcher.cancel(); }
  }
}
