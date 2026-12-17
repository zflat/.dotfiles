import GLib from 'gi://GLib';
import Meta from 'gi://Meta';
import Shell from 'gi://Shell';

import * as Main from 'resource:///org/gnome/shell/ui/main.js';
import { Extension } from 'resource:///org/gnome/shell/extensions/extension.js';

/**
 * # Raise-Apps
 * Script that will install a keyboard shortcut to raise the
 * corresponding open application. This is an alternative to using
 * wmctrl
 *
 * ## Installation from source
 * - Copy or symlink parent directory to "$HOME/.local/share/gnome-shell/extensions"
 * - Log out and log back in
 * - Compile the schema
 *   ```
 *   glib-compile-schemas ~/.local/share/gnome-shell/extensions/raise-apps@dotfiles.repo/schemas
 *   ```
 * - Verify
 *   ```
 *   gnome-extensions info raise-apps@dotfiles.repo
 *   ```
 * - Enable
 *   ```
 *   gnome-extensions enable raise-apps@dotfiles.repo
 *   ```
 *
 * ## Development workflow
 *
 * - View journalctl logs
 *   ```
 *   journalctl --user -f -o cat /usr/bin/gnome-shell
 *   ```
 *   - Also view `sudo journalctl /usr/bin/gnome-shell`
 * - Reload the extension after making changes
 *   ```
 *   glib-compile-schemas ~/.local/share/gnome-shell/extensions/raise-apps@dotfiles.repo/schemas && gnome-extensions reset raise-apps@dotfiles.repo
 *   ```
 *   - https://gjs.guide/extensions/development/debugging.html
 * - Run a nested GNOME Shell for testing
 *   ```
 *   dbus-run-session -- gnome-shell --nested --wayland
 *   ```
 */
export default class RaiseAppsExtension extends Extension {

  enable() {
    this._settings = this.getSettings('org.gnome.shell.extensions.raise-apps');
    this._addBinding('raise-browser', 'browser-classes');
    this._addBinding('raise-chat', 'chat-classes');
    this._addBinding('raise-editor', 'editor-classes');
    this._addBinding('raise-ide', 'ide-classes');
    this._addBinding('raise-terminal', 'terminal-classes');
    if(this._haveOther()) {
      this._addBinding('raise-other', 'other-classes');
    }
  }

  disable() {
    [
      'raise-browser',
      'raise-editor',
      'raise-chat',
      'raise-ide',
      'raise-terminal',
    ].forEach(binding => {
      Main.wm.removeKeybinding(binding);
    });
    if(this._haveOther()) {
      Main.wm.removeKeybinding('raise-other');
    }
    this._settings = null;
  }

  _haveOther() {
    return this._settings.get_boolean('enable-other') && this._settings.get_strv('other-classes').length > 0;
  }

  _addBinding(name, classesKey) {
    // addKeybinding signature
    // https://gitlab.gnome.org/GNOME/gnome-shell/-/blob/main/js/ui/windowManager.js?ref_type=heads#L1106
    // https://github.com/gjsify/gnome-shell/blob/6047f4e70c47d630814ea9b25ce040893a6b8797/packages/gnome-shell/src/ui/windowManager.d.ts#L59
    Main.wm.addKeybinding(
      name,
      this._settings,
      Meta.KeyBindingFlags.NONE, // https://gnome.pages.gitlab.gnome.org/mutter/meta/flags.KeyBindingFlags.html
      Shell.ActionMode.NORMAL, // Use `g-ir-inspect Shell` to view API defined at https://gitlab.gnome.org/GNOME/gnome-shell/-/blob/main/src/shell-action-modes.h?ref_type=heads
      () => {
        this._raiseApplication(
          this._settings.get_strv(classesKey)
        );
      }
    );
  }

  _matchingWindow(window, classNames) {
    const wmClass = window.get_wm_class();
    if (!wmClass) {
      return false;
    }
    const lower = wmClass.toLowerCase();
    return classNames.some(name =>
      lower.includes(name.toLowerCase())
    );
  }

  _isWindowReachable(window) {
    if (!window.located_on_workspace(global.workspace_manager.get_active_workspace())) {
      // Not on the current workspace
      return false;
    }
    return this._isWindowVisible(window);
  }

  _isWindowVisible(window, monitor) {
    if(monitor === undefined) {
      monitor = window.get_monitor();
    }
    if (monitor < 0 || monitor >= global.display.get_n_monitors()) {
      return false;
    }
    const workspace = window.get_workspace();
    const workArea = workspace.get_work_area_for_monitor(monitor);
    const frame = window.get_frame_rect();
    return !(
      ((frame.x + frame.width) <= workArea.x) ||
        (frame.x >= (workArea.x + workArea.width)) ||
        ((frame.y + frame.height) <= workArea.y) ||
        (frame.y >= (workArea.y + workArea.height))
    );
  }

  _ensureWindowReachable(window, monitor, workspace) {
    console.warn(`Raise-Apps _ensureWindowReachable`);

    if(workspace === undefined) {
      workspace = global.workspace_manager.get_active_workspace();
    }

    // Ensure the window is on the (active) workspace
    if (!window.located_on_workspace(workspace)) {
      console.warn(`Raise-Apps _ensureWindowReachable change_workspace`);
      window.change_workspace(workspace);
    }

    if(monitor === undefined) {
      monitor = global.display.get_current_monitor();
    }

    // Ensure the window is on the (current) monitor
    if(monitor !== window.get_monitor()) {
      console.warn(`Raise-Apps _ensureWindowReachable move_to_monitor`);
      window.move_to_monitor(monitor);
    }

    if (window.fullscreen) {
      console.warn(`Raise-Apps _ensureWindowReachable exit window.fullscreen`);
      return;
    }


    // Unminimize in case the application reports stale frame position
    // while minimized
    if (window.minimized) {
      console.warn(`Raise-Apps _ensureWindowReachable unminimize`);
      Main.wm.skipNextEffect(window.get_compositor_private());
      window.unminimize();
    }
    
    
    console.warn(
      `Raise-Apps _ensureWindowReachable monitor=${window.get_monitor()} workspace=${window.get_workspace().index()} minimized=${window.minimized} frame.width=${window.get_frame_rect().width} frame.height=${window.get_frame_rect().height}`);

    // window.activate(global.get_current_time());
    Main.activateWindow(window, global.get_current_time());
    
    if (window.maximized_horizontally || window.maximized_vertically) {
      console.warn(`Raise-Apps _ensureWindowReachable exit window.maxed`);
      //return;
    }


    console.warn(
      `Raise-Apps _ensureWindowReachable monitor=${window.get_monitor()} workspace=${window.get_workspace().index()} minimized=${window.minimized} frame.width=${window.get_frame_rect().width} frame.height=${window.get_frame_rect().height}`);


    const workArea = workspace.get_work_area_for_monitor(monitor);
    const frame = window.get_frame_rect();

    const x = Math.max(
      workArea.x,
      workArea.x + Math.floor((workArea.width - frame.width) / 2)
    );

    const y = Math.max(
      workArea.y,
      workArea.y + Math.floor((workArea.height - frame.height) / 2)
    );

    console.warn(`Raise-Apps _ensureWindowReachable move_frame x=${x} y=${y}`);
    window.move_frame(true, x, y);
  }

  _raiseApplication(classNames) {
    // Get window in most recently used order and find the most recent match
    // See Meta.Window GObject documentation https://gnome.pages.gitlab.gnome.org/mutter/meta/class.Window.html
    const windows = global.display.get_tab_list(Meta.TabList.NORMAL_ALL, null);
    const matches = windows.filter(win => this._matchingWindow(win, classNames));
    if (matches.length === 0) {
      const winClassNames = windows.map((win) => win.get_wm_class());
      console.warn(`Raise-Apps classNames [${classNames.join(",")}] did not match found windows [${winClassNames.join(",")}].`);
      return;
    }

    const focusedWindow = global.display.focus_window;
    let target = matches[0];

    // If currently focused window is one of the matching windows,
    // activate the next most recently used window.
    if (focusedWindow && this._matchingWindow(focusedWindow, classNames)) {
      if (matches.length === 1) {
        focusedWindow.minimize();
        return;
      }
      const currentIndex = matches.indexOf(focusedWindow);
      if (currentIndex >= 0) {
        target = matches[(currentIndex + 1) % matches.length];
      }
    }


    console.warn(
      `Raise-Apps before activate monitor=${target.get_monitor()} workspace=${target.get_workspace().index()} minimized=${target.minimized} frame.width=${target.get_frame_rect().width} frame.height=${target.get_frame_rect().height} showing=${target.showing_on_its_workspace()} has_focus=${target.has_focus()} focusIsTarget=${global.display.get_focus_window() === target}`);

    try {
      // See https://github.com/gjsify/gnome-shell/blob/6047f4e70c47d630814ea9b25ce040893a6b8797/packages/gnome-shell/src/ui/main.d.ts#L191
      //Main.activateWindow(target, global.get_current_time());
      
      
      
      const ws = target.get_workspace();
      const activeWs = global.workspace_manager.get_active_workspace();

      if (activeWs === ws) {
        Main.activateWindow(target);
      } else {
        console.warn(`Raise-Apps activate with focus workspace`);
        // If the selected window is on a different workspace, we don't
        // want it to disappear, then slide in with the workspace; instead,
        // always activate it on the active workspace ...
        activeWs.activate_with_focus(target, global.get_current_time());

        console.warn(`Raise-Apps actionMoveWindow`);
        // ... then slide it over to the original workspace if necessary
        Main.wm.actionMoveWindow(target, ws);
      }
      
      
    } catch (e) {
      console.error(e);
    }
    
    
    console.warn(
      `Raise-Apps after activate  monitor=${target.get_monitor()} workspace=${target.get_workspace().index()} minimized=${target.minimized} frame.width=${target.get_frame_rect().width} frame.height=${target.get_frame_rect().height} showing=${target.showing_on_its_workspace()} has_focus=${target.has_focus()} focusIsTarget=${global.display.get_focus_window() === target}`);


    target.focus(global.get_current_time());
    // target.raise();


    console.warn(
      `Raise-Apps after focus  monitor=${target.get_monitor()} workspace=${target.get_workspace().index()} minimized=${target.minimized} frame.width=${target.get_frame_rect().width} frame.height=${target.get_frame_rect().height} showing=${target.showing_on_its_workspace()} has_focus=${target.has_focus()} focusIsTarget=${global.display.get_focus_window() === target}`);

    GLib.idle_add(GLib.PRIORITY_DEFAULT_IDLE, () => {
      this._ensureWindowReachable(target);
      return GLib.SOURCE_REMOVE;
    });
    

    GLib.timeout_add(
      GLib.PRIORITY_DEFAULT,
      100,
      () => {
        this._ensureWindowReachable(target);
        return GLib.SOURCE_REMOVE;
      }
    );

    // Ensure the target window is visible
    //
    // The current window may be outside of its monitor work area if a
    // monitor hotplug event re-assigns the window to a different
    // monitor
    if (!this._isWindowReachable(target)) {
      this._ensureWindowReachable(target);
    }

    if (target.minimized) {
      Main.wm.skipNextEffect(target.get_compositor_private());
      target.unminimize();
    }

  }
}
