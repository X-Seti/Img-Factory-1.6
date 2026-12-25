#this belongs in root /ChangeLog.md - Version: 504



- TODO - App Settings: green MATE theme from the old desktop - menu bars #577b54 to #164716, see-through grey windows #5f5f5f, buttons #686868, black glass title bars #13190f, terminal #020202. Window border is Xseti.emerald (2015): title bar #0c0c0c at 32%, white text with black halo, corners rounded 20 top left and bottom right. GTK theme for the green and grey still to find.
- TODO - App Settings: make our own window decorations, with blur and transparency (Aurorae, Plasma 5 / 6). Bottom border as a status bar to match the title bar; tools' own status bar in the same glass.
- TODO - App Settings: blur behind on native Wayland (Python can't reach the window's surface): for now the Glass / Better Blur DX KWin effect with force blur by window class; shadow on / off for tools' own frames.
- TODO - App Settings: steps - Emerald to Aurorae converter (Xseti converted as a test), Aurorae export from any theme, decoration editor with live preview.
- TODO - App Settings: window gadget styles for the tools' own title bars (Window Gadgets dialog covers KDE window themes).
- TODO - App Settings: Emerald export (needs a set of drawn pictures).
- TODO - App Settings: Global theme export - one KDE Global Theme (colours, application style, window decoration, Plasma style, icons, cursors).
- TODO - App Settings: colours from the wallpaper (like pywal / matugen / KDE accent from wallpaper).
- TODO - App Settings: follow and set the desktop light / dark preference (org.freedesktop.appearance color-scheme).
- TODO - App Settings: window gadget order and side (kwinrc ButtonsOnLeft / ButtonsOnRight), in Window Gadgets.
- TODO - App Settings, later: per-tool themes, icon / cursor themes and icon recolouring, font rendering (hinting, subpixel, DPI), qt5ct-style interface options, inactive window colours, terminal colours, contrast check and colour-blind preview, Get New from the KDE Store. See App-Settings-System README Roadmap.
- Dec 25 2026 - Capture Workshop v16: Open in DP5 only listed when DP5 Workshop is there (not in the standalone).
- Dec 25 2026 - Capture: sound opens again (wrong PyAudio argument name in the sample rate check).
- Dec 25 2026 - Capture Workshop v15: sound input follows the chosen video device (same USB device), so a second capture card or webcam no longer gets the wrong sound. capture_sources_func v3: audio_for_video.
- Dec 18 2026 - Build numbers: every tool uses App_release (by hand) + App_file_version (its main file's Version: N) = App_build, Build = "Build " + App_build, dates moved to App_date. IMG Factory shows Build 435.138 (was stuck at .128). tests/test_app_build.py checks them all.
- Dec 18 2026 - App Settings v119: title bar build number follows the file version (showed 23.69 since version 69). App_file_version checked by a test and by sync_app_settings.sh.
- Dec 18 2026 - App Settings v118: Glass for see-through windows (Panels > Background): frosted, smudged, water, reeded, pebbled, rain, gloss, edge glow, with strength. KWin asked to blur behind see-through windows (X11 / XWayland). KWin blur and noise strength set from App Settings.
- Dec 18 2026 - App Settings v118: turning see-through on with the window open now works (hiding and showing kept the old window, with no alpha).
- Dec 18 2026 - App Settings v117: Plasma Style dialog - panels, popups and tooltips for Plasma 5 / 6 in the theme's colours: see-through, blur, background contrast, adaptive, corners, outline, shadow. Preview over your wallpaper, take the look of any Plasma style, keep it with the theme, Use it now. Checked in plasmashell 5.27.
- Dec 18 2026 - App Settings v117: Plasma style export uses the theme's panel settings (was colours only).
- Dec 18 2026 - App Settings v116: Window Gadgets dialog - give any KDE window theme (Aurorae) other gadgets: built-in Plastik, Flat and Amiga styles, or gadgets taken from Aurorae and Emerald themes. Live preview, fine tune sizes, import / export sets, Use it now.
- Dec 16 2026 - App Settings v115: export to Kvantum - flat controls drawn in the theme's colours, checked in Kvantum itself.
- Dec 16 2026 - App Settings v114: Theme Gallery - previews of your themes and every desktop theme found on this computer, with search and light / dark filter.
- Dec 16 2026 - App Settings v114: import themes from KDE / Plasma, Kvantum, qt5ct / qt6ct, GTK 2 / 3 / 4, Oomox, Metacity / Marco, xfwm4, Emerald.
- Dec 16 2026 - App Settings v114: export themes to KDE, Plasma, qt5ct / qt6ct, GTK 3 / 4, Oomox, Metacity / Marco, xfwm4.
- Dec 16 2026 - App Settings v113: finds its helper files in App-Settings-System when a workshop lacks them (ten standalone workshops had no theme). Disabled text readable on every theme.
- Dec 16 2026 - App Settings v112: panel effects use the theme's own gradient / fill / pattern colours (settings defaults always won, so light themes got near-black panels and Colors tab edits did nothing).
- Dec 16 2026 - App Settings v112: panel effects keep group titles visible and clear when set to None; disabled controls are greyed; progress percentage readable on every theme. Amiga Workbench pattern colours lightened.
- Dec 16 2026 - App Settings v111: Demo Window button - all controls, window parts and display options on one page, any theme or your unsaved changes, live. Use This passes the choice back.
- Dec 16 2026 - App Settings v111: progress bars follow the theme (palette accent colour was never set); percentage centred with bevels on.
- Dec 16 2026 - App Settings v110: picking a theme no longer writes white menus into it; colours a theme leaves out follow the theme (menu = button colour) and are not saved.
- Dec 16 2026 - App Settings v109: theme palette restored when Plasma / Kvantum replaces it; sliders, spin buttons and tool buttons follow the theme.
- Dec 16 2026 - App Settings v109: all buttons and menus use button_normal; splitters and dock dividers use splitter_color_background (handle_color overrode it).
- Dec 16 2026 - App Settings v109: black buttons with button style plus transparency fixed (button_bg_css read rgba() as black). Yellow theme splitter colour fixed.
- Nov 19 2026 - HDR loader: EXR/TIFF float import, tone mapping dialog, HDR mipmap export, tests (from nebi23 PR 3).
- Nov 19 2026 - TXD shortcuts: Ctrl+O/S/I and Ctrl+Shift+S act on the active TXD tab; Ctrl+I imports multiple images (from nebi23 PR 3).
- Nov 19 2026 - TXD alpha: warning samples whole image, skips binary masks; empty alpha name restores old name (from nebi23 PR 2).
- Nov 12 2026 - Data Workshop icons: Generics own icon, convert icon redrawn (A/B swap arrows), Check IDE/IPL ticks enlarged.
- Nov 12 2026 - Vehicle Workshop now built on Model Workshop (Ped-style docks): Vehicle Data, Vehicle Model, Vehicle Tools. Old Files/Models/Frame/Textures panes hidden; dock layout saved on move.
- Nov 12 2026 - Vehicle Workshop: door/bonnet/boot toggles open parts; LOD shows alone; rotated LOD frames fixed (dff_viewport world matrix); Slots buttons become icons, path elided.
- Nov 12 2026 - Vehicle Workshop tabs: theme colours/fonts, alternating rows, no fixed widths, collapsible panes; Car Colours palette/sets splitter, cells shrink with width; Add/Del icon buttons restored.
- Nov 14 2026 - DP5: Edit > Recolour selection - hue shift, shift to colour, colourise, blend, multiply, screen on the selected region only; live preview; suggests a mode for black / white / grey areas.
- Nov 14 2026 - DP5: dark blue drape outside the wand, lasso, rectangle or edit lock; every tool, move and undo is blocked from changing outside it.
- Nov 14 2026 - DP5: several open areas in one drape - Shift adds, Alt cuts a hole out (wand, lasso, rectangle); Invert drape (Edit menu, Ctrl+I) flips holes and covered patches, rectangles included; nothing open left opens the whole image.
- Nov 14 2026 - DP5: Select ellipse tool (N, cyan icon) for round holes; Shift adds, Alt cuts out, Ctrl keeps it a circle.
- Nov 14 2026 - DP5: GIF frames - Ctrl/Shift+click frame thumbnails to select (orange); Recolour can apply to selected frames; drape no longer reverts on frame, tab or playback change.
- Nov 14 2026 - DP5: Edit > Holes - fill (FG colour with alpha), clear, set alpha, invert colours inside the open area, on all selected frames. New SVG icons (svg v111): drape, invert drape, lock, recolour, hole fill/clear/alpha/invert, shown on the Edit menu.
- Nov 14 2026 - DP5: rectangle and ellipse holes stay adjustable - 8 handles resize, drag inside moves, Enter or OK keeps, Esc or Cancel restores; Ctrl+drag inside cuts/moves pixels; Lock with no hole switches to Select.
- Nov 14 2026 - DP5: hole HUD - OK, + (keep and add another), X cancel, shape buttons (rect, circle, lasso, wand) and Invert drape.
- Nov 14 2026 - DP5: Drape ribbon - lock, recolour, fill, clear, alpha, invert colours; enabled only while a hole, open area or lock exists.
- Nov 14 2026 - DP5: Recolour colour filter - only or exclude pixels near a picked colour (keeps white areas); Shift to colour hue maths fixed; Colour to alpha and Add colour to alpha on the Drape ribbon and Edit > Holes.
- Nov 14 2026 - DP5: drape colour pick - HUD pipette +/- adds or cuts out every pixel near the clicked colour (Wand tolerance); Drape editing with nothing selected opens the HUD.
- Nov 14 2026 - DP5: animation tools (depends/dp5_anim_tools.py) - per-frame delays honoured in playback, colour cycle frames from the open area, move brush across frames with fade; File > Animation menu.
- Nov 14 2026 - DP5: perspective for the open area (Picture menu, depends/dp5_perspective.py); camera move, anim brush grab / paste, per-frame palette remap and fade in File > Animation.
- Nov 14 2026 - DP5: natural media brushes (chalk, watercolour, oil), freehand smoothing and tablet pen pressure (size / opacity) - Edit > Brush media; depends/dp5_brush_media.py. DPaint V list covered.
- Nov 14 2026 - DP5: Plugins > GIF Resize - resize or upscale all frames of the open animation (exact, fit, percent), and batch resize many GIF files into a folder; plugin host gains frames() / set_frames().
- Nov 13 2026 - Map Workshop IPL object editor: X/Y/Z rows one line, plain value boxes (_NudgeEdit) replace clipped spin boxes; wrap logic removed.
- TODO - Vehicle Workshop: retest docking/heights, duplicate Render buttons vs ribbon. Next GUIWorkshop tools to move to Model Workshop: Data, Capture, Disc, Handling, Hex, Timecyc, Water.
- TODO - Method file naming: tool prefix first (txd_w_name.py), e.g. float_pt_img_loader, tex_hdr_parser, txd_hdr_tone_map. Rename remaining apps/methods files; standalone repos copy only their prefix.
- TODO - Ribbon icons needed (HDR Tone Mapping done): Save TXD As (Ctrl+Shift+S), multi-image import. Draw SVG icons in imgfactory_svg_icons, sync to all repos.
- TODO - Tools that may need HDR (EXR/TIFF float via float_pt_img_loader): DP5 Workshop open/save, Radar Workshop, Vehicle skins, Model Workshop texture import, Asset Workshop.
- Nov 11 2026 - Txd-Workshop / App-Settings-System: missing methods/app_fonts.py added (Settings stylesheet error); App-Settings-System also gets edge_cursor.py, ribbon_align.py.
- Nov 10 2026 - Exit segfault (sip cleanup) fixed: windows freed on aboutToQuit; DP5 joins. Model Workshop icon: wireframe M (Model Viewer keeps mesh icon).
- Nov 10 2026 - DP5: palette height back to All now removes the old row cap. Headless test of Nov 9 work: 23/23 pass.
- Nov 09 2026 - DP5: Save / Save As beside Send back and in Save Back menu; User Palette opens tall enough for all rows. tools/nightly_push.sh pushes every changed repo.
- Nov 09 2026 - Docked tools: titlebar [DFF]/[COL]/[TXD]/[DP5] button removed; tool menu stays in Menu.
- Nov 09 2026 - Fonts: App Settings adds Italic / Underline per font. Tabs (IMG main and all workshops) use the Tab font; selected tab no longer forced bold.
- Nov 09 2026 - Map Workshop: Fonts tab adds Tab font and Use global fonts; tab / button fonts applied. Grid show / hide button in Overlays ribbon. DP5 fixes copied to Txd / Retro repos.
- Nov 09 2026 - Ribbons: Align Buttons (left/centre/right, top/bottom). Panels: Lock / Unlock, double-click side panel collapses to icon strip, auto-collapse when narrow. Buttons follow button font.
- Nov 09 2026 - DP5: palette cell size/height, multi-colour to alpha, Save / Save As, lock edits to region, lasso select, wand cut/copy, GIF frame clean-up, snap size, marker strength.
- Nov 09 2026 - Vehicle Workshop: removed shadowed setup_ui, _create_centre_panel, _on_img_entry_dclicked, _light_setup_dialog and dead code in _create_right_panel.
- Nov 09 2026 - PSP TXD mips, Col pane widths, theme close icons, Vehicle icon collapse, IMG list, grid; global and tab fonts; button styles; stuck cursor.
- Nov 07 2026 - Vehicle Workshop: wheels default on, steering, Grid chip, skins (DP5, replace, add, save to IMG), LCS/VCS extract, Drive mode. Ped docks condensed.
- Nov 07 2026 - Workshop fonts: bundled PT Sans Narrow default; Settings picks any bundled compact font for all workshops. Ped Bones value boxes narrower, no overlap.
- Nov 07 2026 - Bugs: viewport crash on mouse move (_mesh_drag unset). Wire chip on the viewport; no wire in Texture only. Cutscene cast Send keeps the window open.

- Nov 06 2026 - TODO: Cutscene new scene (SA). GXT editor. Icons v108 sync to all repos;. VC ID patch awaits source.

- Nov 06 2026 - Cutscene Workshop Shots panel: shot list from the camera .dat; change length, add hold or follow-actor shot, split, delete, reorder (III / VC / SA).

- Nov 06 2026 - Cutscene Workshop: drag actor route nodes in the Plan view (III / VC / SA); route bends around that time, Save writes the .ifp.

- Nov 06 2026 - Vehicle Workshop Slots tab: every vehicle ID with model, TXD, handling, colours; add from a template, swap model, remove, check. vehicles.img made on demand.

- Nov 06 2026 - Cutscene Workshop Plan view beside the 3D view: camera with view area, actor routes, map footprints, zoom / pan. plan_view_icon added.

- Nov 06 2026 - Cutscene Workshop Game view hides back faces, as the game does (walls no longer block the camera).

- Nov 06 2026 - GTA IV .wft vehicles: body from the main drawable, static rotors added (was one wheel only). IV cutscene cars get vehshare textures.

- Nov 06 2026 - Cutscene Workshop Map for GTA IV: scene turned by [OFFSET]/[ORIENT]; IV interiors (mlo entities) placed. IDE parser reads mlo entity lists.

- Nov 06 2026 - IV cutscene props get their embedded textures. IV camera edits saved back into the .wad parts.

- Nov 06 2026 - GTA IV .rpf (RPF2) read and write: IMG Factory opens, extracts, replaces, adds; rpf_archive.py new. Niko from playerped.rpf in Cutscene Workshop.

- Nov 06 2026 - Bugs: cutscene models load the same-name TXD when not in an IDE (Model, Vehicle Workshop). Texture only render mode (flat, no lighting).

- Nov 06 2026 - Cutscene Workshop GTA IV: cuts.img .cut (layout kept) and .wad parts, 3D preview (peds on .wft skeleton, mover, props), camera from .wad, IV cast swap/add/remove/write.

- Nov 06 2026 - iv_anim v2 wad_extra_tracks; ped_files iv_ped_model / iv_default_picks shared by Ped Workshop IV and cutscenes.

- Nov 06 2026 - Cutscene Workshop Cast panel/ribbon: swap, add, remove, import, export, for game, send to workshop, write stand-ins (originals to cutscene_backup/). veh_cs_convert.py new.

- Nov 06 2026 - ped_cs_convert v2: VC cutscene peds to 24-bone game skeleton; Ped Workshop converts SA and VC. 9 cast icons, synced.

- Nov 04 2026 - 20 Drive Utility Workshop icons (disc burn, catalogue, SMART history, error watch, link, undo, back up, CSV, dscan commands); synced to repos.

- Nov 04 2026 - ribbon_save_state also saves outer layout when ribbons share it; moved ribbons now stay put after restart.

- Nov 04 2026 - ribbon_host added; 12 workshops host ribbons on the outer dock window so ribbons dock on any edge. Synced to repos.

- Nov 04 2026 - Emojis removed: gui_workshop.py, gui_search.py, img_version1.py, img_version2.py; synced to all repos.

- Nov 04 2026 - dscan_*_icon set (report, drives, reclassify, errors, find, dups, mark, plan, pack, verify) for Drive Utility Workshop Commands ribbon.

- Nov 04 2026 - surface_scan_icon added (Drive Utility Workshop diskscan button), synced to all repos.

- Nov 04 2026 - Drive Utility Workshop icons (drive_app_icon, scan, keep, move, share, SMART, check, eject) for the new standalone Drive-Utility-Workshop repo.

- Nov 03 2026 - TimecycParser moved to methods/timecyc_parser.py (shared); Timecyc Workshop and DFFViewport import it. Cutscene timecyc sky now works standalone.

- Nov 02 2026 - Cutscene View settings: Model height (saved, default 1 m), timecyc sky and light with hour. Timecyc needs Timecyc_Editor (not in standalone yet).

- Nov 02 2026 - Licence MIT (LICENSE added here and in all tools). Standalone docs: Weapon / Cutscene / Terrain READMEs, missing ChangeLogs, README fixes. buildscript skips projects.json.

- Nov 02 2026 - Cutscene Workshop: SA models raised 1 m (anim root is 1 m below the model), now on map ground and framed by the locked camera.

- Nov 02 2026 - Weapon Workshop: Export / Import ribbons get own icons (DFF, TXD, COL, PNG letters; blue arrow out, red arrow in). New SVGIconFactory _file_io_svg, 8 icons.

- Nov 02 2026 - Weapon Workshop: Weapons panel (default.ide list), 3D model view, texture thumbnails; Export / Import DFF, TXD, COL, PNG. III weapons.dff / generic.txd, loose weapons.col handled.

- Nov 02 2026 - Cutscene Workshop: Game view (4:3, zoom 0), Map button loads SA map around the .cut offset (new methods/world_scene.py, gta_int.img streams). Viewport: set_lookat_aspect.

- Nov 02 2026 - Cutscene Workshop: back / forward one frame (1/30 s) buttons, frame number by the time. New skip_start_icon for Back to start.

- Nov 02 2026 - DFFViewport: vertex-array drawing for animated scenes (set_array_assembly). Cutscene Workshop uses it, timer 16 ms, green LCD fps counter top left.

- Nov 02 2026 - Cutscene Workshop: View settings dialog (render mode, wire, camera zoom, grid), defaults textured no wire, camera zoom -50 %.

- Nov 02 2026 - Cutscene Workshop standalone: X11 / GLX backend on Linux (EGL context error 3009 on Wayland), as other 3D workshops.

- Nov 02 2026 - Cutscene Workshop: close crash fixed, settings button with Show grid. New Reload icon; colour Import, Import via, Dump, Rename, Select all, Inverse, Sort, Pin.

- Nov 02 2026 - New methods/sa_streams.py: SA audio/streams track table, XOR decrypt, Ogg out; cutscene name to track table. Cutscene Workshop plays SA cutscene sound in sync.

- Nov 02 2026 - Cutscene Workshop: Lock camera; free cam from cutscene view, Ctrl+- zoom, FOV fix. Path view: cam icon, numbered shots, trail. III/VC sound sync.

- Nov 02 2026 - fistfite.dat, animviewer.dat added to Ped Workshop data files. Decision .ped / .grp / PedEvent.txt routed to Ped Workshop; launcher finds game root from subfolders.

- Nov 02 2026 - File router: coverage() and annotate_checklist() mark SA / VC data checklists (editor, planned, ignore, none). Ignore list added; VC maps/mapN.dat to DAT Browser.

- Nov 02 2026 - Path Workshop reads GTA IV paths.img / nodesN.nod. Router: III/VC data files, numbered nodes / chase / tracks / flight patterns, shared route lookup.

- Nov 02 2026 - Map Workshop: Zones dock (filters, table, add/edit/delete/save), zone edit dialog with undo. .zon files open in Zones. Delete zone index fix. Weapon-Workshop repo created.

- Nov 02 2026 - New colour icons: Refresh, Export, Export via, Remove, Remove via, Extract (own icon now). DAT letters over DAT Browser icon. IFP Edit gets coloured IFP letters.

- Nov 02 2026 - Cutscene and Weapon Workshops added to intro page and Editing Options panel/ribbon with own icons. Split icon now the merge icon flipped vertically.

- Nov 02 2026 - New Weapon Workshop: weapon.dat (III/VC/SA), melee.dat combos, ar_stats.dat tables, flag tooltips, in-place edits. Cutscene Workshop: tear-off panels, ribbons, preview centre; stray cuts.dir fix.

- Nov 02 2026 - File router: every SA data/ file grouped to its editor (vehicles.ide, SA_water, melee, .ide, gta.dat, main.sc ...); planned editors labelled (weapon, zones, surfinfo, procobj, fonts).

- Nov 02 2026 - CJ from player.img (shopping.dat items, clothes.dat SETC/HIDE/CUTS): real CJ in Cutscene preview; Ped Workshop Open > CJ wardrobe, export one DFF + TXD (methods/cj_player.py).

- Nov 02 2026 - Cutscene Workshop auto-opens the game's anim/cuts.img (else last); cuts.img/.dir/.cut route to it from Dir tree. New Cutscene-Workshop repo. IV .rrr confirmed.

- Nov 02 2026 - Cutscene Workshop stage 3: III/VC cuts (.dir archives, .dat list, models from IFP names); drag camera/target keys in the path view. Ped Workshop: cs peds picked from cutscene.img.

- Nov 02 2026 - Cutscene Workshop stage 2: Preview tab plays the cutscene in 3D (models from cutscene.img / gta3.img, cutscene IFP, camera path). Viewport set_lookat; IFP bone names ignore leading spaces.

- Nov 02 2026 - New Cutscene Workshop (stage 1): cuts.img or .cut/.dat; script sections table + text, camera tracks table, top-down path view with time slider; saves back. Tools menu.

- Nov 02 2026 - Ped Workshop: Open > Cutscene ped to in-game converts cs*.dff to the 32-bone SA ped skeleton (face/finger weights merged), copies TXD (methods/ped_cs_convert.py).

- Nov 02 2026 - Hex Workshop, RW Analyze port: UserData to Frame, PC TXD to Xbox, Frame name edit, section types file + reload, Data View for more structs/plugins, expand/collapse, Save Copy As.

- Nov 02 2026 - Hex Workshop: every ribbon button has its own icon; 14 new SVG icons (save as, copy text, insert, select all, go to, bookmark, offsets, hash, RW size/version/append/textures/convert).

- Nov 02 2026 - Map Textures pane: shows archive file name only; full path in tooltip, right-click Copy path.

- Nov 02 2026 - Core pack: core / full builds bundle every library any workshop imports (OpenGL, scipy, pygame...), so add-on or hand-copied workshops run.

- Nov 02 2026 - tools/buildscript.py: --addon --<workshop> (Setup.exe / install_addon.sh for core installs), --new Foo_Workshop placeholder workshop, --new-repo Foo_Workshop sibling standalone repo.

- Nov 02 2026 - Buildscripts --drop copies exe and _internal/ into repo root (git-ignored). Tools > Standalone lists and starts exes found in sibling repo folders (methods/standalone_tools.py).

- Nov 02 2026 - tools/buildscript.py: --core, --full, --<workshop> (e.g. --txd_workshop) builds one workshop standalone; --list; tools/settings/ copied beside the exe.

- Nov 02 2026 - Builds: output in <os>_<arch>_dist/ (wins_x86_64_dist); Windows version resource for Defender; build.yml Python set up first (Windows fix), tools/buildscript.py path.

- Oct 29 2026 - Status bar: removed 22pt fonts and fixed 24px cap; zero margins, 16px icons, contents vertically centred and fully visible.

- Oct 29 2026 - Status bar fixed at window bottom again; Settings "Show status bar" toggles it. Removed pane/dock status bar placement. Activity Log stays a dock.

- Oct 29 2026 - About dialog: Legal button (scales icon) with description opens Legal.md; About menu and titlebar info open the same dialog; text updated.

- Oct 29 2026 - Map Textures pane: one shared fill for model list and instance right-click; shows real .wtd / .txd name and model-embedded textures.

- Oct 29 2026 - GTA IV: model textures embedded in .wdr / .wft show in Map's texture pane, Model Workshop and TXD Workshop (read-only). Load lists show .wdr / .wtd, not .dff / .txd.

- Oct 29 2026 - buildscript.py: --variant core (Img_Factory) or full (Img_Factory_Full); built apps list their bundled components in installed.txt.

- Oct 29 2026 - GTA IV IMG opening 5x faster: v3 header AES decrypt uses one cipher over the whole table (37 s to 6 s indexing 136 IV IMGs).

- Oct 29 2026 - Map texture limits (IV etc.) apply as soon as settings change: cached textures, IV embedded model textures and GL textures reloaded at the new size.

- Oct 29 2026 - Asset Workshop cleanup: 16 unused methods and the old depends check removed, unused imports pruned (3,100 lines). XTX / CHK readers kept for Bully.

- Oct 29 2026 - Asset Workshop rebuilt on TXD Workshop (11k to 3.4k lines), split into depends/ asset_win, asset_ui, asset_logic. TXD Workshop name/config hooks for subclasses. Asset tab taskbar fixed.

- Oct 29 2026 - README updated (interface, workshops table, settings files, requirements, structure). RW Reference: SA Paths tab. app_info imgfactory version 126. Open items updated.

- Oct 29 2026 - Legal page (Settings > Legal, scales icon) from Legal.md, now proper markdown. About dialog updated; duplicate show_about removed.

- Oct 29 2026 - App Settings: Apply saves transparency on/off, colour alpha and panel effects into the theme, so ticks are remembered.

- Oct 29 2026 - IMG Factory: Settings button display mode applies on Apply/OK; right-click Button Text menu: icons only, text only, both, auto.

- Oct 29 2026 - IMG Factory: button docks shrink to one icon column (Icons + Text and Auto switch to icons when narrow). File window can move to its own dock (right-click menu).

- Oct 29 2026 - IMG Factory docks: Activity Log sits under the file pane only (side docks full height); button docks can shrink below label width.

- Oct 29 2026 - IMG Factory: button text mode follows Settings (icons, text, both, auto by width); ribbons icon-only on auto. Log icons in dock title. Status bar: window, under pane or dock.

- Oct 29 2026 - App Settings v101: Panel Test tab (click mock window areas to edit colour, transparency, panel effect). Transparency for viewport, hero, window, base, button hover/pressed text. Image default Across window.

- Oct 29 2026 - App Settings v100: colour transparency on/off per colour, ribbon_bg colour, more transparent keys. See-through without a compositor uses images/blanktile.png. Button panels take the panel image.

- Oct 29 2026 - Workshop tabs: QTimer error fixed (Breakable opened twice); no duplicate taskbar button. Window no longer widens past the screen from wide tabs, title or taskbar.

- Oct 29 2026 - IMG Factory: button groups and Activity Log are docks (move, float, close, right-click reopen). Buttons as panels or ribbons; Ribbon Manager reorders, hides, moves, adds groups (gui/button_groups.py).

- Oct 29 2026 - Intro cards and Editing Options buttons only show tools present in apps/components (methods/installed_tools.py); unused File_Editor / Ide_Editor top imports removed.

- Oct 29 2026 - Startup splash with progress bar (methods/startup_splash.py); each startup step time printed as [startup] to find slow steps.

- Oct 29 2026 - DAT Browser: DB panel icon timer now owned by the panel - no crash when the panel is gone before it fires.

- Oct 29 2026 - Path Workshop: SA nodes add / link-unlink / delete (navi nodes made, removed and follow moves); nodesN.dat rebuilt whole, byte-exact. New methods/sa_path_edit.py.

- Oct 28 2026 - Vehicle Workshop on shared GUIWorkshop (old copy removed); Radar setup_ui_old removed; Map/Model Ctrl+I clash fixed. Docks: AI, DAT Browser, IDE panel. Status bar option shared (statusbar_func) in all workshops.

- Oct 28 2026 - Terrain: Nature page - land types paint ground and scatter game plants, single plant scatter, density, obstructions. Export: LOD tiles (SA index, III/VC name), tile vertex limit check.

- Oct 28 2026 - Terrain: Paths drawn as strips - click points (curve), double-click / Enter finishes, Esc cancels; paints material, levels across, smooths along with max slope, blended edges.

- Oct 28 2026 - Terrain: Water page - add / remove water brush at a level, shown as a plane, saved in project. Write button updates SA water.dat or III/VC waterpro.dat (backup).

- Oct 28 2026 - Terrain: Assets browser - game objects by category with thumbnails and search; click to place (random rotation, align, angle snap); saved in project, exported to IPL.

- Oct 28 2026 - Terrain: radar follows the export game (off / disabled when unavailable). Paths: Roads, Rail, Footpaths groups; new lined road, rail track, pavement, cobbles, bricks, gravel, boardwalk.
- Oct 28 2026 - Terrain Workshop: one Environment panel (icon rail: Sculpt, Water, Painting, Nature, Paths, Assets, Setup), tile grids, segment sliders. New methods/env_panel.py.
- Oct 28 2026 - Shared ribbon right-click menu moved to methods/toolbar_menu.py; DP5 and MEL now use it too. Same menu in every tool.
- Oct 28 2026 - Capture streams: one camera session at a time, retry back-off, "needs a password" option in the stream dialog.
- Oct 28 2026 - Capture: network stream source (RTSP cameras, IPTV URLs / .m3u import), recording via ffmpeg with sound. Logins kept in user settings only.
- Oct 28 2026 - App palette now follows the theme (palette(mid) etc. in all tools). Retro: map view and tile popup use theme colours.
- Oct 28 2026 - Settings theme dropdown: one restyle instead of three, applied 150 ms after the last pick. Menu text contrast fix for rgba colours. ui_sizes filter lighter.
- Oct 28 2026 - manjaro2_dark theme: white menu_bg set to bg_secondary in 7 repos (TXD menus showed white).
- Oct 28 2026 - TXD: dock / splitter and ribbon layout now saved on close (window_closed never emitted). ribbon_system copied to Txd, Model, Ped repos.
- Oct 28 2026 - buildscript v7 + build.yml v4 in 21 repos: Windows Setup.exe (Inno), macOS .dmg, Linux install.sh. Per-repo requirements.txt from imports. Capture-Workshop build added.
- Oct 28 2026 - setup_imgfactory.sh v2: portaudio, lzo, cairo, ffmpeg, GStreamer per distro; bogus cv2 pip removed. requirements.txt lists every package the tools import.
- Oct 28 2026 - One right-click ribbon menu for all tools (Map layout). Menus readable on any theme; manjaro_dark menu_bg fixed. Capture: audio input picker, sound recorded; launcher, README.
- Oct 28 2026 - New methods/input_bindings(.py, _dialog.py): Key & Mouse Bindings per tool in buttons/<tool>.json. Settings tab + right-click. Old hotkey tabs replaced. Vehicle orbit now right button.
- Oct 28 2026 - dff_viewport v47: right-click no longer opens panel menu while orbiting (Terrain, Map, Model, Ped, Vehicle). Synced to 8 repos.
- Oct 28 2026 - Model Viewer, MEL: GUIWorkshop-style titlebar, docks, Ribbon Manager; MEL per-corner system resize. Ribbon Manager added to 14 workshops; Vehicle, Radar get docks.
- Oct 28 2026 - Standalone repos: buildscript v6 (Linux xvfb start test, errors on run page), build.yml v3. Map, MEL, Ped, AI start fixes. Icons v88 synced.
- Oct 27 2026 - DP5-Workshop: missing methods/dock_panels.py added (startup crash). Radar menu check fixed. Dolphin Properties .info extractor (tools/kde_info_properties).
- Oct 27 2026 - DP5: Tape Out dialog - plays Spectrum / C64 / CPC loading screen to an audio output for tape recording, or saves WAV / tape file.
- Oct 27 2026 - DP5: cubic curve, pattern brush, rulers/guides, screen picker, History/Layers/Palette Editor docks, sprite editing, tile map, tapes (TAP/TZX/WAV/C64/CDT), NewIcon, ICONFACE, ANIM, KDE thumbnailer.
- Oct 27 2026 - DP5: Magic wand (W, tolerance, Shift adds, fill / clear / invert / copy to tab), linear + radial gradient tools (J), clash viewer any grid, Sprite Sheet plugin.
- Oct 26 2026 - DP5: Halftone plugin (mono / CMYK, fixed test version). Plugins: PluginHost API, user dp5_plugins folder, broken plugins listed not fatal, split tabs named.
- Oct 26 2026 - 20 standalone repos: buildscript.py + .github/workflows/build.yml (Windows, Linux, macOS; x64 + arm64), latest-build release. Old windows-build.yml / .spec moved to _to_delete.
- Oct 26 2026 - Retro-GTA-Workshop: GitHub Actions windows-build.yml (Windows runner, own bootloader, exe committed, windows-build release), as Col Workshop. build/ dist/ ignored.
- Oct 26 2026 - Retro GTA Workshop: audio player only played the first sample; picking a sound now loads it (MiniAudioPlayer.load).
- Oct 24 2026 - Retro GTA Workshop panels: rows never stack; labels turn to icons (IconLabel), flags are icon toggles, Tiles buttons one row. FoldRow removed.
- Oct 24 2026 - FoldRow wraps one part at a time (no all-or-nothing stack); Block Help is a 26 x 26 icon.
- Oct 24 2026 - Retro-GTA-Workshop standalone: retro_gta_workshop.spec, build_retro_gta_workshop.bat, requirements.txt (PyInstaller, Windows exe). All imports present.
- Oct 24 2026 - Ribbon Manager: moved widget buttons saved and restored (_RIBBON_WIDGET_ITEMS, on in Retro GTA Workshop); layout applied at start.
- Oct 24 2026 - Retro GTA Workshop: panels go narrower (rows stack, buttons go icon-only). New methods/fold_widgets.py (ButtonRow, FoldRow, fit_height). Dock titles shrink.
- Oct 24 2026 - Retro GTA Workshop: right splitter stuck (Text / Data button rows too wide), now two rows. Ribbon Manager OK crash (_save_toolbar_state) fixed.
- Oct 24 2026 - Ribbons: no floating (Wayland could not re-dock them); saved floating ribbons docked again; right-click Dock All Ribbons.
- Oct 24 2026 - SVG icons: get_pin_icon registered on SVGIconFactory; Retro GTA Workshop Mission objects ribbon button showed [Mi] with no icon.
- Oct 24 2026 - Workshops: corner handles resize only that corner (system resize, Wayland safe). Panel menu on right-click anywhere in panels / around them.
- Oct 24 2026 - Workshops: right-click a panel title or ribbon to reopen closed panels; View - Panels menu. Retro GTA Workshop: Ribbon Manager added.
- Oct 24 2026 - Retro GTA Workshop: drag lights, map objects, zones (traffic lights) and mission objects on the map; Data / Text CSV import / export.
- Oct 24 2026 - Retro GTA Workshop: palettes export / import / DP5 (all 4 style types); tile PNG import / export; PS1 image Edit in DP5; Help button icon. Shared png_rgba.
- Oct 24 2026 - Retro GTA Workshop: right dock splitter fixed (Media button rows shrink), Block editor gap removed, Help beside title, Files panel Folder button.
- Oct 24 2026 - Retro GTA Workshop: Block panel - flags beside face / tile, 8 arrows in one row, [Help] tooltip in dock title. New [X-Ref] format reference (retro_xref_func.py).
- Oct 24 2026 - Retro GTA Workshop: lid rotation fixed (rotate, then flip) in map, thumbnails and 3D export. Map right-click: snapshot, export / import map PNG.
- Oct 24 2026 - Retro GTA Workshop: Block panel redesigned (splitter, tile preview, arrow buttons, New / Delete / Clear); Files panel style + missions row, import / export missions; settings tab.
- Oct 24 2026 - Retro GTA Workshop: Media tab - Sounds / Images / Videos tabs, prev / play / next, import (wav to sdt / PS-ADPCM bank, PNG to vsr). Tile hover enlarge, sprite zoom / import. gui_workshop: _extra_settings_tab.
- Oct 24 2026 - Disc Workshop: bigger files move after the image end, Add file to a folder (no Joliet discs); volume size + CloneCD .ccd lead-out updated.
- Oct 24 2026 - Retro GTA Workshop: 3D export - gradient slopes (types 1-44) tilt lids / walls; export an area (default visible area).
- Oct 24 2026 - Retro GTA Workshop: move mission objects (Data tab), Save missions writes MISSION.INI / .scr; GTA2 trigger areas, gang, crane markers. PS1 MISSION.VSR not read.
- Oct 24 2026 - Retro GTA Workshop: Data tab - edit zones (GTA1/GTA2/PS1 GTA2), GTA2 lights + map objects (drawn on map); New blank map; Save map as. GTA2 junctions (RGEN) not done.
- Oct 24 2026 - Retro GTA Workshop: Media tab - PC .sdt/.raw sounds, PS1 AUDIO.vsr banks, PS1 .vsr images (fonts, front end), .str to MP4 (ffmpeg), .wav; play / export. New retro_media.py, retro_media_func.py.
- Oct 24 2026 - Retro GTA Workshop: GTA1 .gry styles; sprite editing via DP5 (all styles). New methods/retro_palette.py shares PS1 colour / quantize code (duplicates removed).
- Oct 24 2026 - Retro GTA Workshop: Export 3D - OBJ whole map, sector DFF + COL, IDE / IPL, TXD (hidden faces culled, slopes flat). New retro_mesh.py, retro_mesh_func.py.
- Oct 24 2026 - Retro GTA Workshop: Port blocks from another map (PC <-> PS1, GTA1 / GTA2), tiles matched by look. New retro_port.py, retro_port_func.py.
- Oct 24 2026 - Retro GTA Workshop: mission markers - GTA1 MISSION.INI objects, GTA2 .scr placements on map, Missions combo, hover info. New retro_missions.py, retro_mission_func.py.
- Oct 24 2026 - Retro GTA Workshop: Text tab - GTA1 .fxt / GTA2 .gxt view, filter, edit, add / delete keys, save. New methods/retro_text.py, depends/retro_text_func.py.
- Oct 24 2026 - Retro GTA Workshop: PS1 GTA2 .sty sprites read (2956: cars mirrored 8-bit, peds, objects, fonts, deltas). gta2_psx.py v2.
- Oct 24 2026 - Retro GTA Workshop: PS1 GTA2 .gmp (CMAP) map read/write and .sty 32px tiles read/write. New methods/gta2_psx.py. PS1 GTA2 sprites not read yet.
- Oct 23 2026 - Retro GTA Workshop: PS1 GTA1 city .vsr (NYC/SANB/MIAMI) read and write - map, 32px tiles, sprites. New methods/vsr_archive.py, methods/gta1_psx.py.
- Oct 23 2026 - New Disc Workshop + methods/cd_image.py: CloneCD .img / .bin / .iso read, extract, replace in place (EDC/ECC, Joliet). IMG Factory routes disc .img files to it.
- Oct 23 2026 - Retro GTA Workshop: see-through lids (lamps, poles) drew black - lids now stacked from every level. Ground types + traffic arrows overlay.
- Oct 23 2026 - Retro GTA Workshop: export all tiles + sprites as PNGs (tiles/, sprites/<group>/) or one 32-bit TXD.
- Oct 23 2026 - Retro GTA Workshop: crash on mouse move before a map is open - fixed (hover and New block need a map).
- Oct 23 2026 - New Retro GTA Workshop (GTA1 .cmp/.g24, GTA2 .gmp/.sty): map view, block editor, lid paint, tiles to DP5, sprites, save. Standalone repo Retro-GTA-Workshop.
- Oct 23 2026 - Ped Workshop: GTA IV peds skinned to the .wft skeleton; .wad anims (anim.img) play. Components save to componentpeds.img. IMG v3 rebuild used old data for replaced entries - fixed.
- Oct 23 2026 - Ped Workshop: GTA IV peds from componentpeds.img - Components tab picks each slot drawable + texture variation. Data files get a Table view.
- Oct 23 2026 - Ped Workshop: Skinning window - bone weight heat map, paint / undo / save into DFF and gta3.img; Texture / UV view, UV PNG export, Edit in DP5.
- Oct 23 2026 - Ped Workshop: Search all anims across every IFP; batch export chosen anims to one IFP or one per anim.
- Oct 23 2026 - Terrain Workshop: guide picture rendered white - solid view; terrain and guide now switch the viewport to textured.
- Oct 22 2026 - Ped Workshop: Settings Grid tab - pattern (Squares, Hex, Solid, Checkerboard), line / fill colour, thickness 1-10 px; live, saved. Grid menu gets Custom.
- Oct 22 2026 - DP5 Send back: textures sent from Model, Ped or Map Workshop return to that editor (new methods/dp5_link.py). Map Workshop gets Pass to DP5.
- Oct 22 2026 - Model / Ped Workshop: Pass to DP5 Workshop (Textures button and right-click) sends selected or all textures to DP5 to paint.
- Oct 22 2026 - Ped Workshop: gizmo toggle next to bones hides the axis gizmo and joint rotate rings. New gizmo_axes_icon.
- Oct 22 2026 - Ped Workshop: texture size button in the Textures title (512 / 256 / 128) scales ped textures down smoothly; Save TXD keeps it.
- Oct 22 2026 - Ped Workshop: wireframe toggle, 4-pane button (posed ped in all panes), grid styles (lines, holodeck, checkerboard, honeycomb, texture). Viewport checker grid.
- Oct 22 2026 - Ped Workshop: controller walk (new ped_pad_func.py). Left stick walk / run and face, grid slides, right stick orbit, L2 / R2 zoom, Cross idle.
- Oct 22 2026 - Ped Workshop: peds stored lying down (some VC / SA DFFs) now stand up; pelvis-to-head set upright.
- Oct 22 2026 - Ped Workshop: Ped view button (Front / Right / Back / Left) also in the Bones title; tooltip shows orbit / pan mouse.
- Oct 22 2026 - Ped Workshop: bones / anims now work for any opened DFF (Open, IMG, tabs), not only the Peds list.
- Oct 22 2026 - Ped Workshop: grid sits at the feet and slides under in-place walks; IFP dropdown list wider; ped icon on Peds / Ipf Edit buttons and window.
- Oct 22 2026 - Radar layer rotate (Map + Terrain align window). Terrain: radar layer under ground, align button (move, rotate, scale), saved per game or terrain_radar.json.
- Oct 22 2026 - Terrain Workshop: ground slightly see-through (80% default), Opacity slider in the Terrain pane.
- Oct 22 2026 - Terrain Workshop ribbon / toolbar layout no longer shared with Map Workshop; each saves its own. Guide fix: no refresh before first show.
- Oct 22 2026 - Terrain Workshop: new terrain from image or game radar (flat, guide layer, colours pre-paint materials). Guide toggle. Radar speed still to check.
- Oct 22 2026 - Model / Ped Workshop: [=] view toggle moved into the Models title next to [x]; empty button row hidden when standalone.
- Oct 22 2026 - Ped / Terrain ribbons save to their own config (icon set, icon scale, toolbar state, info ribbons, dock layout). Saved icon scale restored on open. Col/Txd standalones synced.
- Oct 22 2026 - Sizes tab in every workshop settings (own sizes override global, ui_sizes.json). Size rules applied on workshop show and live from App Settings. Terrain docks scroll.
- Oct 22 2026 - Per-workshop sizes: shared Sizes panel (ui_sizes v3), workshop Settings > Sizes with "Use own sizes (override global)", saved in its config. Map/Terrain first.
- Oct 22 2026 - Terrain Workshop: material tile grid, compact centred rows, icon-only dock tabs (tooltips). dock_panels uses ui_sizes; icon_only_tabs added. Synced standalones.
- Oct 22 2026 - App Settings: new Sizes tab (heightrules.md values, live preview, reset). methods/ui_sizes.py feeds global input, tab, header, status bar heights.
- Oct 22 2026 - Added heightrules.md: one set of UI heights for all workshops and IMG Factory.
- Oct 22 2026 - Terrain Workshop on the Intro screen (card, functions, workflow), docked opener, terrain_app_icon. Standalone Terrain-Workshop folder created.
- Oct 22 2026 - New Terrain Workshop: create grid, sculpt, paint materials with UV tiling, export DFF/COL/TXD/IDE/IPL (III/VC/SA), optional IMG add.
- Oct 22 2026 - TXD Workshop: no Alpha Channel Error popups while loading. Opaque / greyscale alpha is info only; real mismatches go to an Alpha report (strip ticked).
- Oct 22 2026 - Ped Workshop: Ped view button on the Navigation ribbon cycles Front / Right / Back / Left. New ped_view_icon.
- Oct 21 2026 - Ped Workshop Bones pane: Rot / Pos / key row on one centre line, key count inline (frames in tooltip), no gap under the controls.
- Oct 21 2026 - dock_panels v7: panel [x] buttons work on every dock (Models, Frame Hierarchy, Textures were locked). Ped Workshop: IFP name and filter moved into the Animation title.
- Oct 21 2026 - Intro: Ped Workshop section (functions) and a stop-motion ped animation workflow.
- Oct 21 2026 - Ped Workshop: Animation title holds IFP list + load / save / new; IFP name (anims) beside filter; Bones is its own dock with view toggles in its title.
- Oct 21 2026 - New save_all_icon (disk with ALL). Ped Workshop title: Save (peds IDE) and Save all side by side.
- Oct 21 2026 - Ped Workshop: Peds title bar holds folder name, folder / open / save all, filter and save IDE; rows 24 px, table rows 22 px; Animation fits narrow docks.
- Oct 21 2026 - dock_panels v6: every collapsible panel header fixed at 26 px; title-bar buttons 22 px.
- Oct 21 2026 - Ped Workshop: bone rotate rings in viewport (X/Y/Z), onion skin ghosts, Animation pane scrolls so Peds keeps its height, folder name fix. dff_viewport v41.
- Oct 21 2026 - Ped Workshop: Peds pane taller than Animation, Frame Hierarchy synced with bones, key marks on time slider, Key all bones, copy / paste pose.
- Oct 21 2026 - Ped Workshop: one custom title bar, compact icon docks, Open menu (recent folders) / Save all, unsaved-change prompts. IMG Factory Peds + Ipf Edit buttons open it. Docked workshop see-through bleed fixed.
- Oct 21 2026 - ped_workshop.py v2: runs directly (sys.path, xcb). New standalone repo folder Ped-Workshop; Model-Workshop given missing titlebar_func.py.
- Oct 21 2026 - Ped Workshop: welcome card + ped icon, file router (ped, pedgrp, pedstats, clothes, animgrp, shopping, popcycle, peds.ide, ped.ifp), Decision files, SA anim.img IFPs, GTA IV peds data.
- Oct 21 2026 - New Ped Workshop (Model Workshop base): peds IDE / pedgrp / ped.dat editing, IFP play + stop-motion keys, stick-man bones (III/VC/SA). New ifp_format, dff_skin, ped_files.
- Oct 21 2026 - Map Workshop Terrain tools: brush dock (Raise, Lower, Flatten, Level, Smooth, Roughen, Ramp), live DFF + COL edits, undo, save into IMG. New map_terrain_func.py, methods/terrain_brush.py.
- Oct 21 2026 - imgfactory_svg_icons v76: duplicate get_water_workshop_icon - mono anchor version renamed get_water_anchor_icon (icons differ).
- Oct 21 2026 - Map Workshop Ribbon Manager: Overlays tool buttons and Water depth gauge now show icon and name.
- Oct 21 2026 - Files panes: TXD Files and Model Textures / Files counts moved into dock titles; new methods/file_list_filter.py type filter (Map / Model). Ribbon Manager: Selection count icon.
- Oct 21 2026 - Map Workshop: LCS / VCS PS2 world drawn - level sectors (.LVZ + .IMG, VCS area resources) decoded to textured building pieces (read only). New methods/stories_world.py. Bully world renders.
- Oct 21 2026 - Map Workshop Files pane: status and search moved into the title bar; opening docked lists the open IMG tab models (Models / TXD / COL counts).
- Oct 21 2026 - 3D viewport (dff_viewport v38): alpha forced to 1 after drawing, so see-through windows no longer show the desktop through the map / models.
- Oct 21 2026 - See-through windows: docked workshops with a 3D view (Map, Model) stay solid; GL views in a translucent window left ghosts of other tabs and the desktop.
- Oct 21 2026 - Map Workshop: ribbon layout saved on hide/quit too (was close only). Models [=] and Textures count/Thumbnails in dock title bars, 26px table headers, arrow icons for toolbar collapse.
- Oct 21 2026 - Map Workshop: Bully SE world loads from game root - objects from Objects/ide.img (.idb) + text IDEs, 8757 placements from World.img (.ipb inst/spec), NIF/NFT models. Read only.
- Oct 21 2026 - game.dtz write in Map Workshop: instances (move/rotate/model/area), objs/tobj IDE edits, water level heights (VC waterpro.dat too). Dir tree: game.dtz opens Map / Path Workshop.
- Oct 21 2026 - Path Workshop car recordings: Add tool inserts a frame, Join appends another .rrr (re-timed); carrec.img entries that grow are rewritten via IMG rebuild.
- Oct 21 2026 - App_Settings_System v92: utils extras moved to utils/depends; duplicate IconProvider removed (depends copy used); left panes scroll so they re-dock. Old files in _to_delete.
- Oct 20 2026 - DP5: Settings > Gadgets tool buttons no longer clipped - icon with full label underneath. Fixed DP5 bug entries removed.
- Oct 20 2026 - Docks: double-click a floating pane title to dock it back (dock_panels v4, all workshops). App_Settings_System standalone runs xcb so drag re-dock works.
- Oct 20 2026 - App_Settings_System v90: runs as script again (adds project root to sys.path).
- Oct 20 2026 - App_Settings_System: removed _create_buttons_tab v1, _preview_gadget_styles, _on_color_changed; Colors tab Refresh button; contrast helpers in methods/ui_color.py.
- Oct 20 2026 - App_Settings_System v89: split SettingsDialog into utils/depends appsys_logic/ui/win mixins; dead/duplicate code removed; shared corner handles; Colors/Gadgets panes dockable; shared TitlebarMixin titlebar.
- Oct 20 2026 - Model: Settings Apply crashes fixed (DFFViewport bg_color; missing _apply_button_mode_to_button). Synced Model-Workshop.
- Oct 20 2026 - TXD: Show status bar in workshop Settings (shared statusbar_func, both dialogs). Titlebar Settings button keeps text in icons mode.
- Oct 20 2026 - DP5: Plugins menu + plugins/ folder - Colour Mask (tint greyscale), Split RGB/CMYK/YPbPr to tabs, Combine RGB tabs. COL settings Apply crash (bg_color) fixed.
- Oct 20 2026 - Format audit: TXD/COL/Model open all samples (PC, PS2, PSP, Android, iOS, Bully, mobile DB, LCS/VCS PS2+PSP game.dtz). Fixed LOD-only DFF (air_vlo) showing nothing.
- Oct 20 2026 - DAT Browser: LCS/VCS roots load from game.dtz when no .dat ('Cannot find DAT file' fixed).
- Oct 20 2026 - Map Workshop: water.dat quads editable - Water right-click, click select, drag move, corner X/Y/Z dialog, undo, save (untouched lines kept). VC waterpro grid not editable.
- Oct 20 2026 - Path Workshop: LCS/VCS game.dtz path nodes editable (move, X/Y/Z) and saved back; no-op save byte identical (zlib 9). stories_dtz v2.
- Oct 20 2026 - Path Workshop: SA car recordings editable - frame fields, drag, delete frame, shift/rotate/re-time, save into carrec.img (entry backup) or .rrr.
- Oct 20 2026 - Model Workshop: Settings Apply crashed (format_combo not in that dialog); export format line removed there.
- Oct 20 2026 - Deleted unused methods/txd_platform_pc.py (duplicate of txd_reader), main and Model-Workshop.
- Oct 20 2026 - Map model_mesh_editor.py (unused old copy of COL col_mesh_editor, bad Vector3 import) moved to _to_delete in main, Map-workshop, Model-Workshop.
- Oct 20 2026 - New methods/statusbar_func.py: per-workshop Show status bar (Settings > Display) for COL, Model, Map, Path, Radar, Model Viewer. COL/Model status bar now built.
- Oct 20 2026 - Model Viewer: shared titlebar (Menu, Settings, Info, Theme), Tools ribbon removed (ribbon layout v2), titlebar shown docked too.
- Oct 20 2026 - TXD, Asset: removed status bar resize-grip icon; window corners handle resizing, status bar can be toggled later.
- Oct 20 2026 - New methods/corner_handles.py: COL style corner handles for all workshops and IMG Factory; overlay classes removed, 5px window margin.
- Oct 20 2026 - Path Workshop corner handles painted like COL (under content, 5px margin); _CornerOverlay removed from path_win_func.
- Oct 20 2026 - Map Workshop: radar tile layer scale per game (Radar/Water Alignment, radar_settings.json radar_scale) for SOL. dff_viewport set_radar_tex_scale.
- Oct 20 2026 - Map/Model depends cleanup: 81 unused copies to _to_delete/. audioparser (Map version), model_cache, max_icon_set, max_svg_icons moved to methods/. Standalones get missing methods/core files.
- Oct 20 2026 - New methods/titlebar_func.py TitlebarMixin: one titlebar for all workshops (COL/TXD layout, hooks for extras). GUIWorkshop, COL, TXD, Model, Map, Path, Radar, Vehicle, Asset, AI, DP5 and Model Viewer converted; icons mode shows icon-only buttons.
- Oct 20 2026 - app_settings v88: _titlebars finds QWidget titlebars (IMG Factory main), so panel image paints there; strength set by Titlebar opacity.
- Oct 20 2026 - Panel image limited to some areas: AppPanelEffect keeps widget wrappers alive (tint attrs lost on GC). IMG Factory applies effects like Settings Apply on start and new workshop tabs.
- Oct 20 2026: app_settings v86: panel image Titlebar option - panels and titlebar / panels only / titlebar only; workshop top bars (COL/TXD/Model/Map/GUIWorkshop) treated alike.

- Oct 20 2026: app_settings v85: "Keep viewports solid (no bleed-through)" option (default on); off lets 2D canvases show image / desktop, 3D views always solid.

- Oct 20 2026: app_settings v84: panel image through titlebar and buttons (Titlebar/Buttons opacity), canvases/viewports excluded; new See-through windows option (no image); effects applied at startup, workshop open and to all open windows.

- Oct 20 2026: COL Workshop: COL Files + Models are docks (DockPanelsMixin, layout saved); main splitter and SplitterSizesMixin removed. Col-Workshop synced.

- Oct 20 2026: Path Workshop drag and drop: radar files (.img/.txd/images) load the map, path files (.ipl/.dat/.dtz/.rrr, several, Shift adds) load paths.

- Oct 20 2026: SA car recordings (.rrr in carrec.img, 32-byte frames) parsed in sa_path_parser; Path Workshop shows them (view), SA game load includes carrec.img.

- Oct 20 2026: Path Workshop Node Properties condensed: 3 fields per row (type/next/cross, x/y/z, median/left/right, flags), group row, world line.

- Oct 20 2026: Path Workshop crash (segfault) fixed: Node Properties field deleted inside its own edit signal; rebuild now deferred, old fields deleteLater.

- Oct 20 2026: Path Workshop: load several path files at once (Shift+click in dialog), Shift+Load adds to loaded set, file dialogs remember last folder.

- Oct 20 2026: Path Workshop loads gta3.img nodes (Carcer City etc.) and LCS/VCS game.dtz paths (view). Parser keeps SA IPL 13th path field; CC/VC paths.ipl save identical.

- Oct 20 2026: Path Workshop: delete group, reverse flow, group header edit, path colours/sizes, shift/rotate + edit + save tracks, SA roadblocks and III chase paths (view). Faster numpy draw/pick.

- Oct 20 2026: Path Workshop zoom max 10x -> 200x; zoom buttons keep view centre; deep zoom draws visible tile part only.

- Oct 20 2026: Path Workshop split: depends/path_ui_func (UI, RadarGridWidget), path_logic_func (radar load, presets), path_win_func (window, corner overlay). Main keeps class + __init__. Paths-Workshop synced.

- Oct 19 2026: Path Workshop loads single .ipl, nodesN.dat, tracks/flight/spath .dat (view only). VC ped groups (type 0) green. Parser keeps crossroad field and fractional flag3; VC paths.ipl saves byte-identical.

- Oct 19 2026: Capture Workshop: Linux portal recording crashed (undefined path, missing subprocess import); duplicate capture_sources import removed.

- Oct 19 2026: Docks: Water (Water), Hex (Inspector/Tools), Timecyc (Colours/Sky Preview), IPL (Sections), Handling (Vehicles/Stats), Capture (Captures). Drop-open for Water/Timecyc/IPL/Handling. Standalones synced.

- Oct 19 2026: GUIWorkshop: _dock_layout (side panels as docks) and DROP_EXTS drag-and-drop open. Breakable Editor: Objects / Reference docks, drop object.dat. Standalones synced.

- Oct 19 2026: Map Workshop IPL save wrote path x/y/z without x16 - now uses shared ipl_path_section_lines. Map-workshop synced.

- Oct 19 2026: Path Workshop: radar as one image, Path Nodes / Node Properties docks, load III/VC/SOL/SA paths, select/drag/add/link/delete/undo, save IPL/IDE path sections and SA nodes (backups). New methods/path_nodes.py.

- Oct 19 2026: Paths-Workshop standalone re-synced to main path_workshop.py (radar layer via Radar_Editor). Launcher updated. Old Paths_Workshop fork moved to _to_delete.

- Oct 19 2026: Radar, Path, AI, Vehicle tear-off now a real window; D / tab Dock Back returns it to its tab. Standalones synced.

- Oct 19 2026: GUIWorkshop tools (Water, Hex, Timecyc, IPL, Handling, Breakable, Capture) can tear off and dock back. Tab right-click: Tear Off Workshop / Dock Back.

- Oct 19 2026: Asset Workshop: Textures list is now a dock (DockPanelsMixin, shown when TXD loaded). Drop .dat/.img/.col/.ide to check, .txd to open.

- Oct 19 2026: D (dock back) button now re-docks torn-off COL, TXD, Model, Map, Asset into their tab. Shared redock_to_tab in methods/dock_panels.py. Standalones synced.

- Oct 19 2026: Checklists audited (comments added). Col-Workshop app_settings_system and Txd-Workshop txd_ui_func standalones synced to main.

## Oct 19 2026 - Water BMP import
- Water Workshop: BMP import only treats white as land; SOL red/blue lake pixels stay water (were turned into land). Edit + save verified byte-exact (1 cell = 1 byte).

## Oct 19 2026 - Map water scale
- Map Workshop: water grid scale in the Radar/Water Alignment window (10-400 %, 0.5 % steps, 50 / 66.7 / 100 % buttons) and Radar right-click menu. Saved per game as "scale" in data/water_offset.dat.

## Oct 14 2026 - Radar save format
- Radar Workshop: PC/Xbox tiles saved in their own format (DXT1/3/5, PAL8, 888) via shared TXD rebuild; was always DXT1.

## Oct 14 2026 - Map docks shared
- Map Workshop uses methods/dock_panels.py (collapsible dock titles, save/restore layout); own copies removed.

## Oct 14 2026 - App icons
- New app icons: Map, Timecyc, Hex, Vehicle, Handling, Breakable, SCM, Path, Asset. Used for window, docked tab, taskbar, right bar and Intro. GUIWorkshop App_icon attribute.

## Oct 14 2026 - Bug tracker
- Capture Workshop Bugs tab on TODO_bugs: priority colours, open/fixed filter, description, threaded comments with replies and images, Mark Fixed writes ChangeLog. Settings now saved (WS_DEFAULTS).

## Oct 14 2026 - Capture Workshop
- New Capture Workshop (GUIWorkshop base, app theme): HDMI/USB device, screen, window. Snapshot (PNG/JPG), record MP4/WebM, delay, hide. Linux uses desktop portal + GStreamer. Opens from Tools menu and Intro (docked tab). hdmi-usb.py replaced.

## Oct 14 2026 - Map Workshop split
- map_workshop.py (27.8k) split into 10 depends/map_*_func.py mixins + widgets. Sources verified identical; app-relative paths kept.

## Oct 14 2026 - Model Workshop split
- Settings, fonts, theme, hotkeys and About moved to depends/model_settings_func.py (ModelSettingsMixin). No behaviour change.

## Oct 14 2026 - Vehicle Workshop split
- vehicle_workshop.py split into depends/: vehicle_win, toolbar, layout, logic, tabs, common _func.py. No behaviour change; QSlider import added.

## Oct 14 2026 - TXD docks
- TXD Files / Textures are dock panels (move, float, collapse, layout saved). Shared methods/dock_panels.py, Model uses it too.

## Oct 14 2026 - Model / Vehicle lists
- Model Workshop lists every game DFF/TXD/COL when a game folder is set; exclusions menu. Vehicle Workshop loads models/vehicles.img (SOL) or gta3.img. models/vehicles|peds|weapons.col indexed with models/coll.

## Oct 14 2026 - RW-Ref
- New "MDL / WDR / Water" tab: Stories MDL, RSC5 WDR, waterpro grid, water_offset.dat, prelight, COL prims, indexed BMP.

## Oct 14 2026 - TXD list on show, app icons
- TXD Workshop fills the game TXD list when its tab opens (no IMG needed).
- Right bar, Intro and taskbar use each workshop app icon (COL, TXD, Model, Water, Radar, DP5, Hex, IPL); new icons for the rest. Encrypt/Refresh icons fixed.

## Oct 14 2026 - TXD Files panel
- TXD Workshop (in IMG Factory) lists every TXD/WTD/NFT in the game, loose and in IMGs; exclude menu. Shared methods/game_file_list.py, COL panel uses it too.

## Oct 14 2026 - Ribbon / splitters
- Ribbon Manager: hidden gauges, combos, labels now saved (toolbar/label key) and restored next session.
- IMG Factory: grip splitters; positions saved to imgfactory_layout.json and restored; side panel split reuses saved size.

## Oct 14 2026 - Background image through panels
- app_settings_system: image shows through panels, ribbons, tab bars, splitters (not viewports); new Tabs / Splitters opacity sliders. Also App-Settings-System repo.

## Oct 14 2026 - World prelighting
- Map Workshop: Generate World Prelighting (prelight button right-click, object menu): sun, ambient, directional shadows (sun shadow map) into every displayed object. Clear restores. Save World Prelighting to DFFs writes colours (first placement per model), undoable.

## Oct 14 2026 - Shared gizmo
- methods/gizmo_paint.py: COL-style gizmo for COL, Model, Vehicle; Gizmo Settings (size, lines, arrows, letters) shared. COL: Edit Mode banner + render/gizmo/select chips.

## Oct 14 2026 - COL spheres and boxes
- Sphere/Box Select Mode: click selects, gizmo moves/scales, right-click menu. Add Sphere, Add Box, Properties (position, size, material, flags), Delete; undoable.

## Oct 14 2026 - COL Files panel
- COL Workshop (in IMG Factory) lists every COL in the game: loose files and IMG entries. Right-click: exclude file/folder/IMG, show excluded, refresh.

## Oct 14 2026 - Gizmo style
- Model/Vehicle mesh gizmo and COL gizmo use Map Workshop style: bold axes, large cones, white centre, hovered handle gold. X/Y/Z labels kept.

## Oct 14 2026 - Ribbon Manager labels
- Unnamed ribbon widgets named (selection count, depth gauge, palette, game preset, TXD name/format, DP5 tool settings); no more "Action" entries.

## Oct 14 2026 - Ribbon Manager crash
- ribbon_dialog: toolbars/actions kept in Python lists, items store index; PyQt returned bare QObject from item data.

## Oct 14 2026 - Map Workshop water offsets per game
- Water X/Y/Z offsets, nudge and fix saved to <game>/data/water_offset.dat; applied on world load. radar_settings.json keeps radar offset only.

## Oct 14 2026 - Map Workshop crash
- dff_viewport _draw_water2: raw GL pointer calls; PyOpenGL pointer store crashed without GLX context (Wayland).

## Oct 13 2026 - Standalone repos synced
- 14 standalone repos: shared files updated from main, missing modules added; all launch. Paths/Zon radar_workshop.py base restored.

## Oct 13 2026 - Standalone builds
- workshops.spec + tools/build_workshops.sh: PyInstaller builds of Map, Model, Radar, Water workshops (dist/<Name>Workshop, icons copied beside exe). Tested on Linux.

## Oct 13 2026 - Model / COL Workshop gizmo
- DP5: wheel zoom keeps the pixel under the cursor (centred canvas offset handled).
- Mesh gizmo: cone arrows, X/Y/Z labels, centre dot (Model/Vehicle viewports).
- Model face moves: Faces chip Connected/Detach/Extrude.
- Face move mode: ribbon toggles synced with viewport chip and quad panes.
- UV Map dialog: box/planar projection, fit 0-1, scale, rotate, offset.
- Fill Hole works across DFF UV seams.
- Detached faces drawn orange; Detached Parts dock (float, stay-on-top pin, select, reattach) in Model and COL workshops; auto-refreshes.

## Oct 12 2026 - Radar Workshop
- Mixed tile sizes (LCS 128/256) handled everywhere: render modes, undo, draw tools, checkerboard fill, export/import sheet. Sheet export keeps alpha.
- Redraw button; Game/W/H moved into a Grid ribbon; ribbon positions saved on move and hide.
- Map Workshop world load: IMG archive results go in the same load window as preloads and summary.
- Model Workshop files panel lists every open IMG tab and refreshes when tabs change.
- Model Workshop: Mesh Select, Mesh Edit, Mesh Optimise ribbons on a second row (COL Workshop icons). Ribbon layout reset once.
- Viewport: already-uploaded textures skipped before reading pixels (DXT textures were CPU-decoded on every refresh; SA load slow).

## TODO (next session, from Oct 12 2026)
- Exit crash (sip cleanup_on_exit segfault, ~1 in 6 closes) in TXD/Path standalone; PyQt6 has no sip.setdestroyonexit, needs another fix.
- IMG Factory last: titlebar (TitlebarMixin + Tool menu, RW Ref, taskbar, AI hooks), ribbons, docked panes, status bar - same treatment as workshops.
- LCS/VCS game.dtz write: objects, instances, water still to do (paths done).
- Emojis in Model Workshop log/print strings (~280): Keith removing.
- Rebuilt MDL/WDR/WFT meshes untested in game; skinned MDL rebuild (face/vertex changes on peds) to do. DFF save: SA night colours / skin rebuild.
- Map Workshop: Bully world (.ipb placements, Bully dat). 1 of 1118 Bully NFT fails.
- TXD open: 'Alpha Channel Error' pops per texture when alpha is all 255 (common, not corrupt) - make it a log line?
- Staging rule: copy files to a new outputs/cNNNNNN folder per commit (same name sends stale cache).
- Low priority: GTA IV image formats (TODO_bugs ivCellConverter, ivXenonConverter, retrevnoCnoneXvi samples).
- Low priority: re-sync all standalone repos (Col, DP5, Hex, Map, Model-Viewer, Model, Paths, Radar, Timecyc, Txd, Vehicle, Water, Zon) from main, ready for Windows exe builds.
- App icons for Peds, IFP, Weapons, GXT, Menu: when those workshops exist.

## Oct 13 2026 - DP5 / TXD file tabs
- DP5 Save Back: any BMP (1-32 bit) or IFF keeps depth and size; dropped files register too. Title bar file tabs drop-down drives the canvas tabs.
- TXD Workshop: title bar file tabs drop-down (switch, open in new tab, close), same as COL / Model Workshop.
- DP5: each image (bitmap list and canvas tabs) keeps its own zoom and scroll; switching resizes the canvas to that image.
- DP5: mouse wheel zooms without Ctrl (Shift+wheel scrolls); dropping several images opens each in its own tab.
- DP5 Save Back: each loaded image keeps its own depth / size info; with several images the menu lists Save Back per image.

## Oct 13 2026 - Detached faces / mesh tools parity
- COL Workshop: detached faces (parts not joined to the main mesh) drawn with orange edges. col_mesh_ops.detached_faces.
- Model Workshop: Position / Move dialog (absolute XYZ or relative), Show Vertices toggle, Mirror on the Mesh Edit ribbon.

## Oct 13 2026 - Model Workshop mesh tools
- dff_viewport: face picking fixed (ray hit distance used e1 not e2), clicks and hover now hit faces.
- Edit modes: hover highlight; gizmo Move G / Rotate R / Scale S (rings, scale bars, centre = uniform), chip top right.
- Render chip [V] cycles wire/solid/semi/textured; Shift+V wire hint over shaded models; face/vertex counts bottom left.

## Oct 13 2026 - COL search / DP5 save back
- COL Workshop: mag glass button on the collisions list; filters detail and compact views by name, kept after tab switch / reload.
- DP5 Workshop: indexed BMP (1/2/4/8 bit) and IFF keep palette, depth, size; File > Save Back writes BMP or IFF with them. indexed_color_import: read/write_bmp_indexed.

## Oct 13 2026 - Map viewport gauge / zoom
- Map Workshop: viewport gauge (middle left/right, right-click to move/hide): water depth when water shown, drag sets water Z offset; radar height colours when radar on.
- Radar and Water Workshop: zoom limit scales with grid size (SOL / IV zoom in further); Water zoom now works on grids wider than the view.

## Oct 13 2026 - Water / Radar bugs
- SOL waterpro: tiles were laid out wrong (tile order vs cell order). Water Workshop and Map Workshop now match SOL Water Editor (north up).
- Water Workshop: undo/redo and BMP import/export used the wrong grid per tab; fixed. Only files named *water* open.
- Water grid depth gauge now the Depth ribbon (drag picks paint level); in-canvas gauge removed. Header method list added.
- Radar Workshop: empty grid slots show a dimmed checkerboard. dX/dY/Apply on one row; Colour/B&W/Col>Alpha icon buttons.
- ribbon_side_toolbar v2: gauges and palette turn horizontal in top/bottom ribbons (Radar, Water, Map depth gauge).

## Oct 13 2026 - Model save as / batch convert
- nif_model.write_nif_model: NIF edits saved back (untouched shapes byte-identical, same counts patched, changed meshes rebuilt).
- methods/model_convert.py: any model (DFF/MDL/WDR/WFT/NIF/OBJ) save as DFF III/VC/SA or OBJ. gui/batch_convert_dialog.py: source dir to dest dir. OBJ opens as a model.
- txd_reader.read_texture_file v3: Stories CHK/XTX detected by xet magic; textures load in Model Workshop.
- stories_mdl.write_stories_mdl: LCS/VCS PS2/PSP .mdl edits saved back; changed meshes rebuilt (new strips appended, relocations updated). lcs_geometry: V4-5 colour unpack size fixed.
- wdr_model.write_wdr_model: GTA IV .wdr/.wft edits saved back; same counts patched, changed meshes appended to physical segment, bounds updated.
- stories_mdl: ped MDLs (skinned, LCS/VCS PS2/PSP) open in bind pose; vertex edits save back.

## Oct 13 2026 - Path Workshop / gauges
- Model Workshop: V/E/F/P select never enabled (wrong attr names), mesh editing unreachable. Fixed; Object Select, "Ed" Edit Model button, "Edit Mode" viewport banner.
- Path Workshop stripped to radar loading (IMG/TXD or whole-map image), view, path node tool. 5259 to 2600 lines; open_path_workshop added.
- Radar Workshop: palette + height gauge as 26px right ribbons; blank view on start repainted.
- Water Workshop / Map Workshop: depth gauge ribbons; water shaded by Z on the same scale (ui_color.water_depth_rgb, depth_range).
- Map Workshop radar generation offers to load all IPLs, hides old radar while capturing, then offers Radar Workshop.

## Oct 12 2026 - Water Workshop objects
- Water Objects tab for SA/IV quads+triangles and III/VC rects: select, box select, drag corners/objects, add, delete, snap, Z gauge, undo. VC rect translate fixed.

## Oct 12 2026 - Radar / Map Workshop bugs
- Radar Workshop: SA load 25s to 1.5s (cached tile scaling, single checker brush, IMG memory-mapped).
- Radar Workshop: middle-drag and arrow-key pan (Home resets); Height gauge in sidebar picks water/sand/grass colours.
- Map Workshop title bar: Open (DAT/folder/model), Import (IPL/IDE/model), Export (selected IPL, changed IPLs to folder, model). Save unchanged.
- Map Workshop water: one vertex-array draw; SOL waterpro (141k cells) frame 1.16s to 0.09s.
- Map Workshop: radar on zooms out when camera sits inside one tile (was all green). Zon icon now amber box.

## Oct 12 2026 - File tabs shared
- methods/doc_tabs.py DocTabsMixin used by COL and Model Workshops. Model: tabs, Open in New Tab, drop asks replace/new tab. open_model_workshop opens every model format.

## Oct 12 2026 - Model Workshop ribbons
- Region select (rect/circle, window/crossing), Selection to Geometry/DFF, Copy as LOD, Optimum Bounds, Generate Lighting, Light View. dff_patch writes appended frames/geometries/atomics.

## Oct 12 2026 - Model Workshop mesh tools
- Vertex/face move gizmo, hide/unhide faces, selection lock (Space), game controller toggle, drag and drop, dock grips. Shared gamepad helpers in gamepad_input.

## Oct 12 2026 - Model Workshop split into mixins
- model_workshop.py keeps init, settings, docking, help, theme, hotkeys; rest in depends/ model_win, setup_ui, core_logic, list, viewport, edit, texture. Code unchanged.
- Mesh Edit (ribbon button, viewport right-click in Vertex/Face mode): COL mesh tools on DFF geometry via new methods/dff_mesh_ops.py; Mirror/Align implemented; undo.
- Save rebuilds geometries whose vertex/triangle counts changed (PC; skin/morph/night colours refused). Clean keeps UV seams.

## Oct 12 2026 - Map Workshop load window
- World load: preloads and DAT summary share one window. Load Selected IPLs: a failing IPL is reported, remaining ones still load.
- Load Selected IPLs about 2x faster: one world refresh at the end, load window table no longer relayouts per model.
- Align button: align X/Y/Z to last selected, distribute evenly, drop to ground.
- Map Workshop settings: 8 tabs (Preview into Display, new World, Performance into Loading, new Textures, Save Points/LOD Test into Navigation).
- Texture limits per format: RenderWare, GTA IV, LCS/VCS, Bully NFT; shrunk inside load workers. Bully .nft indexed.
- Map Workshop: DXT textures (RW PC, GTA IV) kept compressed and uploaded as S3TC; decoded only when shown in panels. nj_01 textures 293MB to 49MB.
- Bully NIF models: new nif_model.py; Model Workshop opens NIF, MDL, WDR, WFT, PS2/PSP DFF via shared parse_model_any. Big-endian NIF/NFT supported.
- LCS PC TXDs: PAL4 stored one index per byte (depth 8) now decodes and saves in that layout. Radar Workshop PC tiles use the shared reader (paletted tiles were blank).

## Oct 12 2026 - Load windows, docked handles
- One shared IMG load report window (DAT Browser, Map Workshop, Open); stream-only IMGs listed as skipped. Vehicle/Handling/Timecyc/Breakable: no corner handles when docked.

## Oct 08 2026 - Changelogs merged
- Older root CHANGELOG.md entries moved to the end of this file; CHANGELOG.md removed.

## Oct 08 2026 - Water Workshop depth gauge
- View menu: Depth Gauge (Z) off/left/right and Colour Water by Depth. Click a gauge tick to pick the level left-click paints.

## Oct 08 2026 - TODO_bugs fixes
- Sky: camera-centred skybox, no walls at long zoom. Radar Workshop: real DXT3/DXT5 decode (Carcer City tiles). LCS/VCS paths from GAME.DTZ.
- Game folder load now reads SA nodes, water, tracks, waterpro (Carcer City paths/water; SOL Data/ waterpro).

## Oct 08 2026 - LCS/VCS PS2/PSP from GAME.DTZ
- New stories_dtz.py (objects, placements, water, IMG dir) and stories_mdl.py (.mdl). GTA3PS2/PSP IMGs open named. PS2 texture unswizzle and mips in xtx_reader.

## Oct 08 2026 - Radar/Water from DAT Browser game
- Radar and Water Workshops: with no IMG tab active, load the DAT Browser's game (gta3.img / radartex.img / IV radar.img; waterpro.dat / water.dat).

## Oct 08 2026 - PS2 III/VC/SA in Map Workshop
- New methods/ps2_geometry.py: PS2 native DFF (Native Data PLG) decode, matches PC. model_cache uses it. SA PS2 path nodes load (MODELS/ case).

## Oct 08 2026 - Docked Radar/Water open empty
- Radar Workshop: loads the IMG current when opened (tab switch cleared it first). Water Workshop: auto-loads that game's waterpro.dat/water.dat.

## Oct 08 2026 - Per-game radar/water alignment
- Map Workshop: right-click Radar or Water opens alignment window (nudge radar/water, step 1/10/50/100, water fix toggle). Saved per game in radar_settings.json. New gui/radar_align_dialog.py.

## Oct 08 2026 - Radar/water fix setting
- Map Workshop settings: "Radar/water fix" mode (VC only / All games / Off) replaces the VC-only checkbox. Ported LCS detects as VC; set Off.

## Oct 08 2026 - .dir-less IMG detection
- img_core_classes: .dir-less IMGs with no valid embedded directory (LCS commer/indust/suburb, PS2 GTA3_N split parts) give a clear error instead of junk entries.

## Oct 08 2026 - One window for world IMG loads
- Map Workshop world load: IMG tabs open with one log window (header, per-IMG stats, timed close) instead of an error popup per failed IMG. New gui/img_batch_load_dialog.py.

## Oct 08 2026 - Radar Workshop formats
- Radar Workshop: PS2 and War Drum mobile (III iOS/Android) tiles load and save in own format; SA iOS/Android radar from texture DB (gta3.txt/.toc/.dat), saved back.

## Oct 07 2026 - Texture limit, LCS radar
- Map Workshop texture limit now applied on load for all formats (TXD, WTD, PVR, PSP/PS2, mobile, embedded); limits from 16px. Mip levels dropped.
- Radar Workshop: LCS mobile/PSP radar tiles (PSP natives) load and save in place; were blank.

## Oct 07 2026 - LCS mobile models
- New methods/lcs_geometry.py: LCS iOS/PSP DFFs (geometry chunk 0xF00D, VIF strips) decoded; Map Workshop now draws LCS models from gta3.img.

## Oct 07 2026 - Flat iOS installs
- gta_dat_parser: flat iOS app folders (III gta3.app, SA gta3sa.app) detected and loaded; .dat paths resolve by file name, misc_PVR.txd style names, every app IMG indexed.
- Map Workshop: .dat game root via dat_game_root (data/, sol/, IV, flat).

## Oct 07 2026 - Water and Radar Workshop GTA IV
- Radar Workshop: GTA IV radar.img (12x12, radarN.wtd 512px) opens; edited tiles save back as .wtd, IMG rebuilt V3 encrypted.
- Water Workshop: GTA IV water.dat opens (no header); extra value kept on save. Quad edit now sets corner X/Y/Z; Add works for SA/IV quads.

## Oct 07 2026 - GTA IV radar
- Map Workshop radar layer: GTA IV radar.img tiles (radarN.wtd, 12x12, 6000 units) now shown.

## Oct 07 2026 - GTA IV collision
- New methods/iv_bounds.py: GTA IV .wbn static bounds and .wbd bound dictionaries to collision triangles.
- Map Workshop: IV object collision from .wbd; area .wbn collision shown with visible WPLs.

## Oct 07 2026 - GTA IV water
- GTA IV common/data/water.dat loads (no header, 30 values per quad); Map Workshop shows IV water. SA water.dat unchanged.

## Oct 07 2026 - Map Workshop GTA IV WPLs
- IPL window: GTA IV .wpl files showed nothing; now list INST rows. Streamed IMG .wpl (_streamN/_strbigN) linked to parent and load with it.

## Oct 07 2026 - GTA IV models in Map Workshop
- New methods/wdr_model.py: GTA IV .wdr, .wdd (LOD dictionaries) and .wft (fragments) to model geometry; bone transforms applied.
- Map Workshop loads IV models and .wtd textures from IMGs, including textures embedded in models.
- TXD parents (txdp) now followed for textures, all games; txdp lines no longer stored as object 0.

## Oct 07 2026 - GTA IV gta.dat root
- Map Workshop: GTA IV common/data/gta.dat used common/ as game root; now GTAIV/. Folder load resolves root first.
- Picking GTAIV/common folder was detected as SA; now GTA IV (Map Workshop, DAT Browser).

## Oct 07 2026 - Texture coverage, all 8 resource folders
- Mobile texture DBs without .txt load (names generated); RLE segment sizes fixed for PVRTC (16/32).
- iOS LA8 (0x190A) textures decode/encode. Manhunt TXDs no longer taken as War Drum mobile.
- Manhunt header-less PS2 rasters load; SA LD_OTB trailing filler kept, all 57 textures load.
- PSP mipmapped textures: all levels decoded, saved (levels linear, not swizzled).
- Loose PowerVR .pvr (PVRTC) open/edit/save in TXD Workshop: methods/pvr_texture.py.

## Oct 07 2026 - TXD dialogs start folder
- TXD Workshop export/save/folder/mipmap/bumpmap dialogs start in last used folder (exe folder before); Save As and exports remember folder.

## Oct 06 2026 - Rage versions, IV depth
- GTA IV IMGs: columns relabelled Rage Flags / Rage Version (e.g. v110 Drawable, v8 Texture Dict); plain entries show file type.
- Bully Gamebryo entries show Gamebryo version. TXD info: Rage/Gamebryo Version label.
- GTA IV/Bully DXT textures showed 4bit; now 16bit like RW TXDs.

## Oct 06 2026 - GTA IV city placements
- Dat Browser GTA IV: streamed *.wpl in map IMGs loaded (432 files, 157k placements); cars 56 / strbig 64 byte records.
- IV IDE mlo (interior) headers indexed; all placements resolve, 0 warnings/errors.

## Oct 06 2026 - GTA IV IMG save, texture names
- GTA IV IMG entry sizes were resource flags (reads ran to file end); now blocks*2048-pad.
- GTA IV IMGs save/rebuild as V3 (re-encrypted); unedited rebuild byte-identical. Rebuild no longer writes them as VER2.
- Pending entry.data (TXD/Asset save to IMG) now used by every rebuild; was ignored.
- TXD Workshop IMG list: hover shows texture names; search matches texture names. methods/txd_reader texture_names().
- Dat Browser TXD column: hover lists textures (read from IMG). Non-RW loads log every texture name, size, format.
- Model/Map open dialogs accept .wtd .nft .xtx .chk; saving them builds a new SA TXD.
- Dat Browser GTA IV: Steam folder, GTAIV, common/data or gta.dat path all work; GTA IV path preset; ID tooltip shows name hash.

## Oct 06 2026 - Asset Workshop reader, GTA IV rename
- Asset Workshop uses methods/txd_reader (old parser + 5 decoders removed, ~700 lines); output identical on 854 textures.
- GTA IV .wtd textures can be renamed (name fits old slot; hashes re-sorted).
- PSP in-place TXDs and Stories .xtx/.chk: texture/alpha rename in place (name must fit existing slot).
- Bully PC .nft/.txd textures can be renamed (file name and Filename extra string; path/extension kept).

## Oct 06 2026 - Dat Browser GTA IV profile
- GTA IV encrypted IMGs: last table name was garbage (e.g. radar.img hrFI_y); partial tail block is plain, not decrypted. Encrypt/decrypt tool same.
- GTA IV game/profile: gta.dat common:/platform:/ paths, images.txt IMG list, IV IDE objs (synthetic IDs), binary .wpl reader (hashes resolved).

## Oct 05 2026 - GTA IV, Bully PC, shared TXD reader
- GTA IV .wtd (RSC5): read, edit, save in place; xtd_textures IV reader fixed (was RSC7 guess, never loaded).
- Bully PC Gamebryo .nft/.txd (DXT1/5, RGBA, RGB, PAL8): read, edit, save. New methods/nif_textures.py.
- TXD Workshop opens .wtd/.nft entries inside IMGs (GTA IV map IMGs incl. encrypted); saves back without RW version prompt.
- Fixed open crash (UnboundLocal QMessageBox) in open_txd_file. requirements: + pycryptodome.
- IMG Factory open/drag/file list: .wtd .nft .xtx .chk route to TXD Workshop, not IMG loader (TEXTURE_EXTS in txd_reader).
- TXD Workshop: Menu button left of Settings (docked and standalone); open dialogs start in last used folder, not exe folder.
- pycryptodome added to startup dependency check, Windows launcher and imgfactory.spec.
- GTA IV IMGs: missing pycryptodome now shows install message instead of empty archive; duplicate AES key removed.
- Txd-Workshop spec v4: root settings/ copied beside exe; symlinked apps/ folders followed; utils bundled.
- New methods/txd_reader.py: workshop parser + decoders moved out; Model, Map, Vehicle, viewers now read every platform (txd_parser wraps it).

## Oct 05 2026 - Mobile texture DB save
- VC/SA Android and iOS texdb (.dat/.toc/.tmb, DXT/ETC/PVR/UNC): edits saved via Save button; unedited saves byte-identical.

## Oct 05 2026 - TXD platforms: mobile, PSP, Stories, PS2 mips
- GTA III iOS/Android (War Drum UNC/PVR) TXDs: read, edit, save (PVRTC encoder, needs scipy).
- LCS iOS PSP-native TXDs, VCS/LCS .xtx/.chk (PS2/PSP): read, edit, save in place.
- PS2: mipmapped textures save all levels; swizzle detection fixed (LC HUD, VC MISC, SA/Bully small icons).

## Oct 05 2026 - TXD undo
- Rename, alpha rename, remove mipmaps, alpha import record undo before the change; history cleared on open/new/close.
- Mipmap Manager (import/clear/delete/level import) and Bumpmap apply undoable; level export/import implemented. Docked hotkeys no longer clash with IMG Factory.

## Oct 05 2026 - PS2 TXD edits, Save button
- PS2 (III/VC/SA/Bully/LCS) texture edits saved in place: palette rebuilt, GS swizzle kept. Size/format fixed; mipmapped PS2 not yet.
- TXD Save buttons (title bar + panel) enable on edit and save to the open file; File menu Open/Close/Convert wired.

## Oct 05 2026 - Xbox TXD read/write
- methods/txd_platform_xbox.py v2: unswizzle, PAL8/PAL4 palettes, DXT1-5 codes; SA effects no longer blank.
- Xbox textures can be edited and saved in any format (swizzled, power-of-two for uncompressed).

## Oct 05 2026 - Model/Map TXD save
- Model and Map Workshop save TXDs through txd_splice (unedited textures byte-exact). Radar tiles too. Old txd_serializer.py removed (wrote invalid files).

## Oct 05 2026 - TXD save fixes
- New TXD writer (methods/txd_splice.py): all PC formats, D3D8/D3D9 kept, filter flags patched, PS2/Xbox renames, version convert re-encodes for III/VC.
- Bumpmap/reflection stored in IMG Factory extension plugin; game-safe. Numpy DXT1/3/5 encoders with 1-bit alpha.
- Loader: per-level size for all PC formats, palette read once. Unsaved-changes prompt; _set_current_rgba wrote wrong row.

## Oct 05 2026 - TXD/COL icons
- New icons: Reset View (rings with eye), Convert Format (red circle to green triangle), Compress/Uncompress (G-clamp closed/open). Used in TXD, COL, Asset.

## Oct 01 2026 - DP5 stickers
- Stickers stamp at 20x20 px (aspect kept); background and white halo removed so round emojis have alpha edges.

## Oct 01 2026 - COL Workshop menus and selection
- Click a selected face or vertex again to deselect. Show Vertices toggle (red dots). New back-face icon.
- Menu drop-down left of Settings lists every command; right-click menus get key tools and Edit Model. Surface Editor renamed Edit Model; missing tooltips added.

## Oct 01 2026 - Settings dialog layout
- COL/TXD Workshop apply panel image and transparency at start-up and on theme change.
- Apply Theme: separate tick box left of the label; Fonts one row each; Button style dropdown, tints in two columns; Panels: previews column plus background settings; Gadgets condensed; UI Management table rows with colour swatches.

## Oct 01 2026 - Colour transparency
- Colors tab: transparency column (0-100) for backgrounds, panels, ribbons, buttons, title bar, menus, selection, table rows, splitter, scrollbar, dialogs; saved with theme. Menu - Background colour added.

## Oct 01 2026 - COL Workshop standalone file tabs
- Dropping a COL on an open file offers Open in new tab standalone too; title bar drop-down (right of Settings) switches, opens and closes tabs. Docked uses IMG Factory tabs.

## Oct 01 2026 - Theme image/transparency saved; Ribbon Manager hide and dividers
- Panel image copied to images/ beside settings or theme JSON (relative path); effect, image and transparency keys saved in themes and loaded on theme change.
- Show-through tint uses Transparency tab: Panels (lists, tabs), Widgets (toolbars).
- Ribbon Manager: untick to hide buttons, Add/Delete Divider; order, moves, dividers and hidden buttons saved and restored.

## Oct 01 2026 - COL from DFF, mono ribbon icons, panel image options
- COL Workshop: COL from DFF (render mesh, LOD/damage parts skipped); surfaces from DFF texture names (grass, sand, wood, metal...).
- Ribbon Manager: Mono icons option, saved per workshop.
- Panel image: Across window mode (one image over all panels); optional show-through on lists, toolbars and tabs tinted by their colour.

## Oct 01 2026 - Settings: panel background image
- Panels tab image never drew on panels; now painted with mode and blend opacity. Panel effects use an event filter, so they apply live without restart.

## Oct 01 2026 - COL Workshop: CE II features (Mesh ribbon)
- Hide/unhide faces, selection lock (Space), select by material, Shift+drag region select (rectangle/circle, crossing/window).
- Copy as LOD, mesh from shadow, clear parts, delete isolated vertices, optimum bounds.
- Face groups read/write/generate/show; lighting generator and light view; VC to SA materials.
- Duplicate check, batch conversion; CST/3DS/X/DFF import, CST2 export, attach COL to DFF (new methods/col_exchange.py).
- CE II toolbar images in icons/ for the Ribbon Manager.
- CE II tools split into toolbars: Select, Mesh, Face Groups, Lighting, Convert, Exchange.

## Sep 30 2026 - COL vertex editing
- Vertex mode: click, Ctrl+click, drag box select; gizmo move/rotate/scale on selected vertices; controller too.
- Vertex tools: position dialog (absolute/relative), create face, delete (Del), weld, mirror, select all/none/invert, faces inside.
- Split Selected Faces adds a centre vertex.
- Unique SVG icons for vertex/face tools, surfaces, shadow mesh, conversions, render mode, merge, select none.

## Sep 30 2026 - TXD multi-select, resize, Paint window, Build 431.105
- Shift/Ctrl select several textures: flip, rotate, resize, colour adjust, seamless, snow, alpha coverage apply to all; one undo step; mip levels rebuilt.
- Resize dialog: current size above, width/height together, keep ratio, power of two, presets. Old resize scaled with the wrong size.
- Paint opens DP5 as its own custom window (no system frame) with Apply/Cancel.

## Sep 30 2026 - TXD controller, grip splitters, DP5 docks, Build 431.105
- TXD game controller (Navigation ribbon toggle, saved): left stick pan, L2/R2 zoom, D-pad texture, Circle reset, Square flip, Triangle view, L1/R1 tab.
- TXD Paint loads texture via DP5 _load_rgba (size, palette, bitmap list).
- TXD Pick Background crashed when no colour set yet; starts from theme colour.
- TXD/Asset Check DFF and Build from DFF found no materials; now read DFF texture names via rw_chunks.
- TXD Save (Ctrl+S) wrote the original DXT data back, dropping pixel edits; now splices like Save As, mip levels rebuilt. New TXDs save (no placeholder encoder). Version convert wrote into the size field.
- Mipmap/Bumpmap windows follow the theme (hard-coded styles removed); bumpmap no longer shown Present when empty.
- TXD Undo: title bar button was never enabled; delete, rename, duplicate, paste, create, format, upscale, mipmaps, bumpmap import now undoable; selection kept.
- Grip splitters: bumpmap window, DP5 ribbon manager, SVG icon browser; DP5 dock separators show the grip (GripDockSeparators).

## Sep 30 2026 - TXD audit: dead code, bugs, COL features, Build 431.105
- Removed 45 dead TXD methods/aliases/stubs; hotkeys wired directly; Help F1 opens TXD info.
- Fixed: double right-click menu, Convert/Upscale/Save As menu items, settings never saved, Auto-Generate mipmaps hang (TXD, Asset), Black/White background.
- Emoji, ticks, arrows removed; mipmap/bumpmap buttons use SVG icons.
- TXD gets COL features: grip splitter with saved sizes, compact mini toolbar, Windows frame fix, xcb block, drag and drop (.txd/.img/images).
- Splitter save/restore shared: SplitterSizesMixin in methods/grip_splitter.py (COL and TXD).

## Sep 30 2026 - TXD App_name tidy, Build 431.105
- TXD titles/messages use App_name (one definition, txd_ui_func); build 39; empty section markers removed; error message f-strings mended.

## Sep 30 2026 - TXD Workshop split, shared ribbon/texture code, Build 431.105
- TXD Workshop split: depends/txd_win_func, txd_ui_func, txd_logic_func mixins; main keeps init, settings, docking, help, theme, tabs.
- New methods/ribbon_dialog.py: one Ribbon Manager + custom icons for COL, TXD, Model, Map, Asset (5 copies removed).
- New methods/txd_dialogs.py, txd_dxt_encode.py: bumpmap/mipmap/properties/preview windows and DXT encoders shared by TXD and Asset.
- TXD/Asset _create_*_icon wrappers replaced by SVGIconFactory icons; dead _ensure_depends_structure, _call_external_upscaler removed.
- TXD settings json moved to user config dir; Asset Integrity Check no longer crashes with nothing loaded.

## Sep 30 2026 - COL custom ribbon icons, Build 431.105
- Ribbon Manager: Set Icon / Reset Icon per action from root icons/ folder; saved in col_workshop.json, kept on theme change, included in presets.

## Sep 30 2026 - COL mesh optimise, Build 431.105
- Optimise Mesh (Edit ribbon, face menu): Clean (lossless), Merge flat areas, Decimate (lossy); selected or all models, undo. SA test: 6613 to 4233 faces.
- Default last_img_output_path blanked (was /home/x2).

## Sep 30 2026 - COL PS5 controller, Build 431.105
- COL viewport game controller (Edit ribbon toggle, saved): Map Workshop layout; Cross select/grab, left stick moves selection, right stick orbit, L2/R2 zoom, Triangle mode, L1/R1 axis.
- Undo re-selects its model; Move/Rotate/Scale chip widened.

## Sep 30 2026 - COL edit tools, Build 431.105
- Gizmo moves/rotates/scales selected faces (whole model if none), arrows and rings clickable, undo, bounds rebuilt; S = scale gizmo.
- New Edit ribbon + face menu: detach, selection to model/COL (copy or move), delete, vertex mode + weld, fill hole, box/sphere to mesh and back, scale, centre, merge COL files.
- New methods/col_mesh_ops.py (shared geometry) and depends/col_edit_func.py (COLEditMixin).

## Sep 30 2026 - COL shadow mesh, ghost fills, dead code, Build 431.105
- COL3 shadow mesh now read, drawn (View toggle, magenta), created, removed, undone, saved; lines and flags kept on fresh writes (574 SA models verified).
- Edits that change counts now save (fresh record) instead of refusing.
- Spheres/boxes drawn with translucent ghost fill.
- Removed duplicate mesh editor methods, no-op panel method, placeholder settings tab; shadow_verts renamed shadow_vertices.

## Sep 30 2026 - COL face picking, Build 431.92
- COL viewport _pick_face: click anywhere inside a face (topmost wins); was centroid within 20px only.

## Sep 29 2026 - Windows 11 frame, Build 431.92
- New apply_windows_frame (imgfactory_ui_settings): removes white DWM border on frameless windows, rounded corners. Used by COL Workshop standalone.

## Sep 29 2026 - Exe settings default, Build 431.92
- Exe builds: appfactory.settings.json and IMG Factory app settings live in settings/ beside the exe; bundled file copied as default on first run.

## Sep 29 2026 - Portable settings for exe builds, Build 431.92
- New img_factory_settings.get_user_config_dir: exe builds save tool settings in settings/ beside the exe; source runs keep ~/.config/imgfactory. 26 files switched.

## Sep 29 2026 - Windows start fix, Build 431.92
- xcb/opengl env forced on Linux only: col, model viewer, AI, DP5, map, model, radar, vehicle workshops. Windows builds now start.

## Sep 29 2026 - COL Workshop split into mixins, Build 431.92
- col_workshop.py keeps init, settings, docking, help, theme, tabs; rest in depends/ col_win, col_setup_ui, col_core_logic, col_list, col_paint, col_viewport.

## Sep 29 2026 - COL Workshop UI, Build 431.92
- New methods/grip_splitter.py: ribbon-style splitter grips; splitter sizes saved; list pane 220px default.
- Compact icon-only buttons: Surface Data tab, mesh editor. GL toggle icon fixed.
- Ticks, crosses, arrows replaced by SVG icons; emojis removed from COL logs.

## Sep 29 2026 - COL Workshop fixes, Build 431.92
- Mesh/surface editor, duplicate, copy used hidden list; now use selected model.
- Hotkeys wired (copy, paste, delete, duplicate, import, export); invert Ctrl+Shift+I; F1 help.
- Save As, export selected, import, find, details, close tab wrappers fixed; name field rename saves.
- Damaged COL records counted on load; save asks first.
- unified_menu deactivate_tool: removes action before menu is freed (QAction deleted error).
- AI_Rules.md: rules 20-26 workshop layout.

## Sep 28 2026 - COL convert surface table, Build 431.92
- Convert dialog lists used surfaces with editable GTA3/VC <-> SA target. SA originals restored on converting back. Windscreen piece flag mapped (SA 19 / VC 17).

## Sep 28 2026 - COL version convert saves, Build 431.92
- Convert (COL1/COL2/COL3) was lost on save (original record reused); now written fresh. Optional GTA3/VC <-> SA surface remap (col_materials.convert_material_id).

## Sep 28 2026 - COL drop onto open file, Build 431.92
- Dropping .col on a COL Workshop with a file open asks: Add to current (models appended, unsaved) / Open in new tab / Cancel. Before it replaced the open file.

## Sep 28 2026 - COL drag and drop, Build 431.92
- COL Workshop accepts dropped .col/.img: first opens there (tab renamed), others open in new COL Workshop tabs.
- Main window drop with no IMG tab active now opens files instead of doing nothing; garbled log prefixes removed.

## Sep 28 2026 - SA COL tested, Build 431.92
- Tested all COL in GTA SA gta3.img/gta_int.img (251 archives, 10,155 COL2/COL3 models): load, unedited save identical, edits kept, fresh write reparses.
- Loader resyncs one byte back on misaligned records (SA peds.col: 26 of 30 models, was 6).

## Sep 28 2026 - One set of COL classes, Build 431.92
- col_core_classes, COL_Parser, COL_Materials, col_parsing_helpers, col_structure_manager, col_preview_generator removed; all tools use col_workshop_classes/loader. Old parser misread COL1 boxes/mesh.
- COLFile.save_to_file/to_bytes added; renames now saved; SA sphere patch order fixed; single-model export writes valid COL.
- Vector3 mutable + indexable: gizmo moves loaded spheres/boxes. COL Mesh Editor opens (missing _btn). Build COL from TXD stubs fixed.

## Sep 28 2026 - COL table code merged, Build 431.92
- methods/populate_col_table.py is the one COL table module (shared row builder). Removed col_functions, col_loader, col_parsing_functions, gui/col_display, col_workshop_structures.
- COL/Model/Map "replace model" now refreshes their own model list.

## Sep 27 2026 - COL/DFF depends copies merged, Build 431.92
- Removed 13 depends/ copies of COL/DFF modules; all workshops import apps/methods/ (old copies had COL\x02 fourcc bug, no splice save).
- COL writer rewritten to match parser: COL1 order, COL2/3 offset table, spheres/boxes surfaces. COL2/3 spheres read center-first.

## Sep 27 2026 - Shared button mode, Build 431.92
- New methods/button_mode.py; TXD, Asset, Map, COL use it. COL Workshop Button Display change no longer crashes. Dead TXD _apply_button_mode removed.
- Model/Map: f-string fixed so files parse on Python 3.11.

## Sep 26 2026 - Broken calls and _get_ui_color copies, Build 431.92
- 31 _get_ui_color copies now use methods/ui_color.py; fixes DP5 Character/Font Editor crash (WindowTesco typo).
- DP5 batch Amiga .info export works (_encode_amiga_info with palette modes); dead font copies in _SpriteEditor removed.
- Model/Map: Button Display menu, COL entry click in left list fixed. DAT Browser split icon sync fixed.
- Removed dead code: gui_layout_custom (16 methods), radar menu, GUIBackend button, TXDSerializer parser, Map depends svg_icon_factory.

## Sep 26 2026 - Model/Map dead viewport removed, Build 431.92
- Removed unused COL3DViewport copies in Model and Map workshops (~3,800 lines) and gui_layout_custom placeholder.
- Model select no longer errors on COL models; removed duplicate depends/txd_parser.py copies.

## Sep 26 2026 - TXD/Asset Workshop broken calls, Build 431.92
- Bumpmap Manager opened with crash (missing middle panel); reflection maps never generated; closing it removed TXD tool menu. Fixed.
- Fixed Ctrl+O/Open TXD, bumpmap import, XTD open, Button Display menu; dead level-card copies removed.

## Sep 26 2026 - Tab switch handler, Build 431.92
- setup_tab_system no longer disconnects _on_tab_changed; tool menu, status bar and taskbar sync on tab switch again.
- Restored _import_col_data in COL, Model, Map workshops (removed as dead; Tool menu Import COL crashed).

## Sep 25 2026 - Smart IPL conversion, Build 431.92
- INST lines classified by content (III, VC, SA, interior-before-name, extra field); convert any to VC/SA/LC; Repair lines; parser reads swapped lines.

## Sep 25 2026 - IPL Format Checker, Build 431.92
- New IPL Format Checker (IPL list menu / Convert menu): layout, scale 0/1 counts, interiors, bad lines; Scale 0->1, 1->0, Fix SA for VC, Fix VC for SA with backups.

## Sep 25 2026 - SOL SA objects invisible, Build 431.92
- Converted IPLs store scale 0,0,0 ("no scale"); viewport drew them at zero size. Now drawn at 1,1,1; file data unchanged.

## Sep 25 2026 - Parallel load hang, Build 431.92
- Parallel IPL load could hang waiting on workers; now polls with UI kept alive, and if workers go silent for 20s they are stopped and the rest parse in-process.

## Sep 25 2026 - File tab limit, Build 431.92
- Tab bar shows the 5 most recent IMG/COL tabs at full width; the rest in Files dropdown. Workshop tabs always shown. Tab switch now syncs taskbar.

## Sep 25 2026 - Parallel model loading, Build 431.92
- IPL loads parse DFF/TXD in worker processes; new Map setting "Parallel load workers" (Auto = cores - 2, 1 = one at a time).

## Sep 25 2026 - One IPL load dialog, Build 431.92
- Single, multi-select and Load Options IPL loads share one dialog: file bar, Files i/N, per-model progress and texture count, messages, 5s timed close with Keep open.

## Sep 25 2026 - IPL progress, file tabs, intro icons, Build 431.92
- Map: IPL load shows per-model progress; loading windows paint first.
- 5+ open files: compact tabs, Files dropdown, taskbar IMG+ group.
- Intro page uses each tool's own icon.

## Sep 25 2026 - Map gizmo crash, Build 431.92
- Selecting an object crashed Map Workshop: footprint outline unpacked 2 of 3 cached values.

## Sep 25 2026 - Button audit complete, Build 431.92
- All toolbar, right-click and workshop buttons exercised in test; remaining crashes fixed (DP5 menus/font picker, settings handle options, IMG Browser undo).

## Sep 25 2026 - Workshop button audit, Build 431.92
- Every workshop button clicked in test: fixed COL Save/Export/Create before load, Model Toggle Shading and paint exit, Vehicle LOD/Wheels/Cols, Master IDE Save/Add/Relocate.
- MapSettings singleton no longer overrides __new__ (segfaults on PyQt 6.11).

## Sep 25 2026 - More undefined names, Build 431.92
- col_loader typing import broke COL threaded loading; settings hero label; dead code in settings drag area, radar, handling editor.

## Sep 25 2026 - Right-click menu, Build 431.92
- DFF Model Info shows real frames/geometry/textures; IDE View Definitions and COL Analyze now work (were "not available").

## Sep 25 2026 - Button audit fixes, Build 431.92
- Radar, Vehicle, Paths, Model Viewer failed to open (unused requests import); IDE editor crash (QWidget) and open_ide_editor override clash; IPL taskbar icon.

## Sep 25 2026 - Crash fixes, core cleanup, Build 431.92
- Fixed: Batch Rebuild thread, extraction menu setup, IMG Browser batch sort, pin entries, info bar, icon browser, ValidationResult, IMG load thread imports.
- Removed unused GUI classes from img_core_classes and 3 unused modules.

## Sep 25 2026 - Theme colour crashes, Build 431.92
- New methods/ui_color.py get_ui_color; Model Workshop, TXD/Asset preview, grip handle, Missing TXD dialog, DP5, MUI widgets lacked _get_ui_color.
- COL mesh editor failed to import; DAT taskbar icon; broken warning icon.

## Sep 25 2026 - Toolbar button fixes, Build 431.92
- File List, Merge View, Search and Refresh buttons crashed (undefined names); now wired. Removed junk edit_veh_file and duplicate _create_toolbar fragment.

## Sep 25 2026 - TXD Workshop fixes, Build 431.92
- TXD Workshop: ~1,700 dead lines removed; Texture Properties dialog crash, titlebar menu crash, settings log crash, mipmap typo fixed.
- Removed no-op img_integration.py and dead highlight code.

## Sep 25 2026 - Dedupe context/menu functions, Build 431.92
- imgfactory: 1,600 dead lines removed; menu/rename/file-op functions now only in gui_context; comprehensive.py (duplicate) deleted.
- get_selected_entry_info tab-aware; open dialog uses core/open.py.
- Removed 12 unused modules; quick export, reload, file extraction imports fixed.

## Sep 24 2026 - Unused modules, IMG core leftovers, Build 431.92
- Removed 19 unused/duplicate modules incl. gui/main_window.py, File_Browser/; gui/__init__ emptied.
- Convert IMG Format was overridden by a broken copy; now uses core/convert.py.
- replace/convert: missing tab_system import added; dead IMG_Editor core branches removed.

## Sep 24 2026 - IMG Factory imports, Build 431.92
- Export Via, Quick Export, Dump, Import Via, Remove Via pointed at real core modules; removed shadowed open_file_dialog and 2 unused setup methods.

## Sep 24 2026 - Map/Model Workshop imports, Build 431.92
- Texlist TXD browse/add and Save TXD used missing functions; now txd_parser / serialize_txd_file.
- Build COL from DFF rewritten with real COL classes (was crashing).

## Sep 24 2026 - COL Workshop cleanup, Build 431.92
- Removed ~2,100 dead lines (old COLEditorDialog, unused methods); settings dialog crash fixed (coll_form, Apply widget names); emojis removed.

## Sep 24 2026 - Context menu imports, Build 431.92
- gui_context: removed 3 duplicate COL functions, now imports shared ones; fixed 16 "from gui" imports.
- Removed duplicate get_selected_entry_info, view_txd_textures, col_workshop_display.py.

## Sep 24 2026 - Map Workshop: IPL Object Editor, SOL VC IPLs, Build 431.92
- IPL Object Editor now a plain window; floating dock came up black on Wayland.
- SOL: IPLs with 13-field inst lines parsed and saved in VC layout, cull too.

## Sep 24 2026 - Import fixes, Build 431.92
- Fixed 9 broken import paths; col_operations moved to methods/ with 5 missing functions added.
- COL editor calls repointed to COL Workshop; col_dialogs emojis removed, QWidget import added.

## Sep 24 2026 - Components: removed 53 unused duplicate files, Build 431.92

COL 37, TXD 6, Vehicle 5, File_Editor 2, Asset / Dat / Master IDE 1 each. Nothing imports them; live code uses apps/methods and apps/core copies.

## Sep 24 2026 - Model_Editor: removed 33 unused files, Build 431.92

31 unused depends/ copies, plus unused model_mesh_editor.py and saved.py fragment. All Model_Editor imports resolve.

## Sep 24 2026 - Model Workshop: dead code removed, settings dialog crashes fixed, Build 431.92

~2,950 unreachable lines removed (old COL editor leftovers, unwired stubs, shadowed duplicate methods, unused imports).

Settings dialog (Preferences key) crashed: coll_form typo, Apply read seven widgets that do not exist; fixed to the real shadow checkboxes. Status bar and light-preset icon size undefined names fixed.

## Sep 24 2026 - Model Workshop: keep opened models, Build 431.92

Opened IMG models get an open icon; clicking swaps back without reparsing. Right-click: Close model / Close all, Save / Cancel / Close prompt when changed.

Save of an IMG-opened DFF now also writes back into its IMG entry (was temp file only). open_dff_file split into parse + _show_dff.

## Sep 24 2026 - SCM Workshop: rule cleanup, Build 431.92

Removed local icon fallback class and bare except (rule 11), tick emoji and arrow glyph (rule 4), duplicate and unused imports; standard file header.

## Sep 24 2026 - Hex Workshop: RW Analyze parity, Build 431.92

Struct field editor (Clump, Frame List, Geometry, Material, Texture, Atomic, Material List, TXD, Texture Native) via new methods/rw_structs.py. Move section up/down, add empty section, rename String / Texture / Texture Native.

Find section by type. Hex cursor selects matching tree node. rw_chunks: move_section, make_section, replace_payload, string_payload, node_at; 0x510 named Native Data PLG.

## Sep 24 2026 - Map_Editor: removed 46 unused files, Build 431.92

44 unused depends/ copies of methods/ files, plus unused dockable_toolbar.py and model_mesh_editor.py. Import check passes; recoverable from git history.

## Sep 24 2026 - Map Workshop: prelight bake to DFF, Build 431.92

Viewport right-click > Bake Prelight: ambient + sun colour, azimuth / elevation, strength (new depends/map_prelight.py). Sun turned into each model's space by its placement.

Only DFFs that already carry prelit colours are baked; written via dff_patch into the IMG entry (archive backed up), undoable.

## Sep 24 2026 - Map Workshop: IDE raw-line editing for all sections, IDE edits in save points, Build 431.92

Object Editor IDE line shows the real file line; any section (objs, tobj, cars, peds, hier, 2dfx...) editable. Parsed with IDEParser, model ID locked, undoable, written with ID check and original line ending.

Save points and mod package export include pending IDE edits. Removed field-position IDE writer (replaced).

## Sep 24 2026 - Map Workshop: game controller, edge snapping, Build 431.92

New methods/gamepad_input.py (pygame SDL GameController, PS5/PS4/Xbox). Settings > Navigation enables it. Right stick orbit, L2/R2 zoom, left stick pan or move grab, Cross select/grab/drop, Square add, Circle cancel.

Triangle Move/Rotate, L1/R1 constraint, D-pad Z / 15 deg, Options edge snap, Create duplicate, touchpad drop to ground, L3 fine. Centre reticle.

Edge snap now works: side-to-side, stack on top/under, centre-to-centre via model bounding boxes; snapped neighbours outlined green, rumble on contact. pygame added to requirements.

## Sep 24 2026 - Map Workshop gizmo: chips, move/rotate modes, arrowheads, footprint, height line, Build 431.92

Floating chip bar: Move / Rot, X / Y / XY / Z, height label. W / E modes, Tab / Shift+Tab constraint. Drag selected object body under constraint.

Rotate mode shows one ring. Solid cone arrowheads. Dashed footprint outline (convex hull, cached). Height line to ground.

## Sep 23 2026 - Map Workshop: diff view, mod package export, camera bookmarks, Build 431.92

Show Changes: per-IPL changed / added / removed objects vs last load/save or any save point. Export Mod Package: changed and saved IPL / IDE / stream files, game-relative, readme + zip (new depends/map_workflow.py).

Camera bookmarks: Ctrl+Shift+1..9 save, Ctrl+1..9 go, per world; rename/delete from IPL menu. Map Checks limits now persist (added settings keys).

## Sep 23 2026 - Map Workshop: script placements, engine load log, partial radar regen, Build 431.92

New methods/scm_placements.py: finds CREATE_OBJECT / PICKUP / PICKUP_WITH_AMMO / CAR_GENERATOR in main.scm (III / VC / SA). Viewport pins, click centres, opens SCM Workshop at the opcode (new goto_offset).

Engine Load Log: DAT / IDE / IPL / stream replay with filter and export. Radar right-click: regenerate only tiles touched by unsaved edits.

## Sep 23 2026 - Map Workshop: convert IPL game format, rebase area, Build 431.92

IPL right-click > Convert to Game Format: inst section in III / VC / SA layout; reports dropped sections, scale (to SA), LOD indices (from SA).

Rebase Area: shift + Z rotate selected IPLs about a pivot (undoable), optionally export converted copies to a folder.

## Sep 23 2026 - Map Workshop: Map Checks dialog, Build 431.92

New depends/map_checks.py. Tabs: LOD links (broken / non-LOD targets, clear broken undoable), IDE IDs (duplicates, multi-ID names, free ranges), missing DFF/TXD/COL, instance and model-ID limits (editable).

Save All warns about broken LOD links in IPLs being saved. Opened from IPL list right-click > Map Checks.

## Sep 23 2026 - Map Workshop: duplicate, rotate rings, multi-select, drop to ground, align, place, Build 431.92

Ctrl+D duplicates selection (clones appended to same IPL). Rotate rings on gizmo (Ctrl = 15 deg steps). Shift+click / Shift+drag box multi-select; gizmo moves and rotates all.

End drops selection onto collision below. Align to last selected, distribute evenly (viewport right-click). Delete key removes selection, re-pointing SA LOD indices.

Drag a model from Object Browser into viewport to place it; Add Instance now uses a real IPL at view centre. Fixed Ctrl+D clash with Open DFF.

## Sep 23 2026 - Map Workshop: move gizmo, editable IPL/IDE lines, IDE write-back, Build 431.92

Viewport gizmo: Ctrl+click object to drag it; click X/Y/Z arrow to drag along that axis; centre dot = free move. Esc cancels. Undoable, snap-to-centre honoured.

Object Editor: IPL and IDE lines now editable; Apply is undoable; Save writes this object's IPL and IDE line.

IDE write-back (objs/tobj): only changed fields rewritten in place, comments and spacing kept, backup first. Included in Ctrl+S and unsaved reminders.

Fixed dead set_gizmo_position call in _center_on_instance.

## Sep 23 2026 - Map Workshop: unsaved change tracking, Save All, save points, Build 431.92

Changed IPLs (instances, paths, zones, culls, occlusion, garages, enex, auzo) shown bold orange; changed instances orange in Instance List.

Ctrl+S / Save saves all changed IPLs to their original files; model save when no IPL changes. Removed duplicate Ctrl+S shortcuts.

Unsaved reminder on close, quit, tab close, world reload, unload. New confirm_close() hook in tab_system and imgfactory.

Save points: snapshots of unsaved edits (depends/map_changes.py), manual or timed via Settings > Save Points; restore is undoable.

## Sep 23 2026 - Map Workshop: dead code removed, Save IPL, radar tile fix, Build 431.91

Removed ~4,600 unreachable lines from map_workshop.py (125 methods/classes, old COL editor leftovers, unused imports).

New Save IPL: writes edits back to original text IPL, loose binary IPL, or SA binary stream inside IMG (backup first). Binary save refused if parked cars present.

Save Text as Binary IPL menu shown for SA only. Save As builder split into _build_ipl_text_lines.

Radar tile capture: pixel-exact square ortho crop; fixes stretched, repeating tiles on non-square or HiDPI viewports.

## Sep 23 2026 - Workshops: no corner handles or corner resize when docked, Build 431.91

_get_resize_corner returns None when docked: AI, Asset, COL, DP5, Map, Model, Model Viewer, Radar, TXD, Vehicle. Corner triangles now standalone only in AI, Asset, COL, TXD.

## Sep 23 2026 - gui_workshop: no corner handles when docked, Build 431.91

Corner overlay and corner resize now standalone only. Affects all GUIWorkshop tools: Breakable, Handling, Hex, IPL, Timecyc, Vehicle, Water.

## Sep 23 2026 - Hex Workshop app icon, right bar button, Build 431.91

New get_hex_workshop_icon: intro card, right bar icon mode, standalone window icon. Right bar Notepad placeholder replaced by Hex (opens docked Hex Workshop).

## Sep 23 2026 - Hex Workshop: resizable panes, splitter sizes saved, Build 431.91

Long labels no longer force pane minimum widths, so panes resize instead of snapping. Splitter sizes saved to ~/.config/imgfactory/hex_workshop_splitter.json.

## Sep 23 2026 - Hex Workshop: bug fixes, dead code removed, Build 431.91

Docked mode: main_window now reaches base class. Revert icon uses get_refresh_icon. Binary IPL reads header offsets. Single replace is one undo step.

RW tools disabled for non-RW files. Added import/paste section as first child. Tree click tints the section in hex view.

Removed unused aliases (HexViewWidget, StructureView, HexEditorDialog), _goto_offset, select_range, unused imports, dead diffcode flags.

## Sep 12 2026 - Fix real ID-shift engine gaps: anim scope + 2dfx write-back, Build 430.90

Two serious bugs caught by Keith's own complete worked example
(objs+tobj+anim+2dfx+IPL, +1000 shift). 1) anim was invisible to
every shift/collision function - new _ID_DECLARING_SECTIONS (broad,
collision detection) vs _MOVABLE_SECTIONS (objs/tobj/anim, the only
ones persistable) fixes every plan_*/apply_* function; a hier/cars/
peds/weap entry inside a shift range is now a refused conflict, not
silently ignored. New _format_anim_line - real verified 6-field
format. 2) 2dfx never actually got rewritten to disk during ANY
cascade - the in-memory update was always discarded at write time
since 2dfx uses raw-passthrough. New cascade_2dfx_sections (same
surgical substitution as IPL cascading) + apply_id_shift_and_write
centralizing apply+write+cascade, used by every apply_* function
and every dialog call site.

Verified against Keith's own EXACT worked example through the real
dialog call path - byte-for-byte match after a +1000 shift.

## Sep 12 2026 - IMG/COL reorder: include anim/hier/cars/peds/weap, Build 429.90

build_id_by_name only scanned objs/tobj, missing sections that
declare a real model_id+name with its own DFF (anim/hier/cars/peds/
weap). Now scans every section except 2dfx/txdp. Confirmed DFF
physical position has no effect on TXD assignment (name-based, via
IDE's own txd_name - module has no txd_name path at all). Verified
against real SFs.ide: BS_building_SFS maps to real ID 10744.

## Sep 12 2026 - IMG/COL physical reorder - final Master IDE plan step, Build 428.90

No new binary-writing code - checked directly that IMGFile.save_
img_file() (both Version 1 and 2) and COLFile.save_to_file()
already rebuild from whatever order self.entries/self.models holds
and read all data into memory before opening for write. plan_img_
reorder keeps TXD entries at their exact positions, only reorders
DFF by matched ID. plan_col_reorder reorders every model. New
IMGColReorderDialog (mandatory Preview before Apply, backup before
write). Assumptions made without fresh confirmation from Keith -
flagged plainly, open to correction.

## Sep 12 2026 - Master IDE: real drag-move UI, Build 427.90

New _MasterIDETable - Qt's own InternalMove handles press-hold-drag
UX; dropEvent redirects to plan_splice_move instead of a physical
row shuffle. New validate_contiguous_selection (pure logic) refuses
scattered/mixed-section selections outright. Verified: all 5
validator cases correct, full end-to-end drop simulation against
real sparse data matches expected final state exactly.

## Sep 12 2026 - ID engine: splice-move backend, Build 426.90

plan_splice_move: real drag-move op - moving a block displaces
whatever it sweeps through by its own size. Provably conflict-free
by construction. Reuses apply_id_shift, no new apply function.
Verified EXACT match against Keith's own real screenshot example
(12918-12927 -> 12910) - every entry lands precisely right.
Symmetric downward case and overlap-rejection also verified.

## Sep 12 2026 - Master IDE: source-file change marker, Build 423.90

New divider row inserted whenever Source IDE changes between
consecutive ID-sorted rows within a section - shows exactly where
one file ends and another begins, even if interleaved by ID.
Verified against real 3-file data: markers land at each file's
real first ID.

## Sep 12 2026 - Asset Workshop: fix ID sort bug, add text report exports, Build 422.90

Real bug: Cross-Reference ID column sorted as text (10000 before
1001). New _NumericSortItem for that column only. New "Export to
File..." on diff popups + "Export Full Report..." writing every
real IMG/COL/IDE mismatch to one text file. Also fixed a real
latent bug this surfaced: QFileDialog used in 3 places without a
module-level import - invisible to syntax-only checks, scanned the
whole file for the same pattern, confirmed the other 3 Q* names are
all correctly locally imported.

## Sep 12 2026 - Asset Workshop: fix wrong "always gta3.img" assumption, Build 421.90

Real correction from Keith's uploaded gta_sol.dat: SOL loads 14
separately-named archives via CDIMAGE, never a single gta3.img -
explained the near-total "Missing in COL" flood in the screenshot.
New collect_img_paths_from_dat; find_game_asset_files/check_assets
now handle a real list of IMG archives, not a guessed single path.
New img_paths field. Fixed 3 call sites that assumed a single real
path. Verified directive parsing against the real uploaded .dat -
all 14 IMG + 12 COLFILE directives found correctly.

## Sep 12 2026 - Asset Workshop: check the .dat's own COLFILE directive, Build 420.90

find_game_asset_files never checked dat.col_entries() (COLFILE
directive) - only standalone sibling files and embedded IMG
entries. GTA3/VC declare shared collision (generic.col) this way.
New collect_col_paths_from_dat mirrors the IPL/IDE versions; now
merges all three real COL sources.

## Sep 12 2026 - DAT Browser: autoload last-used game_root/profile, Build 419.90

Real bug: DAT Browser always opened empty despite the app already
knowing game_root. New _autoload_last_profile mirrors imgfactory.
py's own directory-tree autoload resolution order, calls the
already-existing load_from_game_root(). CAVEAT: no PyQt6/real
settings file in this sandbox - verified by code review only.

## Sep 12 2026 - New: TXD near-duplicate detection + size mismatch, Build 418.90

txd_dedup.py: texture-NAME-set comparison, no pixel decoding.
find_near_duplicate_txds flags pairs differing by <= max_diff names
(sharing >=1). cluster_near_duplicate_txds groups via transitive
closure. find_same_name_size_mismatches flags a name with >1 real
size across TXDs. Never touches reference counts (gtaiii.txd x40 is
unrelated). Verified against Keith's own real example - 3-way
cluster forms correctly via transitivity even when the two ends
don't directly pairwise-match.

## Sep 12 2026 - ID engine: 5 more use cases, Build 417.90

find_free_id_gaps, plan_compact_all_gaps (single holistic pass,
conflict-free by construction), plan_swap_ids (reuses apply_id_
shift), find_usages (includes 2dfx deliberately), collect_ipl_
paths_from_dat (mirrors the IDE version, auto-populates ID Shift's
IPL list). Verified against real+synthetic gap data.

## Sep 12 2026 - ID engine: batch prefix/suffix rename, Build 416.90

plan_prefix_suffix_rename/apply_prefix_suffix_rename: prefix/suffix
over a range or arbitrary selection. Checks external name collision
+ internal batch duplicates. Bug found+fixed: external check was
comparing against batch members' stale pre-rename names, a false
positive - now excludes batch members from that check. Verified:
clean, real external collision, false-positive fixed, genuine
internal duplicate.

## Sep 12 2026 - ID engine: insert-and-relocate a foreign file with name check, Build 415.90

plan_insert_relocation/apply_insert_relocation: relocate an already-
loaded file's entries (e.g. from a different game) onto a sequential
target range. Two independent checks: target ID not used elsewhere,
AND incoming model name doesn't already exist anywhere else - two
games' IDE files can reuse common names even once IDs don't clash.
Reuses apply_id_shift for the actual cascade. Verified: name
collision blocks correctly even with zero ID conflicts, id-range
collision caught independently, clean case applies correctly.

## Sep 12 2026 - ID engine: Add ID, Remove free ID, Delete ID, Build 414.90

plan_add_ids/apply_add_ids: reserve N free slots after an ID by
shifting everything above it up by N. plan_collapse_free_ids/apply_
collapse_free_ids: scan+shift only genuinely free slots, refuses on
first real assigned entry, caller can retry with just the free
count found. plan_delete_and_collapse/apply_delete_and_collapse:
explicit escalation, deletes assigned entries then collapses.

Bug found+fixed: apply_id_shift crashed on any file lacking a tobj
section - never hit before since every prior test file had both.
Verified: real-data Add ID, synthetic-gap safe collapse, blocked-
then-fallback, and full delete-and-collapse math.

## Sep 12 2026 - Master IDE: ignore an ID range, Build 413.90

New toolbar control - checkbox + From/To + Apply. Hides that range
from the table and every check, excludes it from status bar used/
free. Display/check-time only, never touches Save output. Verified:
ignoring 0-1932 drops 422/573 entries, boundary-inclusive.

## Sep 12 2026 - Asset Workshop: Add File Externally, Build 412.90

Cross-reference right-click: Add File Externally for Missing DFF/
COL rows. DFF adds via IMGFile.add_entry (own auto-save/backup).
COL merges into a real standalone file, refuses cleanly for COL
embedded in gta3.img. Added col_paths field (col_path is display
text only, was a real bug this feature would have hit). Docstring
simplified to one line.

## Sep 12 2026 - Asset Checker -> Asset Workshop: standalone dockable workshop, Build 411.91

Converted to AssetWorkshop(QWidget) in its own apps/components/
Asset_Workshop/ folder - same dual-mode pattern as Master IDE
Workshop (tab-embedded or standalone, taskbar registered). Buttons
+ summary now inside a real DockableToolbar. All call sites
updated; old asset_checker_dialog.py removed. CAVEAT: no PyQt6 in
this sandbox - verified by review only, same as Master IDE's.

## Sep 12 2026 - Asset Checker: pick up COL entries embedded in gta3.img, Build 410.90

check_assets now scans the IMG for real COL entries too (VC mostly,
SA exclusively store collision data this way, not a standalone
gta3.col). Reads raw bytes via IMGFile, parses via COLFile's own
_parse_col_data, merges with any standalone col_path. CAVEAT: no
real binary test fixture available - verified by code review only.

## Sep 12 2026 - Master IDE: standalone dockable workshop, Build 409.90

Converted from QDialog to MasterIDEWorkshop(QWidget) in its own
apps/components/Master_Ide/ folder - same dual-mode pattern as
every other workshop (tab-embedded or standalone window, taskbar
registered). Button row now inside a real DockableToolbar (own
copy, float/collapse/drag/dock).

New ignore_base_files option (checkbox, on by default): skips
default.ide/gta3.ide (matched by basename regardless of folder)
when loading from a .dat, so ID counting/reassignment starts from
the first real world (generic) IDE file. All call sites updated;
old master_ide_dialog.py removed.

## Sep 12 2026 - Master IDE: status bar with IDs used/free, Build 408.90

New status bar: "IDs used: N | Free: M (range min-max)" - real
distinct declared IDs within this app's default range for the
detected game. Updates on every reload. Verified: 573 used, 5427
free of VC's 0-5999.

## Sep 12 2026 - ID Shift dialog: editable Engine ID Ceiling, Build 407.90

New editable "Engine ID ceiling" field, defaults from this app's
own ID_RANGES (not asserted authoritative - real limits vary per
engine/patch). "To highest loaded ID" and "To engine ceiling" are
now separate buttons - loaded-max vs the editable engine limit.

## Sep 12 2026 - ID Shift dialog: To highest ID button, Build 406.90

Fills End ID with the real max declared ID currently loaded - "shift
everything from 2000 onward" is now one click instead of hunting
for the ceiling. Verified against real data.

## Sep 12 2026 - Master IDE: file-shaped table view, Build 405.90

Table mirrors the real .ide structure - section header row, its
entries, "end" row, blank spacer between sections - instead of a
repeated Section column. Header/end/blank rows unselectable. 4
columns now (ID/Model/TXD/Source IDE).

## Sep 12 2026 - Master IDE: multi-select Rename/Remove, Build 404.90

Right-click now works on the real full shift/ctrl-click selection,
not just the clicked row. Rename stays single-target; Remove
applies to every selected objs/tobj row, one confirmation, one
write per touched file. Verified: 3-row batch remove = 1 write,
count drops by exactly 3.

## Sep 12 2026 - Master IDE: Insert IDE File / Insert Text / Remove File, Build 403.90

Insert IDE File adds one more real .ide to the merge. Insert Text
pastes raw IDE text, appended to an existing loaded file (backed up
first) or saved as new - both real text on disk before merging.
Remove File unloads one file from the session (disk untouched).
Verified end-to-end: append/new-file merge correctly, remove drops
only that file's entries.

## Sep 12 2026 - Master IDE: ID Shift dialog (slider-equivalent UI), Build 402.90

id_shift_dialog.py: Start/End ID + offset, Preview shows moved
count or full conflict list, optional IPL cascade file list. Apply
writes touched IDE file(s) + cascades IPL, reports results. Wired
as a button in Master IDE. Verified end-to-end against real data.

## Sep 12 2026 - Master IDE: txdp false-collision fix + SOL file-range check, Build 401.90

txdp entries all get model_id=0 (parser placeholder) - was falsely
flooding ID collisions at id=0. Excluded alongside 2dfx (both carry
no real declared ID). New SOL file_range_violations check per
Keith's own real "ID Key (usage)" doc - each source file expected
to own its own ID block. Also fixed a real latent crash: _on_save
referenced total_flags without computing it. Verified: no false
positives on real VC/SA data, SOL violation fires correctly.

## Sep 12 2026 - Master IDE: fix 2dfx data corruption in Save/merge, Build 400.90

write_master_ide's generic fallback reconstructed 2dfx from parsed
fields, losing quoted corona names and trailing fields - real bug
report, corrupted data on every save. Fixed: non-editable sections
pooled as raw lines per file, written back combined+sorted
numerically, never reconstructed. Dialog: 2dfx no longer shown as
rows or counted in the header total. Verified against real data:
126 in, 126 out, byte-identical.

## Sep 12 2026 - Master IDE: ID block reassignment + 2dfx/IPL cascading, Build 399.90

plan_id_shift (dry-run, conflict detection, all-or-nothing) +
apply_id_shift (objs/tobj + 2dfx cascade in memory) + cascade_ipl_
files (backs up, substitutes only the leading ID field on inst/cars
lines, everything else byte-untouched). Tested: conflict rejection,
2dfx cascade, IPL substitution byte-exact, backups for both.

## Sep 12 2026 - Master IDE UI: wire rename/remove/add entry, Build 398.90

Right-click Rename/Remove on rows (objs/tobj only). Add Entry
button opens a form. Each op calls master_ide_edit then write_
source_file, reloads merged view+checks on success.

## Sep 12 2026 - Master IDE: safe single-entry rename/add/remove, Build 397.90

rename_entry/add_entry/remove_entry (objs/tobj only) + write_
source_file (backs up, writes back ONE real source file). Every
other section copied through from original raw text verbatim -
generic formatter is lossy for anything but objs/tobj. add_entry
requires real required fields, caught by round-trip test that an
incomplete entry silently fails to re-parse.

## Sep 12 2026 - Backup system: real backup-before-write, tested in isolation, Build 396.90

file_backup.py: backup_file/backup_files/list_backups/restore_
backup. Timestamped .bak in .imgfactory_backups/, size-verified.
Tested standalone before any write path uses it - Master IDE plan
step 3, required before the ID slider/cascading step.

## Sep 12 2026 - Master IDE: 3 new checks, Build 395.90

name_collisions: same model name under different IDs across files
(load-order risk). redefinitions: same ID+name, different txd/
section/data. out_of_range: ID outside the game's real ID range.
Dialog: short warning + Details popup per check, all flagged rows
highlighted, save prompt lists every category.

## Sep 12 2026 - Master IDE: exclude 2dfx/ifx stubs from collision detection, Build 394.90

Same root cause as the Asset Checker fix - 2dfx entries share their
base object's real ID by design, not a genuine collision. Still
grouped under their own 2dfx section in the merged output.

## Sep 12 2026 - Asset Checker: exclude 2dfx/ifx stub entries, Build 393.90

2dfx entries carry a synthetic "2dfx_<id>" name sharing the real
object's ID - falsely counted as a separate missing model. Real
model already covered by objs/tobj. Only relevant again once real
ID reassignment/cascading exists (Master IDE future step).

## Sep 12 2026 - Asset Checker: fix window-stretching file list, Build 392.90

Checked-files label was one giant comma string for whole-game
checks, stretching window off-screen. Now a short summary + "Show
list" button + auto 5s-close popup, one file per line.

## Sep 12 2026 - Asset Checker: project Continue/Browse prompt, Build 391.90

open_asset_checker checks the current project's real game_root,
detects the game, finds its .dat, offers "Continue to load project
path 'X, gta_vc.dat'" or "Browse..." for a different .dat.

## Sep 12 2026 - Asset Checker: whole-game check from a .dat, Build 390.89

check_assets/ide_path takes a list now, merges multiple real IDE
files. find_game_asset_files resolves gta3.img+COL+all IDE from a
game's .dat, falls back to GTA3-style parsing for unknown .dat
names (other modding projects). Intro tile, DAT Browser/Dir Tree
.dat right-click ask for the game .dat, not one file.

## Sep 12 2026 - Asset Checker tile on Intro page, Build 389.88

New tile right of Vehicle Workshop in Asset Editors group. Prompts
for an IMG/COL/IDE file when opened with no context.

## Sep 12 2026 - Master IDE: load from .dat, wired into UI

Load all IDE files a game's .dat loads (default.dat+main, GTA3/VC/
SA/SOL) and merge. Added Master IDE action to DAT Browser and Dir
Tree right-click (.dat, .ide), and a button in Asset Checker.

## Sep 5 2026 - Model Workshop: viewport light-direction crash

**apps/components/Model_Editor/model_workshop.py:**
- Fixed real crash: paintGL -> _setup_lighting -> IndexError: tuple index
  out of range on glLightfv(...ld[3]) in apps/methods/dff_viewport.py
  (shared). Root cause: the viewport light-setup dialog
  (_open_light_setup_dialog's _apply_live/_cancel, plus
  _load_viewport_light_settings and its own default fallback) built
  self._vp_light_dir as a 3-element (x,y,z) tuple and assigned it
  straight to vp._light_dir, bypassing dff_viewport's own
  set_light_dir(x,y,z) which appends the required w=0.0 -
  _setup_lighting always expects a 4-tuple. Map_Editor's own separate
  copy of the same dialog already built a 4-tuple correctly, so this
  was Model_Editor-only. All 4 sites now build/default to a 4-tuple.
- Second crash this surfaced: _compute_face_shade's own CPU-side
  Lambertian shading unpacked `lx, ly, lz = light`, which breaks once
  light is a genuine 4-tuple - changed to `light[0], light[1], light[2]`.
  Map_Editor's separate copy of this same helper had the identical
  latent bug (already receiving 4-tuples there) - fixed there too.

## July 2026 - Model/COL/TXD Workshop: native QToolBar ribbon rebuild

**apps/components/Model_Editor/model_workshop.py:**
- Replaced the old DockableToolbar-based panels (_create_transform_icon_panel,
  _create_transform_text_panel, _create_preview_controls, plus their
  reflow/grid helpers) with a native QMainWindow + QToolBar system -
  Selection, Snap Targets, Edit Geometry, Navigation, Render ribbons.
  RibbonManagerDialog added: two-pane dialog to reassign actions between
  toolbars, create/delete toolbars, save/load named presets, drag to
  reorder. Icon size slider added directly in the dialog (was only
  reachable via toolbar right-click before).
- Removed ~1,240 lines of now-dead code left over from the rebuild -
  every removed action already had a live equivalent in the new ribbons,
  confirmed via zero call sites before deletion.
- Added the 3ds Max style 4-Pane View (Top/Front/Side/Perspective quad
  viewport) - QStackedWidget central widget, per-pane view reassignment
  via right-click, splitter-resizable, selection state shared live across
  all panes and the main view, flip/rotate/render-style actions applied
  to every visible pane instead of just whichever one is hidden.
  DFFViewport (dff_viewport.py) gained set_view_lock() for ortho
  projection + locked rotation on Top/Front/Side panes.
- Icon-scale persistence bug fixed (slider wrote to model_workshop.json
  but nothing read it back on next launch - was always resetting to 20px).
- Ribbon layout save/restore made version-aware: _RIBBON_LAYOUT_VERSION
  class constant passed into QMainWindow.saveState()/restoreState() so a
  stale save from an older ribbon structure is cleanly rejected instead
  of Qt silently failing to restore anything. restoreState()'s return
  value is now checked/logged. All 5 ribbons force-shown after every
  restore attempt regardless of outcome - there's no user-facing way to
  have intentionally hidden one, so any hidden result is corrected.
- Fixed the whole-app-close bug generically (see imgfactory.py below) -
  ribbon layouts previously never saved unless each workshop tab was
  closed individually rather than the whole app.
- Chased a black-window/QOpenGLWidget context-creation failure through
  several rounds of code rollback before journalctl confirmed it was a
  GPU/PCIe hardware fault (BadTLP bus errors + NVIDIA GSP firmware load
  failure) unrelated to any of the above - resolved by a reboot on the
  affected machine, no code change needed.

**apps/components/Col_Editor/col_workshop.py:**
- Same DockableToolbar -> QToolBar rebuild: Transform, Navigation, Render
  ribbons + RibbonManagerDialog (adapted). Removed 9 dead methods from
  the old panel system.
- Bottom info panel (COL name field, format combo, switch/convert/
  compress/uncompress/import/export, shadow mesh view/create/remove) had
  the same dual wide-row/narrow-row duplication TXD Workshop had -
  replaced with three more ribbons: Name, Format, Shadow Mesh.
  _update_transform_text_panel_visibility (the old width-based row
  toggle) simplified to a no-op now that QToolBar compacts natively.
- Mid-cleanup mistake: a dead-code deletion pass accidentally removed
  the live Surface Data tab (_create_surface_tab + 9 helper methods) that
  happened to sit between two genuinely-dead ribbon functions - caught
  from the resulting crash, restored verbatim from the pre-rebuild
  commit, and every subsequent deletion in this file was diffed against
  a snapshot before committing.
- Same icon-scale persistence fix, same versioned save/restore + force-
  visible safety net as Model Workshop (_RIBBON_LAYOUT_VERSION 1 -> 2
  when Name/Format/Shadow Mesh were added).
- Dedicated quad_view_icon added to imgfactory_svg_icons.py (was
  reusing fit_grid_icon, which means "zoom to fit" not "split view").

**apps/components/Txd_Editor/txd_workshop.py:**
- Same rebuild: Transform, Navigation, Effects ribbons + RibbonManagerDialog.
  The old icon-vs-text dual-mode toggle (two separate panels, switched by
  visibility) replaced by QToolBar's native setToolButtonStyle() - one
  ribbon now handles icon-only/text-only/both instead of maintaining two.
  Default display mode changed to icons-only per request.
- Found and fixed several real bugs the old dual-mode system had, all
  dormant until icons-mode became the default and started exercising
  them: _set_status() called in 3 places but never defined anywhere in
  this file; self.export_btn/import_btn only ever built in text/both
  mode (icons mode would crash the instant a texture was selected);
  _create_merged_icons_line referencing undefined 'info_layout' and
  'texture' variables and a typo'd create_manage_icon (missing
  underscore); _apply_button_mode_to_button calling setFixedSize() on
  QActions from the new ribbon.
- Bottom info panel (name/alpha fields, format/bitdepth/resize/compress,
  mipmap/bumpmap controls) converted to three ribbons: Name, Format,
  Mipmaps - fixing truncated/overlapping button text in icons mode (the
  old row kept full text labels squeezed next to icons instead of being
  true icon-only) and an alpha-name field that wouldn't show (QToolBar.
  addWidget() wraps widgets in a QWidgetAction - toggling the inner
  widget's visibility directly doesn't reliably relayout the toolbar,
  needed to toggle the wrapping action too).
- Same versioned save/restore + force-visible safety net
  (_RIBBON_LAYOUT_VERSION 1 -> 3 across the Name/Format split).
- #vers tags added to 67 previously-untagged methods, full ##Methods
  list rebuilt, header filename typo fixed (was missing apps/ prefix
  and had a stray space).

**apps/components/Img_Factory/imgfactory.py:**
- closeEvent only ever saved the main app's own settings - it never told
  any open workshop tab (Model/COL/TXD Workshop etc) to save its own
  ribbon state first. window_closed only got emitted via close_tab()
  (closing one tab), never on a full application shutdown, which is the
  normal way most people exit. Now iterates open tabs on close and emits
  window_closed for each ToolMenuMixin child before quitting.
- ProjectManager() was called with zero arguments in 4 places but
  requires main_window - every call threw TypeError, silently caught,
  leaving self.project_manager permanently None. Projects.json profiles
  were never actually broken, they just never loaded into a live
  instance. Fixed all 4 call sites; added last_project_name/
  last_game_root to IMGFactorySettings (IMG Factory's own settings, not
  the shared app_settings_system.py) so the last active project
  auto-restores at startup.

**apps/methods/dragdrop_functions.py:**
- setup_drag_drop_widget's None-widget guard only wrapped the
  setAcceptDrops call, not the attribute-set right after - crashed when
  called with a None widget. setup_main_window_drag_drop separately had
  a hasattr()-is-true-even-when-value-is-None bug on gui_layout.table.
  Both fixed.

**apps/gui/gui_layout_custom.py:**
- _update_status_indicators was called in _initialize_features but never
  defined anywhere in the class - silently caught every startup, logged
  as a harmless-looking "Feature init error". Added it, wired to the
  existing update_img_status()/set_ready_status() API.



**apps/components/Model_Editor/model_workshop.py:**
- Flip Horizontal/Flip Vertical buttons already had short, correct
  labels but their tooltips still said "Flip col vertically/
  horizontally" - changed to "Flip model..."
- Analyze/Copy/Paste buttons carried over from COL Workshop verbatim
  ("Analyze collision data", "Copy/Paste col to/from clipboard") -
    is keeping these three in Model Workshop as-is, just renamed:
  Analyse Model, Copy Model, Paste Model (labels + tooltips)
- Confirmed Rotate Left/Right wording is fine, no change needed there


## June 2026 - Crash: Render Settings dialog used COL3DViewport API on DFFViewport

**apps/methods/dff_viewport.py, apps/components/Model_Editor/model_workshop.py:**
- AttributeError: 'DFFViewport' object has no attribute '_bg_color' -
  app aborted (core dumped) - reported with full traceback from
  _open_render_settings_dialog
- _render_style/_bg_color belong to the unrelated COL3DViewport class;
  DFFViewport (Model Workshop's actual preview_widget) uses _mode
  ('wireframe'/'solid'/'textured') and had no background override at
  all - set_background_color was a deliberate no-op, background was
  theme-only
- Added a real _bg_color_override + _get_bg_color() resolver to
  DFFViewport (override takes priority over theme), wired both GL
  clear calls to it. Implemented set_background_color() for real;
  set_checkerboard_background() now clears the override back to theme
- Rewrote _open_render_settings_dialog to use _mode/set_render_mode
  and the new bg override - dropped Semi-transparent (not supported)
  and the unconnected Scene dropdown, added "Use Theme" reset button
- Fixed 5 other call sites making the same pw.set_render_style()/
  pw._render_style mistake on a DFFViewport instance
  (_cycle_view_render_style, texture panel preview row, render-mode
  right-click menu, 2 texture-load paths) - latent no-ops/crashes
  depending on whether _render_style happened to already exist as a
  stray instance attribute. Texture panel's Semi button now maps to
  Solid (closest equivalent, .per)


## June 2026 - Build 387.83 - IMG tabs missing taskbar button and collapsed splitter

**apps/components/Img_Factory/imgfactory.py, apps/methods/tab_system.py, apps/app_info.py:**
- Opening an IMG file logged "Switched to tab" but gave no taskbar
  button to switch back to it later, and the tab area could still be
  squeezed by the left panel
- Root cause: _sync_img_taskbar_buttons() deliberately skips tabs whose
  file_object is still None - correct, since create_tab() is called
  before the IMGLoadThread finishes - but nothing called it again once
  loading completed and file_object got set, so the button never
  appeared
- Added a call to _sync_img_taskbar_buttons() + _ensure_tab_area_visible()
  at the end of _on_img_loaded(), after file_object is set
- create_tab() also still had the old _dirtree_state==2 splitter-resize
  branch (50/50 split, one specific state only) instead of the shared
  _ensure_tab_area_visible() helper - replaced it, fixing the same
  collapsed-splitter issue for COL tabs too
- App_build_num 386 -> 387, App_imgfactory_version 82 -> 83


## June 2026 - Stale build date on welcome screen

**apps/app_info.py:**
- App_build still said "May 19 2026" despite App_build_num/
  App_imgfactory_version being bumped to 386.82 last entry - welcome
  screen header showed "Img Factory 1.6 - Build May 19 2026", caught
  by  . Updated to June 28 2026.


## June 2026 - Build 386.82 - Vehicle Workshop moved to Asset Editors

**apps/components/Img_Factory/welcome_screen.py:**
- Vehicle Workshop tile moved from "Editors & Tools" into "Asset Editors"
  on the Intro/Quick Start page, alongside Timecyc Workshop

**apps/app_info.py:**
- App_build_num 385 -> 386, App_imgfactory_version 80 -> 82 to mirror
  imgfactory.py's actual header version

File header versions bumped (overdue from earlier this session):
imgfactory.py 81->82, welcome_screen.py 18->19, gui_layout_custom.py
15->16, scm_workshop.py 1->2, hex_workshop.py 2->3, txd_workshop.py
14->15, col_workshop.py 79->80, model_workshop.py 119->120.


## June 2026 - Intro page missing 7 existing editors/workshops

**apps/components/Img_Factory/welcome_screen.py, apps/gui/gui_layout_custom.py,
apps/components/Img_Factory/imgfactory.py, apps/components/Scm_Workshop/scm_workshop.py,
apps/components/Hex_Editor/hex_workshop.py:**
- IDE Editor, IPL Editor, Handling Editor, Breakable Editor, Vehicle
  Workshop, SCM Workshop and Hex Workshop all existed and worked but had
  no tile on the Intro/Quick Start page - AI Workshop intentionally left
  out, needs more work first
- Added "Editors & Tools" section to Quick Start with 7 new tiles and
  signals, wired through _connect_workshops same as existing tiles
- IDE/IPL/Handling/Breakable: connected to their existing docked open
  methods, no further changes needed
- Vehicle Workshop: open_vehi_editor was a dead "coming soon" stub even
  though VehicleWorkshop's real module worked standalone - added
  open_vehicle_workshop_docked via the generic _open_workshop_tab
  helper, redirected the stub to call it
- SCM Workshop: had a working docked embed path already, just missing
  _ensure_tab_area_visible() - added it, added open_scm_workshop_docked
  wrapper on main window
- Hex Workshop: had no docked path at all (standalone QApplication only)
  - added one matching SCM's embed pattern, added open_hex_workshop_docked
  wrapper


## June 2026 - Intro toggle collapsing instead of opening after workshop tab opens

**apps/components/Img_Factory/imgfactory.py, apps/gui/gui_layout_custom.py:**
- _ensure_tab_area_visible's >5%/<30% threshold logic could leave the
  left panel at a non-zero width without resetting isVisible() or
  currentIndex(), so the next click on Intro read it as already showing
  and collapsed it instead of opening it - regression from the previous
  session's 100%-width fix landing as an 80/20 split in practice
- Simplified _ensure_tab_area_visible to unconditionally fully collapse
  the left panel (hide + 0 width) whenever a workshop tab opens, no
  threshold branching
- _show_intro_panel's toggle check used a fixed 20px width threshold
  (not a percentage) to decide "is intro currently showing" - changed
  to percentage-based so a partial-width leftover state can't be
  misread as intro being open
- Confirmed fixed by  


## June 2026 - Workshop tabs squeezed half-width by left panel

**apps/components/Img_Factory/imgfactory.py:**
- _ensure_tab_area_visible only shrank left_stack (Intro/Dir Tree/DAT) to
  20%, so a freshly opened workshop tab still got squeezed into the
  remaining 80% of a narrower total width - screenshot showed Timecyc
  Workshop sharing the window with Quick Start at roughly half width
- Now fully collapses left_stack (hide + splitter to 0) and gives the
  tab area 100% width, clearing intro/dirtree/dat active state in the
  tool taskbar to match - same as manually toggling Intro off


## June 2026 - Docked workshop tabs opening with collapsed splitter

**apps/components/Txd_Editor/txd_workshop.py, apps/components/Col_Editor/col_workshop.py,
apps/components/Model_Editor/model_workshop.py, apps/components/Img_Factory/imgfactory.py:**
- Reverted the raise_()/activateWindow() standalone-window changes from
  the previous session - wrong fix for this bug, these workshops are
  docked tabs, not standalone windows
-  cause: TXD, COL, Model Workshop and Model Viewer embedded-tab opens
  called setCurrentIndex() but never _ensure_tab_area_visible(), so
  content_splitter kept the tab area at ~0% width - tab was selected but
  invisible until the splitter handle was dragged open by hand
- Water, DP5, AI, IDE and Radar Workshop already called this after
  setCurrentIndex() - added the same call to the four missing spots


## June 2026 - Model Workshop: Extrude selected faces (DFF v119)

**apps/components/Model_Editor/model_workshop.py:**
- Added _extrude_selected_faces (viewport) - duplicates every vertex used by
  the selected faces (position, normal, colour, all UV layers carried over),
  repoints the selected triangles to the duplicates (becomes the cap), builds
  side-wall triangles along the boundary edges of the selected island (edges
  used by exactly one selected face - interior shared edges between two
  selected faces get no wall), then offsets the cap along the averaged face
  normal by the given distance. Mutates the real DFF Geometry directly so it
  persists on save, not just the viewport's display copy.
- Added _extrude_dialog (workshop) - prompts for distance via QInputDialog,
  validates Face/Polygon select mode and a non-empty selection first
- Added Extrude toolbar button next to Create Primitive
- Selection is updated to the new cap faces after extrude, so a following
  gizmo drag continues to move the extruded result (uses the scoped-gizmo
  work from v72)
- Known gap (pre-existing, not introduced here): DFF editing has no undo -
  delete/duplicate/transform/extrude are all currently irreversible without
  reloading the file. Undo only exists for COL model editing
  (_push_undo/_undo_last_action), keyed to current_col_file.models, which
  does not apply to DFF geometries.



## June 2026 - Model Workshop: sub-object selection (vertex/edge/poly) + scoped gizmo

**apps/components/Model_Editor/model_workshop.py:**
- Added _selected_verts, _selected_edges sets alongside existing _selected_faces;
  _select_mode now actually drives picking (previously set but unused)
- Added _pick_vertex, _pick_edge (same screen-projection pattern as _pick_face)
- Added _apply_selection_click: shared click/ctrl-toggle/shift-add logic for
  vertex, edge, and face selection
- Added _pick_poly_group: real connected-face flood fill that stops at material
  boundaries (3ds Max Element/Polygon-style select) - builds face adjacency from
  shared edges on demand, no caching (meshes mutate often enough that a stale
  cache risks wrong results silently)
- V/E/F/P select buttons now in a real QButtonGroup (previously independently
  checkable, so multiple could show checked at once); Face mode default
- Switching select mode clears the other modes' selections to avoid stale
  hidden state
- Added _selected_vertex_indices: resolves the active selection in any mode
  down to concrete vertex indices (edge/face/poly expand to constituent verts)
- Gizmo translate/rotate now move/rotate only the active selection's vertices
  when one exists, falling back to whole-model when selection is empty -
  preserves existing COL box/sphere/bounds editing behaviour untouched
- Drag-select extended to vertex/edge modes (simple additive); face/poly
  drag-select paint-mode behaviour unchanged



## June 2026 - Removed stale unix_launcher.sh

- Removed apps/support/unix_launcher.sh - referenced old 1.5-era root layout
  (root imgfactory.py, components/, gui/) that no longer matches current
  apps/components/, apps/gui/ structure
- No other files referenced it
- Use launch.py instead



## June 2026 - Startup dependency check + unified launcher

**apps/core/dependency_check.py (new, v1):**
- Checks PyQt6, Pillow, numpy, send2trash importable before app starts
- On WSL, checks DISPLAY is set and /tmp/.X11-unix socket exists
- Prevents silent freeze on launch when WSLg/X server is not running
- Called from launch.py before importing imgfactory

**launch.py (new, v1) - replaces six separate launchers:**
- Single entry point: menu (no args) or direct launch (python3 launch.py 1-6)
- Replaces launch_imgfactory.py, launch_col_workshop.py, launch_txd_workshop.py,
  launch_model_workshop.py, launch_dp5_workshop.py, launch_ai_workshop.py (all removed)
- Fixed bug in old launch_dp5_workshop.py: called col_workshop.main() instead of
  dp5_workshop.main()
- WSL/Wayland display config and standalone QApplication fallback unchanged from
  old launchers, consolidated into one file

**requirements.txt:**
- Added Pillow, numpy - both were real (non-optional) dependencies, missing from
  the file despite being imported directly in Model/COL/TXD workshops and
  indexed_color_import.py

**README.md:**
- Fixed Requirements section: numpy was missing entirely, Pillow was incorrectly
  marked optional
- Added Linux/WSL system library note pointing to setup_imgfactory.sh
- Updated Quick start section for launch.py

**setup_imgfactory.sh / tools/dev_setup.py / apps/support/unix_launcher.sh:**
- Updated all references from launch_imgfactory.py to launch.py



**smart_file_router.py v2:**
- Added nodes.dat, nodes0-8.dat, paths.ipl, paths2-5.ipl, tracks.dat, tracks2.dat routes to Path Workshop
- All path file types now open directly in Path Workshop from dat_browser and directory_tree_browser

**path_workshop.py v21:**
- Removed emoji tab labels (Nodes/Train/Flight/Static) - rule 18
- Removed all non-ASCII characters (em dash, middle dot, box drawing chars)

**Paths-Workshop repo (paths_workshop.py v3):**
- Added _Waypoint, _TextPathParser, _IplPathParser, _WaypointTab classes
- _make_text_tab now uses _WaypointTab directly - train/flight/spath tabs functional
- Removed non-ASCII characters

**water_workshop.py v13 (docked) / v14 (standalone):**
- Fixed render error: removed Y-flip from _rebuild_cache (img_y = row, not gw-1-row)
- Fixed _cell_at: cy = ay//ts, not gw-1-(ay//ts)
- Fixed preview/hover/selection overlay coords: removed gw-1-cy Y-flip
- Both repos updated (Img-Factory-1.6 v13, Water-workshop v14)


- Added waterpro.dat and water.dat routing to Water Workshop
- _launch_water_workshop: reuses existing open window or opens new one

**waterpro.dat format confirmed (SOL - State of Liberty):**
- Header: uint32 version (=4 for SOL)
- [4:964] water_levels_count (byte) + 48 floats WaterLevelData + 768 bytes WaterUnk
- [964:964+gw*gw] phys_grid: gw*gw bytes (gw=384 for SOL)
- [964+gw*gw:] vis_grid: (2*gw)*(2*gw) bytes = 768*768 = 589824 bytes
- Parser was correct, file was simply not routed to Water Workshop


- Added anim, hier section parsers (model/txd/anim fields)
- Added txdp section parser (txd/parent relationship)
- Added 2dfx section parser (effect id/type/raw)
- Added hand section parser (model name/raw)
- Section header detection now recognises txdp, 2dfx, hand

**cc.py -> cc.sh (Img-Factory-1.6, Model-Workshop, Col-Workshop, Txd-Workshop):**
- Renamed from .py to .sh (was a shell script with wrong extension)
- Removed emoji from content (rule 18)

## May 2026 - DFFViewport refactor + texture/UV fixes

**DFFViewport moved to shared module (`apps/methods/dff_viewport.py` v1):**
- Single authoritative OpenGL viewport used by all three tools when docked
- Standalone fallback: each tool has its own `methods/dff_viewport.py`
- Vehicle Workshop uses `VehicleViewport(DFFViewport)` subclass with animation/door methods
- Model Workshop DFF preview switched from software `COL3DViewport` to `DFFViewport` (OpenGL)
- Model Viewer inline `DFFViewport` class removed, now imports from shared module

**Texture wrap/filter mode (`dff_parser.py` v5, `txd_parser.py`, `dff_classes.py`):**
- `Material` class gains `wrap_u`, `wrap_v`, `filter_mode` fields
- DFF `_parse_material`: texture struct chunk now parsed for RW filter/wrap flags
- TXD `_parse_native_texture`: filter/wrap bytes no longer skipped, included in texture dict
- `DFFViewport._rw_wrap_to_gl()`: converts RW addressing (WRAP/CLAMP/MIRROR) to GL constants
- `_upload_textures` v2: applies per-texture GL wrap params on upload
- Fix: struct advance bug - `tp` always advances past struct body before reading name string
  (previous code conditionally advanced, causing texture name corruption on all DFFs)
- Applied to all three `dff_parser.py` copies (methods/, Model_Editor/depends/, Col_Editor/depends/)

**Texture scanning - shared TXDs per game version (`model_viewer.py`):**
- GTA3/VC: loads `models/generic.txd`, `models/particle.txd`, `models/Generic/wheels.DFF`
- SA: loads `models/generic/vehicle.txd`, `models/generic/wheels.txd`, `models/generic/wheels.DFF`
- Game version read from `ide_db._game` set by DAT Browser on load
- IDE DB TXD lookup: step 1a uses exact `txd_name` from parsed IDE before prefix heuristics
- Texture suffix stripping: `buildrt4_fehihwm` -> `buildrt4` via `_strip_tex_suffix()` regex
- Alias map: TXD base name matched to suffixed DFF material name

**UV V-flip (`model_workshop.py` `COL3DViewport` software renderer):**
- Software renderer UV: `sy = (1.0-v)*th` - RW V=0 is bottom, QImage V=0 is top
- Fixes upside-down textures on billboards and buildings in Model Workshop

**Vehicle right-click routing (`right_click_actions.py` v6, `dat_browser.py`):**
- `mw.vehicle_names` now populated from IDE DB `cars` section when DAT Browser loads
- Previously only populated when handling.cfg opened manually in Vehicle Workshop
- DFF right-click: if stem in `vehicle_names` -> "Open in Vehicle Workshop" instead of Model Viewer
- `_open_dff_in_vehicle_workshop()` v1: extracts DFF to temp, routes via gui_layout

**Parser standalone fallback (`depends/` copies):**
- `Vehicle_Workshop/depends/`: added `dff_parser.py`, `txd_parser.py`, `dff_classes.py`
- `Model_Editor/depends/`: added `txd_parser.py`, synced `dff_classes.py`
- Both workshop files import from `apps.methods` first, fall back to `depends/` standalone

**Bug fixes:**
- `gui_layout.py`: `_edit_veh_file` missing - replaced with `_open_vehicle_workshop()` v1
- `vehicle_workshop.py`: caches `mw.vehicle_names` after handling.cfg loads
- AI Workshop standalone: created `depends/` with `session_manager`, `file_attachments`, `ssh_file_access`

## TODO — Theme-aware icons for all workshop tools

Window/taskbar icons for all tools (Model Viewer, Radar Workshop, TXD Workshop,
COL Workshop, Model Workshop, DP5 Workshop) should use `bg_panel` from the active
theme so the icon colour updates when the user switches themes.

Model Viewer already implements this pattern (`mesh_icon` colour = `bg_panel` from
`app_settings.get_theme_colors()`, refreshed in `_refresh_icons()`). The same
pattern should be applied to all other tools on next touch.

## May 2026 — Model Workshop bleed-through CONFIRMED FIXED

The bleed-through in Model Workshop when docked inside IMG Factory is now
confirmed fixed. Took multiple sessions to track down. Full root cause
documented in v58 entry below. Tested across theme switches - no bleed.

## May 2026 — DFF frame names, vehicle structure analysis

**DFF frame name plugin fixed (`dff_parser.py` v5):**
- Extension 0x0253F2FE was treated as HAnim PLG header (skip). In VC vehicle
  DFFs, this extension IS the frame name string directly.
- Frame names now read correctly: chassis_hi, door_lf_hi_ok, bonnet_hi_ok,
  wheel_rf, wing_rf_hi_dam etc. Essential for vehicle part identification.
- All 46 frames of admiral.dff now named correctly.

**Vehicle editor planned (`TODO.md` v7):**
- 107 VC vehicles parse and frame-name correctly.
- Plan: render all atomics composited, handling.cfg editor, ped editor.
- Radar Workshop as base for handling editor layout.

## May 2026 — DFF parser: RW 3.3 has_pos fix (vehicles/peds)

**DFF parser: vehicles and peds now render (`dff_parser.py` v4):**
- `_parse_geometry`: in RW 3.3 (GTA VC, cv=0x0c02ffff) the morph target
  `has_pos` flag is stored as 0 even when vertices ARE present. All vehicle
  and ped DFFs were returning 0 vertices because the `if has_pos` check
  skipped the vertex data.
- Fix: when `has_pos=0` but `vert_count>0` and remaining struct bytes can
  hold `vert_count*12` bytes, force `has_pos=1` and read vertices.
- Confirmed: train.dff geom[0] now 2163v/1480t (was 0v), geom[1] 254v/146t.

**Texture thumbnail crash fixed (`model_workshop.py` v115):**
- `_populate_tex_thumbnails`: called `self._get_ui_color()` which only exists
  on `COL3DViewport`, not `ModelWorkshop`. Replaced with `QColor(40,40,40)`.

## May 2026 — DFF parser: RW 3.3 older format support

**DFF parser handles older VC/GTA3 format (`dff_parser.py` v3):**
- `_parse_geometry`: older VC DFFs (vehicles, peds) encode geometry flags in
  the struct chunk TYPE (e.g. 0x00010074) rather than using type=0x00000001.
  Parser was returning None for these, giving 0 vertices despite having triangles.
- `_parse_geometry_v33 #vers 1`: new method handles the older format:
  - Struct chunk body contains: numMorphTargets(4) + bsphere(16) + optional UVs
  - Vertex data lives AFTER the struct chunk in raw geometry chunk body
  - Triangle indices come from BinMesh extension (0x050e) not the struct
  - Builds triangles from BinMesh index list (triangle list or strip)
- `_parse_extension_v33 #vers 1`: parses BinMesh plugin for older geometry.
- Confirmed: TRAM.dff (standard) unaffected, train_dl.dff (older) now parses
  correctly (126v 96t vs previous 0v 96t).

## May 2026 — Texture thumbnails in list, TXD parser DXT fix

**Texture list now shows thumbnails (`model_workshop.py` v114):**
- `_populate_texture_list #vers 2`: was reading `pixel_data`/`compressed_data`
  (wrong keys). Now reads `rgba_data` from the parser dict.
- Column 0 is now a 48×48 thumbnail; col 1=Name, col 2=Size, col 3=Format.
- Row height set to 52px. Name tooltip shows #N, dimensions, format, mips.

**TXD parser DXT detection fixed (`txd_parser.py` v5):**
- `_parse_native_texture`: DXT size check now runs FIRST before raster_format
  interpretation. VC stores DXT data but marks raster_format as ARGB1555 —
  mip_size matching dxt1/dxt5 block size is the reliable discriminator.
- PAL8 (256-colour palette) support added.
- Debug output disabled (was left on for diagnosis).

## May 2026 — Model Workshop DFF toolbar buttons implemented

**DFF toolbar buttons implemented (`model_workshop.py` v112):**
- `_enable_dff_toolbar #vers 3`: buttons no longer hidden in DFF mode.
  `create_surface_btn` is COL-only (hidden). All others now active in both modes.
- `_wire_dff_buttons #vers 1` / `_wire_col_buttons #vers 1`: disconnect/reconnect
  shared buttons to mode-appropriate handlers on mode switch.
- `_dff_flip_y #vers 1`: negate Y coord on all geometry vertices.
- `_dff_flip_x #vers 1`: negate X coord on all geometry vertices.
- `_dff_rotate_cw #vers 1`: rotate 90° CW around Z axis (x,y)→(y,-x).
- `_dff_rotate_ccw #vers 1`: rotate 90° CCW around Z axis (x,y)→(-y,x).
- `_dff_analyze #vers 1`: dialog showing geometries, frames, atomics, verts, tris, mats per geometry.
- `_dff_copy_geometry #vers 1`: deepcopy selected geometry to `_dff_clipboard_geom`.
- `_dff_paste_geometry #vers 1`: append clipboard geometry to model, refresh list.
- `_dff_delete_geometry #vers 1`: confirm then delete selected geometry.
- `_dff_duplicate_geometry #vers 1`: deepcopy selected geometry, insert after it.

## May 2026 — Model Workshop bleed CONFIRMED FIXED

Bleed-through when docked in IMG Factory confirmed resolved after multiple
sessions. All three root causes fixed (see v58 entry). Tested across themes.

## May 2026 — Model Workshop bleed root cause found and fixed

**Bleed root cause (`model_workshop.py` v111):**
Three issues, all absent from COL/TXD, all contributing to bleed:

1. `_apply_theme #vers 8`: was calling `apply_panel_effects(self, app_settings)`
   which walks all child QFrame/QGroupBox and installs custom paintEvent hooks
   using `panel_fill_a`/`panel_fill_b` colours. These painted over widget
   backgrounds with wrong colours, and generated QPainter engine==0 spam on
   docked widgets. COL/TXD do not call this. Removed.

2. `_apply_theme`: was setting `self.setStyleSheet(ss)` (widget-level override)
   instead of `QApplication.setStyleSheet(ss)` + `self.setStyleSheet("")`.
   Widget-level override creates CSS specificity conflicts. Fixed to match
   COL/TXD exactly.

3. `open_model_workshop`: `container.setAutoFillBackground(True)` set on tab
   container. COL/TXD do not set this. Removed.

## May 2026 — TXD parser VC/III fix, no fallback

**TXD parser fixed for VC/III format (`txd_parser.py` v2):**
- `_parse_native_texture`: The 4 bytes after raster_format are `d3d_format`
  (FourCC) in SA but `has_alpha` (0 or 1) in VC/III. Parser was treating all
  games as SA so DXT FourCC never matched, rgba stayed None, texture dropped.
- VC/III fix: when field is not a known FourCC, reads mip data using the
  4-byte size prefix that precedes each mip level in VC/III format.
  Detects DXT1/DXT5 from mip data size signature; handles RGBA32/RGB24/RGB565.
- `_parse_txd_lightweight #vers 4`: fallback chunk-walker removed per no-fallback
  rule. Parser either works or returns empty.

## May 2026 — Search bar in model left panel, TXD parser fallback

**Search added to Model Workshop left panel (`model_workshop.py` v109):**
- `_create_left_panel #vers 6`: search button + hidden `QLineEdit` added
  matching COL Workshop pattern.
- `_show_model_search #vers 1`: toggles search box, clears on hide.
- `_filter_model_list #vers 1`: hides non-matching items live as user types.

**TXD parser fallback (`model_workshop.py` v109):**
- `_parse_txd_lightweight #vers 3`: if primary `txd_parser.py` returns empty,
  falls back to raw RW chunk walk extracting texture names from string chunks.
  Handles VC/III TXD variants that the primary parser misses.

## May 2026 — Temp file suffix + docked bleed (panel palette)

**Temp file random suffix fixed (2 more paths, `model_workshop.py` v108):**
- `_load_txd_file_from_data #vers 1`: `NamedTemporaryFile(prefix=name_, suffix=.txd)`
  was generating `tree3prc_m7lvjvto.txd`. Now uses `mkdtemp()` + real name.
- `_on_col_selected #vers 2`: same fix for DFF extraction from left panel.

**Docked bleed - panel background (`model_workshop.py` v108):**
- `_apply_theme #vers 7`: when docked, now walks `_main_splitter` children
  and sets `autoFillBackground` + Window palette colour on each panel.
  `WA_StyledBackground` set on self. Left and middle panels no longer
  transparent to imgfactory theme.

## May 2026 — Right-click model workshop, temp file name fix

**Right-click "Open in Model Workshop" enabled (`right_click_actions.py`):**
- Action was wired but `setEnabled(False)` — now enabled and connected.
- Duplicate `except` block removed from `open_dff_in_model_workshop`.

**Temp file random suffix fixed (`gui_layout.py` v34, `right_click_actions.py`,
`model_workshop.py` v107):**
- `NamedTemporaryFile(prefix=stem_, suffix=.dff)` generated names like
  `Air_brway_33_8ypw3fhr.dff` and `4culbulls_x6fvrfic.txd`.
  Now uses `tempfile.mkdtemp()` + `os.path.join(dir, entry.name)` so
  the file keeps its original name. `original_dff_name` passed through
  to `open_model_workshop` for IDE lookups.

## May 2026 — All Mdl_Editor references purged

**All `Mdl_Editor` references replaced (`dat_browser.py`, `imgfactory.py`,
`right_click_actions.py`, `gui_context.py`, `gui_menu.py`):**
- 9 occurrences of `apps.components.Mdl_Editor.mdl_workshop` replaced with
  `apps.components.Model_Editor.model_workshop`. `MDLWorkshop as ModelWorkshop`
  aliases removed. No more broken imports from any entry point.

## May 2026 — Compact restore on splitter move, DFF tab switch

**Compact buttons restore on splitter move (`model_workshop.py` v106, `col_workshop.py`):**
- `_on_splitter_moved #vers 2` (both): was only updating text panel visibility.
  Now also calls `apply_compact_buttons` with panel width — buttons restore
  to full text when panel is widened via splitter drag.

**DFF tab not switching on open fixed (`imgfactory.py`):**
- `_on_tab_changed #vers 10`: was importing `Mdl_Editor.mdl_workshop.MDLWorkshop`
  (deleted path) — `findChildren` found nothing, so taskbar sync and tab focus
  never fired. Fixed to `Model_Editor.model_workshop.ModelWorkshop`.
- Two other `Mdl_Editor` references in imgfactory.py also fixed.

## May 2026 — Compact button fix (model + col)

**Compact buttons now use panel width (`model_workshop.py` v105, `col_workshop.py`):**
- `resizeEvent #vers 5` (col), `resizeEvent` (model): was passing `self.width()`
  (full window ~1000px) to `apply_compact_buttons` — threshold never triggered.
  Now uses `_middle_btn_row.width()` so icon-only mode activates when the
  middle panel is actually narrow. Threshold lowered to 320px.
- TXD workshop not affected (different toolbar pattern).

## May 2026 — Model Workshop docked bleed root fix

**Docked bleed root cause fixed (`model_workshop.py` v104):**
- `_apply_theme #vers 6`: when docked, `self.setStyleSheet("")` was clearing
  widget stylesheet so imgfactory dark-red theme bled through. Now sets
  `self.setStyleSheet(ss)` on self when docked; standalone still sets QApplication.

**`_apply_theme` missing in gui_layout_custom (`gui_layout_custom.py` v15):**
- Added `_apply_theme #vers 1` — `_initialize_features` called it but it did
  not exist, causing AttributeError on every startup.

**Imgfactory `launch_model_workshop.py` v2:**
- Fixed `col_workshop.main()` typo — should be `model_workshop.main()`.

## May 2026 — QPainter engine==0 spam fixed, standalone launcher

**QPainter engine==0 fixed (`model_workshop.py` v103):**
- `COL3DViewport.paintEvent #vers 2`: added `isVisible`/size guard, `p.isActive()`
  check, and `p.end()` at all exit points. Painter was firing before widget
  was realized in embedded mode causing the spam.
- `ModelWorkshop.paintEvent #vers 3`: added `standalone_mode` guard and
  `painter.isActive()` check. Corner resize triangles only needed standalone.

**Model-Workshop standalone launcher fixed (`launch_model_workshop.py` v2):**
- Was importing `Mdl_Editor.mdl_workshop.MDLWorkshop` — path and class both wrong.
  Fixed to `Mdl_Editor.model_workshop.ModelWorkshop`.

## May 2026 — Model Workshop embedded launch rewritten

**Model Workshop embedded launch matched to TXD pattern (`model_workshop.py` v102):**
- `open_model_workshop #vers 5`: three fixes vs TXD:
  1. `container.setAutoFillBackground(True)` — tab container now paints background.
  2. `ModelWorkshop(container, main_window)` — positional args, container is Qt parent.
  3. `workshop.show()` added after tab insertion — was never called in embedded mode.
  Also adds DFF icon to tab label.

## May 2026 — Model Workshop docked bleed fixed

**Model Workshop bleed root cause (`model_workshop.py` v101):**
- `open_model_workshop #vers 4`: missing `workshop.setWindowFlags(Qt.WindowType.Widget)`
  after docked creation. TXD and COL both set this — it explicitly clears
  `FramelessWindowHint` set in `__init__`, which is why they showed fine and
  model_workshop bled on every theme.

## May 2026 — DAT Browser bleed CONFIRMED FIXED

**DAT Browser bleed-through — root causes found and fixed (3 files):**

The bleed persisted through multiple attempts because it had three separate causes
that all had to be resolved together.

1. `gui_layout.py` v32 — `content_splitter.setAutoFillBackground` False to True.
   The main splitter was not painting its own background.

2. `dat_browser.py` v4 — `integrate_dat_browser #vers 6`: widget was parented to
   `main_window` instead of `left_stack`. Qt paint coordinates were relative to
   `main_window`, so content drew at wrong position over whatever was beneath.

3. `dat_browser.py` v4 — `paintEvent #vers 1` and `showEvent #vers 1` added.
   No background fill was happening before child widgets rendered. paintEvent now
   fills Window palette colour first. showEvent forces repaint on every panel switch.

## May 2026 — Model Workshop QPainter fix, DAT browser paint

**Model Workshop docked bleed + QPainter crash fixed (`model_workshop.py` v100):**
- `__init__ #vers 11`: `FramelessWindowHint` now only set when `standalone_mode`
  is True. When docked as tab child, the flag broke QPainter (engine==0 spam)
  and caused wrong colours/bleed. Standalone behaviour unchanged.

**DAT Browser background clear (`dat_browser.py` v4):**
- `paintEvent #vers 1`: fills Window palette colour before children paint.
- `showEvent #vers 1`: calls `repaint()` each time panel becomes visible.

## May 2026 — DAT browser parent fix (root cause)

**DAT browser bleed root cause fixed (`dat_browser.py` v3):**
- `integrate_dat_browser #vers 6`: widget was parented to `main_window` instead
  of `left_stack` — Qt paint coordinates were wrong, causing DAT browser content
  to draw over whatever was rendered before it. Parent now set to `left_stack`.
- Duplicate `gl`/`left_stack` lookup removed.

## May 2026 — Intro->DAT bleed fix

**Right panel bleed fixed (`gui_layout_custom.py` v14):**
- `_ensure_left_panel_visible #vers 2`: added `splitter.widget(1).repaint()` and
  `splitter.update()` after `setSizes` — intro collapses right panel to 0px;
  switching to DAT/Dir Tree now forces right panel to repaint on restore.
- `_show_dat_browser #vers 5`: no logic change, version bump for tracking.
- Dir Tree unaffected (intro never opened from Dir Tree context).

## May 2026 — Panel bleed-through, repaint on stack switch

**Panel switch bleed fixed (`gui_layout_custom.py` v13):**
- `_show_dir_tree #vers 3`: `left_stack.repaint()` after `setCurrentIndex(0)`.
- `_show_dat_browser #vers 4`: `left_stack.repaint()` after `setCurrentIndex(1)`.
- `_show_intro_panel #vers 5`: `left_stack.repaint()` after `setCurrentIndex(2)`.
  QStackedWidget was not repainting on page switch — previous panel content bled through.

**DAT Browser internal splitter fixed (`dat_browser.py` v2):**
- `DATBrowserWidget #vers 3`: internal `splitter.setAutoFillBackground` changed
  False to True — same bleed root cause as content_splitter in gui_layout.py.

## May 2026 — Bleed-through fix, Model Workshop open bug

**Bleed-through rendering fixed (`gui_layout.py`, `welcome_screen.py`):**
- `content_splitter.setAutoFillBackground` changed False to True — splitter
  now paints its own background; intro/DAT browser no longer bleeds through
  when panels collapse or switch.
- `WelcomeScreen.__init__ #vers 1`: added `WA_OpaquePaintEvent` attribute and
  `setAutoFillBackground(True)` — screen is fully opaque, no ghost pixels.

**Model-Workshop open error dialog fixed (`Model-Workshop/Mdl_Editor/model_workshop.py`):**
- `open_workshop #vers 4`: `App_name * " Error"` corrected to
  `App_name + " Error"` — was a Python TypeError on any open failure.

## April 2026 — Standalone structure fixes, theme-aware colors

**Standalone repo structure fixed:**
- Col-Workshop: `col_dialogs.py`, `col_display.py`, `col_gui_integration.py` moved to `gui/`
- Txd-Workshop: `depends/` removed, files moved to `methods/`; `txd_context_menu.py` to `gui/`
- Model-Workshop: `col_dialogs.py` moved to `gui/`
- Radar-Workshop: `_get_ui_color` added to all 4 widget classes

**TODOs tracked (from audit):**
- `gui_template.py`: missing SVG icons for Model/Spheres/Boxes/Mesh/Vertices tabs
- `gui_template.py`: dock/tearoff buttons need SVG icons
- `col_workshop.py`: COL save/export/import stubs not implemented
- `txd_workshop.py`: bumpmap preview, format conversion stubs
- `right_click_actions.py`: DFF/TXD edit/view actions not implemented
- `shortcuts.py`: search/find/debug shortcuts not implemented
- `model_workshop.py`: OBJ import/export not implemented

## April 2026 — TXD Workshop UI, DP5 Workshop major update, Bug fixes

**Theme icon refresh fixed (`gui_layout.py`):**
- `refresh_icons #vers 3`: added missing `get_search_icon` and `get_tree_icon`
  imports. Fixed `f_entries_btn` using `get_twin_panel_icon` instead of
  `get_tree_icon` — icons now update correctly on dark/light theme switch.

**app_settings_system synced from master (`apps/utils/app_settings_system.py`):**
- Updated from v65 to v69 to match App-Settings-System repo.

### Build 324–335 — Menu system fixes, DP5 docked access, unified titlebar tool button

**System UI mode crash fixed (`imgfactory.py`):**
- `_apply_img_menu_orientation #vers 2`: `hasattr(gui_layout, 'menu_btn')`
  returned True even when `menu_btn = None` (set explicitly in system UI mode).
  Guard changed to `getattr(..., None) is not None` — no more crash on
  Settings apply in system UI mode.

**DP5 docked — internal menubar reappearing fixed (`gui_menu.py` v24):**
- `_inject_tool_menu #vers 2`: removed block that called
  `self.menu_bar.setVisible(True)` in custom UI mode. Native bar is
  hard-clamped hidden; Menu button popup is the entry point in custom mode.

**DP5 standalone corner resize handles restored (`dp5_workshop.py`):**
- `_setup_corner_overlay #vers 3`: guards against non-frameless/non-standalone
  mode, calls `overlay.show()` before `raise_()`.
- `showEvent #vers 2`: two-shot timer (100ms + 400ms) so overlay raises
  after layout settles and after all children render.
- `resizeEvent #vers 1`: re-raises overlay 50ms after every resize.

**DP5 docked — gap below menubar fixed (`dp5_workshop.py`):**
- Toolbar not added to `main_layout` at all when docked — `setFixedHeight(0)`
  was insufficient because child buttons with fixed sizes prevented the
  container shrinking to zero. Skipping `addWidget()` eliminates the ghost space.

**DP5 docked — menu access via titlebar `[DP5]` button:**
- `dp5_workshop.py`: when docked, registers a `[DP5]` button in the imgfactory
  custom titlebar (between `[Menu]` and `[Settings]`). Clicking pops up the
  full DP5 menu (File/Edit/Picture/View/Tools/Platform) as a `QMenu` dropdown.
- Internal `_menu_bar_container` kept hidden when docked — no second bar.
- `_unregister_titlebar_tool_btn` called on tab change to hide the button.

**Unified titlebar tool button — all workshops (`tool_menu_mixin.py` v2):**
- `_register_titlebar_tool_btn`: added to `ToolMenuMixin` base so every
  workshop inherits it automatically. Builds a `QMenu` from
  `_build_menus_into_qmenu()` and registers with `gui_layout_custom`'s
  `register_tool_menu_btn()`.
- `_unregister_titlebar_tool_btn`: clears button on tab change.
- Workshop short labels for titlebar button:
  - COL Workshop → `[COL]`
  - Model Workshop → `[DFF]`
  - TXD Workshop → `[TXD]`
  - DP5 Workshop → `[DP5]`
- `gui_layout_custom.py v7`: `tool_menu_btn` QPushButton added between
  `menu_btn` and `settings_btn`; `register_tool_menu_btn()` /
  `unregister_tool_menu_btn()` / `_show_tool_menu_popup()` helpers added.
- `imgfactory.py _update_tool_menu_for_tab #vers 2`: calls
  `_register_titlebar_tool_btn()` / `unregister_tool_menu_btn()` on tab change.

**Combined build number (`app_info.py` v2):**
- `App_imgfactory_version = N` mirrors `Version: N` comment in `imgfactory.py`.
- `get_full_build()` returns `"Build 335.78"` — release.fileversion.
- Rule: increment `App_imgfactory_version` on every change to `imgfactory.py`.
- Title bar and custom titlebar label both use `get_full_build()`.


### Build 319–323 — Menu system unification, resize fixes, welcome screen height fix

**Double menubar eliminated (`gui_menu.py` v23):**
- `IMGFactoryMenuBar.__init__ #vers 2`: native Qt `self.menuBar()` is now
  suppressed (`setVisible(False)`, `setFixedHeight(0)`, `setSizePolicy(Ignored)`)
  *before* `_create_menus()` populates it. Previously the native bar was filled
  with File/Edit/Settings/Tools menus and rendered on screen before the
  suppression code in `_create_ui()` ran, producing two visible menu rows.
- `menu_bar` pointer still starts on the native bar and is re-pointed to the
  inline `_system_menu_bar` widget (embedded in the top button row) by
  `imgfactory._create_ui()` after `gui_layout` builds it.

**DP5 Workshop dual menu eliminated (`dp5_workshop.py` v4):**
- Internal `_menu_bar_container` is now **standalone-only**. When docked,
  it is always `setFixedHeight(0)` / hidden — imgfactory's top bar owns
  the menus via `ToolMenuMixin` injection. Eliminates the second menu row
  that appeared when DP5 docked into IMG Factory.
- `set_menu_orientation #vers 5`: docked mode always suppresses the internal
  bar regardless of style setting; explicitly notifies imgfactory to
  inject/remove the tool menu via `menu_bar_system`.

**Resize handles restored (`gui_layout.py` v6, `imgfactory.py`):**
- `create_main_ui_with_splitters #vers 6`: `QSizeGrip` added at bottom-right
  of main layout. Gives a native OS resize handle in system-titlebar mode
  without requiring the custom corner overlay triangles.
- `showEvent #vers 2`: corner overlay only created when `FramelessWindowHint`
  is set — system titlebar mode now defers resize to KDE/Qt natively.
- `mousePressEvent #vers 10`, `mouseMoveEvent #vers 4`, `mouseReleaseEvent #vers 4`:
  all resize/drag logic gated behind `is_frameless` check. In system titlebar
  mode events pass straight through to Qt/KDE.

**Window geometry clamped to screen (`imgfactory.py`):**
- `_restore_settings #vers 2`: after `restoreGeometry()`, window size and
  position are clamped to `screen.availableGeometry()`. Fixes window going
  off-screen due to stale saved geometry (e.g. from old double-menubar height
  inflating the saved size). Stale geometry can be cleared with:
  `python3 -c "from PyQt6.QtCore import QSettings; QSettings('XSeti','IMGFactory').remove('geometry')"`

**Welcome screen height stretch fixed (`welcome_screen.py` v4, `imgfactory.py`):**
- `_build_ui #vers 3`: removed stretch factor `1` from `root.addWidget(tabs, 1)`.
  The stretch was telling Qt to demand all available vertical space, inflating
  the entire window past the screen height on startup.
- `__init__`: `setSizePolicy(Expanding, Preferred)` so height is governed by
  `sizeHint` rather than infinite expansion.
- Embed site in `imgfactory.py`: `ws.setMaximumHeight(600)` as a hard backstop.


### Build 234 — DAT Browser: IMG/CDIMAGE fix, theme-aware UI overhaul

**DAT Browser — IMG/CDIMAGE archives now visible:**
- `gta_dat_parser.py _inject_enforced_imgs #vers 3`: `models/gta3.img` is always
  loaded by the game executable for GTA3, VC, SA and SOL — it never appears in
  any `.dat` file. Now injected into `load_log` with phase `"enforced"` so the
  DAT Browser tree, Dump TXDs, and XRef all see it.
- `_process_dat #vers 3`: IMG/CDIMAGE entries from `.dat` files are now appended
  to `load_log` (previously only IDE/IPL were logged). This makes all CDIMAGE paths
  in SOL's `gta_sol.dat` (`sol\cdimages\*.img`) visible in the tree.
- `load #vers 5` + `load_from_dat`: both call `_inject_enforced_imgs(game_root)`
  before parsing, so `gta3.img` appears whether loading via game root or direct dat path.
- Dedup by normalised basename stem prevents `gta3.img` / `radartex.img` appearing
  twice when they are listed in both the enforced set and an explicit CDIMAGE line.
- DAT Browser load-order tree now shows IMG/CDIMAGE entries with file size badge.

**DAT Browser — theme-aware stylesheet (no more black bleed):**
- Root cause: `widget.setStyleSheet(big_ss)` overrides `QApplication` global
  stylesheet for that widget and all children, causing black fallback on anything
  not explicitly styled. Dir Tree worked because it never set a widget stylesheet.
- Fix: `_apply_theme_stylesheet #vers 3` now sets only a minimal 2-rule override
  (`alternate-background-color` for row colouring). Everything else inherits from
  `QApplication.instance().setStyleSheet(app_settings.get_stylesheet())`.
- `_on_theme_changed #vers 4` simplified — just calls `_apply_theme_stylesheet()`.

**All workshops — same stylesheet fix:**
- `col_workshop`, `txd_workshop`, `model_workshop`, `dp5_workshop`
  `_apply_theme #vers 5`: applies `app_settings.get_stylesheet()` to `QApplication`
  then calls `self.setStyleSheet("")` to clear any widget-level override.

**Shared theme module `apps/methods/workshop_theme.py` (new):**
- `get_theme_colors(main_window)` — reads app_settings, merges with dark defaults.
- `build_stylesheet(colors)` — comprehensive stylesheet covering all Qt widget types.
- `apply_workshop_theme(widget, main_window)` — used by dp5, dolphin dialog,
  directory tree as a fallback when no app_settings is connected.

**Model Workshop — open_model_workshop #vers 2:**
- Docks in `main_tab_widget` tab when available; floats standalone otherwise.
- Routes by extension: `.dff → open_dff_file()`, `.col → open_col_file()`,
  `.img → load_from_img_archive()`.
- Fixed `App_name * " Error"` string multiplication bug → correct error log.

**Model Workshop — Combined DFF + TXD open dialog (`_open_dff_standalone #vers 2`):**
- Two-row dialog: DFF path + optional TXD path.
- Auto-find TXD checkbox: if same-stem `.txd` exists alongside the `.dff`,
  fills TXD field automatically on Browse.
- On accept: `open_dff_file(dff)` then `_load_txd_file(txd)` in one step.

**Preview backgrounds — all three workshops:**
- `COL3DViewport._set_theme_bg(palette)`: auto-picks `(245,245,245)` on light
  themes, `(25,25,35)` on dark. Fires on first `paintEvent` only; user colour
  picks lock `_theme_bg_set=True`.
- `ZoomablePreview.bg_color = None` (was `QColor(42,42,42)`): paintEvent reads
  palette lightness and picks appropriate background automatically.

**gui_context.py — stub functions implemented:**
- `edit_dff_model #vers 2`: extracts DFF from IMG to tempfile → Model Workshop.
- `edit_txd_textures #vers 2`: calls `open_txd_workshop_docked`.
- `view_dff_model`, `view_txd_textures`: delegate to edit counterparts.

**imgfactory.py — `_on_tab_changed`:** added ModelWorkshop detection block.

### Build 234 — DP5 Workshop: new tools, palette, FGBGSwatch, zoom, splitter

**DP5 Workshop — New brush tools (in gadget grid):**
- `TOOL_BLUR_BRUSH` (B): Gaussian-soften pixels in brush radius (3-pass box blur,
  circular falloff). Continuous on mouse-drag.
- `TOOL_SMUDGE` (U): Drag/smear pixels from previous mouse position, 40% blend strength.
- `TOOL_LIGHTEN` (`,`): Dodge brush — adds +30 RGB with feathered falloff by distance.
- `TOOL_DARKEN` (`.`): Burn brush — subtracts 30 RGB with feathered falloff.
  All four preserve alpha channel.

**DP5 Workshop — New SVG icons:** `dp_blur_brush_icon` (concentric rings),
  `dp_smudge_icon` (curved drag trail), `dp_lighten_icon` (8-ray sun),
  `dp_darken_icon` (crescent moon), `dp_seamless_op_icon` (4-tile wave grid),
  `dp_colour_correct_icon` (RGB slider bars with coloured handles).

**DP5 Workshop — Image operation buttons (right panel, above retro palette):**
  4 × 32px icon buttons: Colour Adjustments, Seamless Tool, Snow Effect, Zoom Lens.
  All use txd_tools.py dialogs and push undo before applying.

**DP5 Workshop — Image tools (Image menu):**
  Colour Adjustments, Seamless Tool, Snow Effect, Filters submenu
  (Sharpen ×1.5, ×3, Blur r=1, Blur r=2, Emboss, Edge Detect).

**DP5 Workshop — Zoom Lens window:**
  Stay-on-top QWidget.Tool, 320×340px. Magnification slider 2–32×.
  10fps QTimer reads canvas rgba directly, crops the viewport-centred region.
  Single instance — re-focuses if already open. Image menu → Zoom Lens…

**DP5 Workshop — Zoom range 0.05× – 64× (was 16×):**
  All zoom paths updated: _set_zoom(), wheel, zoom-in button, settings spin.

**DP5 Workshop — FGBGSwatch auto-resize:**
  Removed `setFixedSize(64,48)` — now Expanding/Preferred with min 40×30.
  Scales proportionally with right panel width via `heightForWidth(w)=0.75×w`.

**DP5 Workshop — Image palette auto-wrap:**
  `PaletteGrid` auto-fills columns = width ÷ cell_size on every resize.
  Max height uncapped (was img_rows×12 fixed cap). `_fit_img_pal_height()`
  called after canvas extraction to snap the scroll area to content height.

**DP5 Workshop — User palette auto-cell:**
  New `_AutoCellPaletteGrid` subclass: fixed column count, cell size =
  width ÷ columns. Swatches always tile edge-to-edge regardless of panel width.

**DP5 Workshop — Gadget bar fills available width:**
  Column count = `max(min_cols, (panel_w − 20) ÷ (btn_sz + gap))`.
  `min_cols` is from Settings (floor, not ceiling). Gadget grid reflows on
  splitter drag via `_on_splitter_moved` (rebuilds only when column count changes).
  Removed `setFixedWidth`, `QSizePolicy.Fixed`, and `setMaximumWidth(sizeHint)` —
  all three were locking the panel and preventing the splitter from moving left.
  With 24px icons: 150px→4 cols, 200px→5, 300px→8, 400px→11.

**DP5 Workshop — Splitter position saved:**
  `closeEvent` writes `[left, canvas, right]` sizes to dp5_workshop.json.
  Restored via `QTimer.singleShot(0, setSizes)` on next open.

**DP5 Workshop — Icon size fix:**
  Removed silent `min(icon_sz, 24)` cap when docked — user's setting is
  applied directly. Icon spinbox minimum lowered from 20 to 16px.

**TXD Workshop — Right navbar 2-column grid:**
  All preview controls (zoom/pan/BG/resize/checker/colour picker + 4 tool buttons)
  converted from 40px single-column (560px tall, clips badly) to 28px 2-column
  grid (~270px total). Tile cycle button removed (tiling in Tools menu only).

**TXD Workshop — Left transform icon panel 2-column grid:**
  17 buttons converted from single 45px column (~400px tall) to 2-column 78px
  grid (~220px). `_place_icon_grid(n_cols)` can reflow to more columns.

**TXD Workshop — XTD parser (renamed from RAGE):**
  `apps/methods/xtd_textures.py` (was rage_textures.py). All public names:
  `XTDDict`, `XTDTexture`, `open_xtd_dict`, `is_xtd_file`, `get_xtd_game`.
  Hidden behind "All Texture Files" filter — no menu entry or documentation.

**TXD Workshop — Texture tools:**
  `ColourAdjustDialog`: brightness/contrast/hue/sat/sharpness/opacity/cutout/premultiply.
  `SeamlessDialog`: wrap-blend, patch/heal, histogram-preserving, offset+mirror.
  `SnowDialog`: layered snow with luminance-biased noise.
  `scale_alpha_for_coverage()`: binary-search alpha scaling for SA foliage/fences.
  All accessible via Tools menu and right navbar buttons.

**Model Workshop — DFF→COL surface generation:**
  `_dff_to_col_surfaces(single/batch)`: keyword-maps texture names to GTA surface IDs,
  interactive assignment table, COL version selector, mesh face toggle.
  Batch mode processes a directory of .dff files. COL menu added to Model Workshop.

**Bug fixes:**
- `txd_tools.py _apply_snow()`: `from scipy.ndimage import sobel` was outside
  the try block. Moved inside try; `np.gradient()` fallback added.
- `gui_layout.py edit_txd_file()`: `os` UnboundLocalError — `import os` inside
  nested if, used at function level. Moved to top of try.
- `txd_workshop.py _create_preview_controls()`: `QSize`, `QIcon`, `QPainter`,
  `QPixmap`, `QByteArray`, `QSvgRenderer`, `SVGIconFactory` all imported inside
  nested closures but used at function level. All hoisted to function top.
- `_get_current_rgba()`: replaced non-existent `_get_selected_texture_index()`
  with `self.selected_texture`.
- `_set_current_rgba()`: replaced non-existent `_update_preview()` with
  `_update_texture_info(selected_texture)`.
- All tool methods (`_open_colour_adjust` etc.): replaced non-existent
  `_set_status()` with `self.status_label.setText()` guarded by `hasattr`.
- `model_workshop.py`: fixed `COLModelListWidget` → `ModelListWidget` (lines 9348, 9986).
- `DP5 Workshop _AutoCellPaletteGrid`: `_fixed_cols` must be set before
  `super().__init__()` since parent calls `_recalc_height()` in `__init__`.
- `DP5 Workshop setup_ui()`: `QTimer` imported inside conditional `if _saved_sizes`
  block but used unconditionally two lines later. Import hoisted above the if.

## April 2026 — TXD Workshop, Model Workshop, XTD Parser, Bug Fixes

### Build 233 — TXD Workshop texture tools + XTD parser + DFF→COL + UI fixes

**TXD Workshop — Texture Tools:**
- `ColourAdjustDialog`: Brightness / Contrast / Hue / Saturation / Sharpness / Opacity sliders,
  Cutout Alpha Threshold (toggle + value), Premultiplied Alpha. Live before/after preview at 360px.
- `SeamlessDialog`: 4 methods — Wrap Blend (gradient fade), Patch/Heal, Histogram-Preserving
  Blend, Offset+Mirror. 1×1/2×2/3×3 tiled preview to evaluate seam quality. Pure Python/numpy.
- `SnowDialog`: layered snow accumulation with luminance-biased noise.
  B/W threshold, depth, coverage%, layers, tile controls.
- `scale_alpha_for_coverage()`: binary search scales alpha channel so mip levels preserve
  mip-0 opaque pixel fraction. Fixes SA foliage/fences disappearing at distance.
- All tools accessible from Tools menu, preview sidebar buttons, and cycle tile button.

**TXD Workshop — Right navbar (2-column icon grid):**
- Tile preview cycle button: one click steps 1×1 → 2×2 → 3×3 → 1×1.
  Icon updates each step to show the current grid pattern.
- Tool buttons (2×2 grid): knob (Colour Adjustments), wave-grid (Seamless),
  snowflake (Snow), shield-α (Alpha Coverage).
- Transform icon panel docked: reduced from 32px/20px icon to 24px/16px.

**XTD Parser (renamed from RAGE parser):**
- `apps/methods/xtd_textures.py`: read-only RAGE texture dictionary importer.
  RSC7 (GTA IV .wtd) and RSC8 (GTA V / RDR2 .ytd) formats.
  DXT1/3/5, BC4, BC5, RGBA8, BGRA8 decoded in pure Python.
  Opened via File > Open like any .txd — no menu entry, no documentation.
- All internal names renamed: `XTDDict`, `XTDTexture`, `open_xtd_dict`,
  `is_xtd_file`, `get_xtd_game`, `_open_xtd_file`.

**Model Workshop — DFF→COL surface generation:**
- `_dff_to_col_surfaces(single, batch)`: parses DFF geometry materials,
  maps texture names to GTA surface type IDs using keyword matching
  (road/concrete/sand/grass/water/wood/metal/glass/rock/foliage/snow etc.).
- Interactive surface assignment table with per-row ComboBox override.
- COL version selector (COL1/2/3), mesh face toggle.
- Batch mode: pick directory, processes all .dff files.
- Generates COLModel with bounds from DFF bounding sphere + full face/vertex geometry.
- COL menu in Model Workshop: Build COL from DFF / Batch COL from DFFs /
  Convert Surface / New Surface.

**DP5 Workshop docked:**
- Icons capped at 24px when docked (was up to 64px).
- Column count stays 3+ (reduces height, not width).

**New SVG icons in SVGIconFactory:**
- `knob_icon`: rotary dial (Colour Adjustments)
- `seamless_icon`: 4-square grid with wave (Seamless tool)
- `snow_icon`: 8-arm snowflake (Snow effect)
- `alpha_coverage_icon`: shield with italic 'a' (Alpha Coverage)

**Bug fixes:**
- `gui_layout.py edit_txd_file()`: `os` UnboundLocalError — `import os` was inside
  a nested `if` block but used at function scope level. Moved to top of `try` block.
- `txd_workshop.py _create_preview_controls()`: `QSize` UnboundLocalError —
  `from PyQt6.QtCore import QSize` was inside a deeply nested closure but `QSize`
  was used throughout the function. All imports hoisted to function top.
  Same fix applied to `QIcon`, `QPainter`, `QPixmap`, `QByteArray`, `QSvgRenderer`,
  `SVGIconFactory`.
- `_get_current_rgba()`: removed call to non-existent `_get_selected_texture_index()`.
  Now uses `self.selected_texture` directly.
- `_set_current_rgba()`: removed call to non-existent `_update_preview()`.
  Now calls `_update_texture_info(selected_texture)`.
- All tool methods (`_open_colour_adjust`, `_open_seamless_tool`, `_open_snow_tool`,
  `_open_alpha_coverage`, `_set_tiled_preview`): removed calls to non-existent
  `_set_status()`. Now uses `self.status_label.setText()` with `hasattr` guard.
- `model_workshop.py`: fixed pre-existing `COLModelListWidget` → `ModelListWidget`
  name errors at lines 9348 and 9986.

## April 2026 — DP5 Workshop: Builds 278-299

### Build 299 — Amiga .info import rewritten from SDK docs
- `_decode_amiga_info` v2: correct DiskObject/Gadget/Image struct offsets per official AmigaOS SDK
- Reads Image.Depth from struct at `base+8` — handles 2bp/4bp/8bp correctly
- DrawerData offset: 78 + (56 if do_DrawerData != NULL)
- Bitplane data at `base + 20` (immediately after single Image struct, not after two)
- Fallback depth: tries img_depth, then 4, then 2

### Build 298 — Inline text, clash visualiser, character editor, sprite editor
- `_CanvasTextOverlay`: floating widget on canvas at click point — type directly, Enter commits, Escape cancels. No dialog.
- Colour clash visualiser (View menu, toggleable): red overlay on 8×8 cells with >2 colours — ZX Spectrum/C64/MSX
- `_CharFontEditor`: 8×8 or 8×16 bit grid editor, 128-char set, shift/invert/clear, load binary, export binary/C header/ASM
- `_CharGrid`: click+drag bit toggle widget
- `_SpriteEditor`: slice canvas into sprite frames, platform presets (ZX/C64/Amiga/NES/Sega etc), zoom, export sprite sheet PNG
- `_SpriteView`: zoomed sprite display with transparency checkerboard and pixel grid
- TODO.md added to DP5_Workshop folder

### Build 297 — Amiga PAL/NTSC/HiRes/RTG + canvas size fixes
- Amiga platform submenu: OCS PAL/NTSC LowRes, OCS HiRes 640×256, OCS PAL interlace 320×512
- ECS PAL/HiRes, AGA PAL/HiRes variants
- RTG: 640×480, 800×600, 1024×768, 720×576 PAL broadcast, 720×480 NTSC broadcast
- Fixed Atari 2600: 160×96 → 160×192 (correct NTSC kernel)
- Fixed Atari 7800: 320×200 → 160×240 (correct NTSC)
- Added NES 256×240, SNES 256×224, GB/GBC 160×144, GBA 240×160 canvas sizes
- Added Mega Drive 320×224, Master System/SG-1000 256×192, Game Gear 160×144, PC Engine 256×240
- Atari Falcon: added 640×480 hi-res variant
- Nimbus: added 640×250 hi-res variant

### Build 296 — ZX Spectrum family complete
- Spectrum 128K, ZX Next L2 (320×256, 640×256), ZX Next ULA (256×192)
- Timex TS2068 standard + HiRes 512×192 B&W mode (Bayer dither)
- Pentagon (Soviet clone — identical to Spectrum)
- Jupiter Ace (B&W Forth machine)
- All with correct palettes, constraints, canvas presets

### Build 295 — SNES/GBC/GBA correct 15-bit palettes
- SNES: full 32768-colour palette with correct 5-bit scale (val*8+val//4)
- GBC and GBA: same 32768-colour space as SNES (same S-PPU hardware)
- Pixel grid visible at zoom ≥2 (was ≥4)
- 9-bit colour space shared by ST/MD/MSX2/PCE documented and confirmed correct

### Build 294 — Platform menu submenus + new machines
- Platform menu reorganised into submenus: Amiga/Commodore/Sinclair-ZX/Atari/Amstrad/MSX/Other
- Added: Atari 5200, 7800, Lynx 160×102, Falcon 320×200, Jaguar 320×240
- Added: Amstrad CPC+ 4096col, PCW 720×256 green phosphor, NC100/200 480×128
- Added: RM Nimbus 320×250 16-colour
- PaletteGrid paint fix: no gap for cells <4px (invisible 2px cells fixed)
- Status bar refreshes canvas size/colour profile on every _set_status call

### Build 293 — Load button options + snap-to-canvas-size
- Load button: left-click shows 4-option menu (was single action)
- New: "Snap to pal, canvas size…" — resizes to canvas size then snaps
- New: "Snap to pal, canvas size (dither)…" — same with dither picker
- Fixed _apply_bit_depth: string mismatch "32bit" vs "32b" caused out_img unbound crash

### Build 292b/c — Restore wiped methods + PIL fixes
- Restored: _export_amiga_icon, _export_ico, _export_svg_icon, _export_tga, _export_dds, _export_pcx, _import_icns, _export_icns
- Fixed: img.LANCZOS → Image.LANCZOS in _write_icns
- Fixed: SVG buf walrus operator in batch convert

### Build 292+ — Amiga .info + batch converters
- Correct bitplane offset formula confirmed against icon collection
- NewIcon IM1= ASCII-encoded format decoded
- OS3.5 ICONFACE: clean "not supported" message
- Batch Convert Icons: .info ↔ ICO ↔ ICNS ↔ PNG ↔ SVG
- Batch Convert Textures: resize, power-of-two snap, DDS/TGA/PCX/PNG/BMP/JPG/TIFF

### Build 291 — Hierarchical palette menu
- User palette button: 12 family submenus (Amiga/Commodore/Sinclair/Atari/Amstrad/Acorn/Tandy/MSX/Nintendo/Sega/NEC/Other)

### Build 290 — Two clear snap load options
- File: "Snap to pal…" (hard) and "Snap to pal (dither)…" (asks method)
- Picture: same two options for existing canvas
- Palette dither hidden button removed — menu-only

### Build 289 — Zoom right-click + IFF 24-bit
- Zoom gadget right-click: Zoom In / Out / Box Zoom / Fit
- Box zoom: drag cyan rectangle, zoom to fit selection
- Custom IFF ILBM decoder: 24-bit true colour, HAM6/HAM8/EHB, PackBits

### Builds 283-288 — Palettes and formats
- 45 retro platform palettes with accurate hardware colour spaces
- SNES, GBC, GBA, Sega GG, STe all corrected
- Full 4096-colour palettes at 2px cells (STe, GG, Amiga OCS)
- Full 32768-colour palettes at 1px cells (SNES, GBC, GBA)
- Import: IFF, TIFF, GIF (animated→frames), TGA, PCX, DDS, PSD, Amiga .info, ICNS
- Export: TGA, DDS BGRA8, PCX, ICNS multi-size

### Builds 279-282 — Render As + palette fixes
- Picture → Render As: ASCII art, ANSI blocks, PETSCII (C64), Teletext mosaic
- ZX80/ZX81 palettes: B&W with correct constraints
- NES, Game Boy, Mega Drive, SAM Coupé, MSX2, PC Engine, Apple II added
- Amiga OCS, Amstrad CPC, Atari ST, Plus/4 all corrected to hardware-accurate values

#this belongs in root /ChangeLog.md - Version: 35

## April 2026 — DP5 Workshop: Build 249–292b

### Build 292b — Restore wiped export methods
- `dp5_workshop.py`: restored `_export_amiga_icon`, `_export_ico`, `_export_svg_icon`, `_export_tga`, `_export_dds`, `_export_pcx`, `_import_icns`, `_export_icns` — all lost in batch convertor insertion

### Build 292+ — Amiga .info import fix + batch converters
- `_import_amiga_info` v3: correct bitplane offset formula — `DiskObject(78) + DrawerData(56 if present) + 2×Image_struct(40)` — confirmed against icon collection
- `_decode_amiga_info`: detects Classic-bitplane (68 icons), NewIcon IM1= (1), OS3.5 ICONFACE (45, reported unsupported), GlowIcon ARGB
- `_decode_newicon_im1`: decodes ASCII-encoded NewIcon IM1=/IM2= ToolType image data
- `_batch_convert_icons`: File → Batch Convert → Icons dialog — source folder, input/output format, progress + log
- `_batch_convert_textures`: File → Batch Convert → Textures dialog — resize option, power-of-two snap, DDS/TGA/PCX/PNG/BMP/JPG/TIFF
- `_write_amiga_info`, `_write_icns`: shared helpers used by batch convertor and export methods

### Build 292 — Amiga icon any-size export + IFF 24-bit import
- `_export_amiga_icon` v2: any canvas size (was hard-coded 32×32), correct DiskObject+Gadget+Image struct, word-aligned 4-plane encoding, WB 16-colour palette
- `_import_iff` v2: delegates to full custom decoder
- `_decode_iff_ilbm`: handles 24-bit true colour (tested on ps2_modscr.iff 1024×768), 8-bit indexed, HAM6/HAM8/EHB, PackBits decompression
- `_iff_find_chunk`, `_iff_unpack_body`: IFF ILBM parsing helpers

### Build 291a — Fix missing _snap_canvas_to_user_palette
- Restored method deleted during dither refactor

### Build 291 — Hierarchical palette menu
- `_show_retro_menu`: flat list replaced with 12 family submenus — Amiga/Commodore/Sinclair/Atari/Amstrad/Acorn/Tandy-Dragon/MSX/Nintendo/Sega/NEC/Other

### Build 290 — Two clear snap-to-palette load options
- File menu: `Open + snap to palette…` (hard snap) and `Open + snap to palette (dithered)…` (asks Floyd-Steinberg/Bayer/Checkerboard)
- Picture menu: `Snap to user palette` and `Snap to user palette (dithered)…`
- `_snap_canvas_to_user_palette_dither`: QInputDialog method picker
- Palette dither hidden button removed — dither via menu only

### Build 289a — Fix crashes
- `_import_amiga_info` v2: QPoint unpacking crash fixed — `_preview_start/end` stored as `(tx,ty)` tuples not QPoint
- `get_dp5_workshop_icon` v4: SVG path data on single lines — fixes `qt.svg: Invalid path data; path truncated` warnings

### Build 289 — Zoom tool right-click mode menu + Open+snap dither
- `_zoom_mode_menu`: right-click zoom gadget → Zoom In / Zoom Out / Box Zoom / Zoom to Fit
- `_set_zoom_mode`: sets mode, updates tooltip, cursor (CrossCursor for box, SizeAll for out)
- Box zoom: drag cyan dashed rectangle → zoom to fit selection, scroll to centre
- `_import_bitmap_snap_user_pal` v2: uses current dither mode in title + snap

### Build 288 — Full IFF ILBM decoder
- Custom decoder handles 24-bit, 8-bit, HAM6/HAM8/EHB, PackBits — PIL only used as fallback

### Build 287 — Palette grid fix + ZX80/81 differentiated
- `PaletteGrid.set_colors/set_palette_raw` v3: 4096-colour palettes use 64 cols×1px = 64×64px square (was 16px wide — invisible)
- ZX80: hard threshold B&W (character cell mode); ZX81 WRX: Bayer 4×4 dither

### Build 286 — Extended import/export formats
- Import: IFF, TIFF, GIF (animated→timeline), TGA, PCX, DDS, PSD, Amiga .info, Apple ICNS, Windows ICO, SVG
- Export: TGA, DDS (BGRA8 128-byte header), PCX, Apple ICNS (multi-size PNG chunks)
- File → Import submenu; File → Batch Convert submenu added
- Removed duplicate `_export_scr`

### Build 285 — Palette dither toggle (later moved to menu in Build 290)
- `_apply_user_palette_dither`: Floyd-Steinberg, Bayer 4×4, Checkerboard implementations

### Build 284 — PaletteGrid large palette support + ZX dithering
- Auto-scale cell size: 1px for 4096+, 2px for 512+, 4px for 256+, 8px for 64+
- `_apply_zx8x_dither`: Bayer ordered dither for ZX81 WRX platform mode
- `threshold_bw` / `bayer_bw` sentinel in platform palette snap

### Build 283 — Accurate platform palettes
- Atari ST: 9-bit (512 colours); Atari STe: 12-bit (4096); Atari Falcon: 16-bit
- Amiga ECS: 64 colours (32 + EHB half-brightness)
- Sega MS: 6-bit 64col; Mega Drive: 9-bit 512col; Game Gear: 12-bit 4096col
- CoCo 1/2 + Dragon 32/64: Motorola 6847 8-colour; CoCo 3: GIME 64-colour
- Acorn BBC/Electron: 8-colour; Archimedes: 64 of 16.7M
- GBC/GBA: 15-bit 32768; SNES: 15-bit sample; NES PPU: 64 entries
- MSX2 V9938: 512-colour (same scale as Atari ST)

### Build 282 — Picture → Render As
- ASCII art (brightness→character ramp), ANSI block art (▀ half-blocks 16col), PETSCII (C64 2×2 quad blocks), Teletext (2×3 mosaic 8col)
- All offer text/binary export (.txt, .ans, .prg, .tti)

### Build 281 — ZX80 + ZX81 added
- `zx80`: B&W 2-colour palette, hard threshold constraint, 256×192 canvas preset
- `zx81`: B&W 2-colour palette, Bayer dither (WRX mode), menu label clarified

### Build 280 — New platform palettes
- NES, Game Boy (green + grey pocket), Mega Drive, SAM Coupé (128col), MSX2, PC Engine, Apple II Lo/Hi-Res, BBC Micro

### Build 279 — Palette corrections
- Amiga OCS: corrected (was greyscale ramp); Amstrad CPC: correct 27-colour 3×3×3 grid; Atari ST: correct midtones; Plus/4: correct TED chip colours

### Build 278 — Standalone repo synced; drop-in folder structure
- `X-Seti/Deluxe-Paint-Clone---Img-Factory` updated to Build 292; README updated with full feature list; header updated to reflect standalone/drop-in usage

#this belongs in root /ChangeLog.md - Version: 34

## April 2026 — DP5 Workshop: full paint editor suite, imgfactory integration

### DP5 Workshop — standalone repo
- `X-Seti/Deluxe-Paint-Clone---Img-Factory` created as a separate MIT-licensed repository
- Contains `dp5_workshop.py`, `README.md`, `TODO.md`, `LICENSE`
- Usable standalone (`python3 dp5_workshop.py`) or embedded in any PyQt6 app
- Synced from `apps/components/DP5_Workshop/dp5_workshop.py`

### Build 248 — Revert toolbar changes, Paint Edit in right panel, TXD → DP5
- `gui_layout_custom.py`: reverted — removed misplaced Load/Save/Import/Export/Undo/PaintEdit from main IMG Factory toolbar
- `gui_layout.py`: **Paint Edit** added to Editing Options right panel (after Dff Edit), calls `open_dp5_workshop_docked()`
- `txd_workshop.py`: `_open_paint_editor()` v4 — replaced old `dp5_paint_editor.py` with full `DP5Workshop`
  - Opens as modal QDialog, pre-loads selected texture RGBA into canvas, auto-fits zoom
  - **Apply to Texture** writes edited RGBA bytes back into texture dict and marks TXD modified

### Build 247 — DP5 icon redesign + SVG icons on all toolbar/gadget buttons
- `get_dp5_workshop_icon()` v2: solid filled palette body, bold outline circles, thick brush stroke — readable at 16px+
- `get_clear_canvas_icon()`: bold X on canvas rect — used on CLR gadget button
- `get_brushes_icon()`: three brush shapes — used on Brushes toolbar button
- All `dp5_workshop.py` toolbar buttons now carry SVG icons:
  - Load=`open_icon`, Save=`save_icon`, Import=`import_icon`, Export=`export_icon`, Undo=`undo_icon`, Brushes=`get_brushes_icon`
  - UNDO gadget = `undo_icon`, CLR gadget = `get_clear_canvas_icon`
- `icon_color` now defined in `_create_right_panel` (was missing, causing gadget icon errors)

### Build 246c — Window/app icon in taskbar and alt-tab
- `DP5Workshop.__init__`: `setWindowIcon(get_dp5_workshop_icon(64))`
- `open_dp5_workshop()`: sets icon on standalone window
- `__main__`: `setApplicationName("DP5 Workshop")`, `setOrganizationName("X-Seti")`, `app.setWindowIcon()` — replaces python3/X in taskbar with DP5 palette icon

### Build 246b — Toolbar reorder
- Layout: `[Settings*] ←title→ [Load][Save][Import][Export][Undo] [Brushes] [Theme] [_][□][×]*`
- Settings and window chrome visible only in standalone mode
- Import/Export tooltips note older format support (IFF, BMP)

### Build 246a — Fix `_activate_stamp_mode` missing
- `_on_brush_mgr_selected` had orphaned `_activate_stamp_mode` body merged into it as a string literal
- Restored as proper method: selects `TOOL_STAMP` and sets status bar message

### Build 246 — DP5 Workshop fully integrated into IMG Factory
- `imgfactory.py`: `open_dp5_workshop_docked()` — same pattern as AI/TXD/COL/Model workshops
  - Finds existing tab, creates QWidget container, adds tab with DP5 icon, registers in tool taskbar
  - `open_dp5_workshop_standalone()` convenience wrapper
  - Both accept optional `file_path` to auto-load an image on open
- `gui_layout_custom.py`: `[Paint Edit]` button with DP5 icon in toolbar; left-click = docked, right-click = standalone; `_show_paint_context_menu()`; `dp5` key in tool routing dict and context menu branch
- `imgfactory_svg_icons.py`: `get_dp5_workshop_icon()` — paint palette SVG, attached as `SVGIconFactory.dp5_workshop_icon`
- `dp5_workshop.py`: `_import_bitmap_path(path)` for imgfactory docked call; `BrushManager` floating panel; `_toggle_brush_manager()`; toolbar rebuilt with file action buttons; DP5 palette icon in title

### Build 245 — Stamp mode, brush thumbnail, moveable floating objects
- `TOOL_STAMP`: click anywhere to place copy buffer — ghost preview follows cursor at 55% opacity
- `BrushThumbnail` widget (right of FG/BG swatch): checkerboard background, shows copy buffer preview, cyan active border, click = stamp mode, right-click = clear
- After Ctrl+X / Ctrl+C thumbnail updates automatically; Ctrl+V enters stamp mode instead of dropping at centre
- `_activate_stamp_mode()`, `_clear_brush()`, `_sync_brush_thumb()` wired throughout
- Escape exits stamp mode back to Select tool

### Build 244 — SVG icon lookup in `_make_tool_icon`
- `_SVG_MAP` dict maps shape keys → `SVGIconFactory.dp_*_icon()` method names
- When `ICONS_AVAILABLE` and the shape has an entry, calls the SVG method with tile background
- Falls back to QPainter renderer for shapes not yet in the map
- Currently mapped: pencil, eraser, fill, spray, picker, line, zoom

### Build 243 — Right-click fill toggle for shape tools
- `SHAPE_FILL_PAIRS`: rect/circle/triangle/polygon/star/lasso each have outline + filled variants
- Right-click the button toggles outline ↔ filled; icon updates immediately; tooltip shows current mode
- `ShapeToolButton` subclass intercepts right-click at Qt event level (no menu flash)
- `_shape_fill_state` dict tracks each shape's current mode; `_toggle_shape_fill()` updates icon + canvas tool live
- `TOOL_FILLED_TRIANGLE`, `TOOL_FILLED_POLYGON`, `TOOL_FILLED_STAR`, `TOOL_FILLED_LASSO` added
- Lasso fill: on release, draws outline then flood-fills from centroid

### Build 242 — Move tool as floating object + arrow key nudge
- `TOOL_MOVE` with copy buffer → auto-floats buffer at existing position
- Arrow keys: float active → nudge 1px (Shift = 10px); no float → scroll viewport
- Enter/Return stamps float permanently and clears buffer
- `nudge_float(dx, dy)` canvas helper
- Spacebar + drag = temporary canvas pan with any tool (ClosedHandCursor feedback)
- `TOOL_MOVE` removed from gadget bar (pan is middle-mouse + spacebar)

### Build 241 — Zoom-to-cursor + scrollable canvas (architecture overhaul)
- `DP5Canvas.sizeHint()` returns `tex_w × zoom, tex_h × zoom` — scroll area knows actual content size
- `setSizePolicy(Fixed, Fixed)` + `setWidgetResizable(False)` — canvas drives its own size
- `setAlignment(AlignCenter)` — canvas centred when smaller than viewport
- `paintEvent` draws at `(0,0)` — no more manual `self.offset` subtraction
- `_widget_to_tex` / `_tex_to_widget` simplified — no offset arithmetic
- `_set_zoom(z, anchor_widget_pos)` — resizes canvas, adjusts scrollbars to keep anchor fixed: `ratio = z/old_z; new_scroll = (old_scroll + anchor) * ratio - anchor`
- `wheelEvent` passes mouse position mapped to scroll area viewport as anchor
- Pan via `_scroll_by(dx, dy)` → scrollbar setValue (middle-mouse and spacebar)
- `_get_scroll_area()` walks parent chain to find containing QScrollArea

### Build 240 — Moveable selection with paste-as-you-go
- Committed selection: click inside → `_lift_selection()` (copies pixels, clears source, sets `_sel_floating=True`)
- Drag moves `_sel_float_pos`; release keeps float active (re-draggable)
- Float renders at 85% opacity with yellow dashed border tracking mouse
- Click outside → `_stamp_selection(keep_floating=False)` stamps permanently
- Escape while floating → `cancel_sel_move()` restores `_sel_float_orig` backup (full canvas backup before lift)
- `_point_in_sel_rect()`, `_lift_selection()`, `_stamp_selection()`, `cancel_sel_move()` canvas helpers
- `TOOL_SELECT` in `mousePressEvent`: detects click inside vs outside committed selection

### Builds 233–239 — DP5 Workshop core construction
- Single-file merge: DP5Canvas, PaletteGrid, FGBGSwatch, ColorPickerWidget, ColorPalPresetsMixin, DP5Settings, DP5SettingsDialog, DP5Workshop
- 19 tools: pencil, eraser, fill, spray, picker, curve, line, rect, circle, triangle, polygon, star, select, lasso, zoom, text, stamp (+ filled variants)
- `_make_tool_icon()`: normalised 48-unit QPainter icons with dark tile + white silhouette; active = inverted
- Adaptive column gadget bar (2/3/4 cols, auto from icon size); `_rebuild_right_panel()` via QSplitter.replaceWidget
- DP5Settings JSON at `~/.config/imgfactory/dp5_workshop.json`
- Retro palettes: Amiga OCS/AGA/AGA-WB, C64, ZX Spectrum, Amstrad CPC, Atari 800/2600, ULA Plus
- COL1/COL2/COL3 binary ops, Bézier curve (click-to-add control points, dbl-click commit), polygon (click vertices, dbl-click close+fill), text placement (QPainter render to canvas), brush size slider, snap-to-grid
- IFF ILBM export, PIL-based transforms (flip, rotate, scale, invert, brighten/darken)
- Zoom: Ctrl+scroll, click-zoom tool, menu presets 0.05×–16×
- Selection: marquee, lasso, cut/copy/paste, select-all, deselect; Ctrl+A/X/C/V/Z/Y


## March–April 2026 — TXD GTA3/VC fixes, COL ops, log dedup

### Build 180 — Fix PAL8/PAL4 pixel data offset (4-byte size prefix)
- **Root cause**: GTA3/VC TXD PAL8 layout is `palette(1024 raw) + pixel_size(4) + pixels(w*h)`
- DragonFF `read_palette()` reads palette raw with no prefix; `read_pixels()` always reads a 4-byte size prefix first
- Our code set `has_data_size_field=False` for GTA3/VC non-DXT, so `expected = 1024 + w*h` — no room for the pixel prefix
- `pix_data = level_data[1024:]` landed on the size field bytes `[0x00,0x10,0x00,0x00]`, treating them as pixel indices 0,16,0,0 — shifting every row by 4 pixels
- Fix: `expected = pal_size + 4 + pixel_data_size`; `pix_data = level_data[pal_size + 4:]`
- Verified against all 110 PAL8 textures in `generic.txd` — every one has `prefix == w*h`

### Build 179 — Align PAL4/PAL8 alpha with DragonFF txd.py
- **PAL4 palette size**: DragonFF `read_palette()` uses 64 bytes when `depth==4`, 128 bytes otherwise — we always used 64
- **PAL8/PAL4 alpha forcing**: DragonFF calls `pal8_noalpha()` (force alpha=255) when `has_alpha()==False`, which triggers for `RASTER_888`, `RASTER_565`, `RASTER_555`, `RASTER_LUM` pixel types (bits 8–11 of `raster_format_flags`)
- Old code only forced opaque for `palette_entry_fmt=='RGB888'`; now checks `raster_format_flags & 0x0F00` against no-alpha type set `{0x0600, 0x0200, 0x0A00, 0x0400}`
- Generic.txd `carlites64` has `raster_flags=0x2600` → pixel_type `0x0600` (RGB888) → `force_opaque=True` ✓

### Build 178 — Fix GTA3/VC PAL8+PAL4 wrong colours (BGRA vs RGBA)
- **Root cause confirmed** via `generic.txd` `carlites64`: GTA3/VC TXDs store palette entries as **RGBA**, not BGRA
- SA TXDs (`>= 0x1803FFFF`) store palettes as **BGRA** — our pre-existing B↔R swap was correct for SA only
- `carlites64` palette[0] stored bytes: `48,24,8,255`
  - Before fix: output `R=8, G=24, B=48` → cold blue (wrong)
  - After fix:  output `R=48, G=24, B=8` → warm brown (correct)
- Fix: `tex['palette_is_bgra'] = is_sa_plus` during header parse; `_decompress_uncompressed` v7 adds `palette_is_bgra` param and branches on it for both PAL8 and PAL4 decode paths
- DragonFF never swaps (outputs BGRA to Blender which handles it); our fix is more precise

### Build 177 — Fix duplicate timestamps in activity log
- `img_debugger._write()` formats lines as `[HH:MM:SS] LEVEL message` then calls `log_message()`
- `gui_layout.log_message()` prepended another `[HH:MM:SS]` unconditionally → double-stamped output
- Fix: `re.match(r'^\[\d{2}:\d{2}:\d{2}\]', message)` — skip adding timestamp if already present

### Build 176 — ChangeLog v31
- Documented Builds 162–175

## March–April 2026 — COL parser overhaul, material paint, writer, IDE ops

### Build 175 — Select All, Invert, Sort, Pin, IDE ops, multi-delete
- **Ctrl+A**: Select All entries in active list
- **Ctrl+I**: Invert selection (QItemSelection toggle)
- **Sort menu** (right-click → Sort…): by name A→Z, version, faces/boxes/spheres/vertices descending
- **Pin / protect** (right-click → 📌 Pin): marks models as edit-locked, tracked in `_pinned_models` set
- **IDE Operations** submenu (right-click):
  - Import matched by IDE — parses `objs/tobj/anim` sections, highlights matching models
  - Export matched by IDE — writes IDE-referenced models to new .col archive
  - Remove unreferenced by IDE — deletes models not in IDE (archive cleanup)
- **Multi-delete** (`_delete_selected_model` v2): uses `currentRow()` + `selectedRows()` on visible list, deletes all selected from highest index down

### Build 174 — Fix selection, multi-select, IMG Factory COL fallback
- `_get_selected_model` v4: uses `currentRow()` (reliable with custom delegates) on **visible** list only; hidden list may have stale state
- Both `collision_list` and `col_compact_list` changed to `ExtendedSelection` — Ctrl+click, Shift+click now work
- Export reads all `selectedRows()` + `currentRow()` from visible list
- `_open_col_entry_smart()` in `imgfactory.py`: double-clicking `.col` in IMG file list tries COL Workshop first; falls back to inline QDialog showing model table (name, version, sphere/box/vertex/face/shadow counts) if COL Workshop not installed

### Build 173 — COL binary writer + working Import/Extract buttons
- **New file**: `apps/methods/col_workshop_writer.py` — serialises `COLModel` → binary .col
  - `model_to_bytes()`, `models_to_bytes()`, `save_col_file()`
  - Mirrors DragonFF `__write_col/__write_col_new` exactly
  - COL1: sequential count+data blocks with skip-4 between spheres and boxes
  - COL2/3: 36-byte `<HHHBxIIIIIII>` header, data blocks without count prefix, int16 fixed-point vertex compression, offsets as `(file_pos - 4) - start_offset`
  - Round-trip verified: 154-byte COL2 blob writes bit-identically
- **Import button** (`_import_col_data` v2): open .col files, append all models to current archive
- **Extract button** (`_export_col_data` v2): single → SaveDialog; multi/none → FolderDialog, each model as `modelname.col` with `_N` suffix for duplicates

### Build 172 — Fix COL2/3 multi-model archive advance
- `parse_model` was returning mid-parse offset for COL2/3 (data blocks read by jumping, not linearly)
- Loader used this wrong offset and jumped into the middle of the next model's data
- Fix: return `start_offset + header.size + 8` — the header-declared next model position (DragonFF: `pos + file_size + 8`)

### Build 171 — Fix COL2/3 SA parsing — 4 bugs from DragonFF reference
All SA COL2/3 files were silently failing. Root causes vs DragonFF `__read_new_col`:
1. **Wrong block_base**: was `start_offset + 8`; correct is `start_offset` (fourcc position). Stored offsets are `(file_pos - 4) - start_offset`, `data_at(off) = start_offset + off + 4`
2. **Missing flags field**: was reading `<HHHH>` (4 uint16) then 9 offsets; correct is `<HHHBxIIIIIII>` — sphere/box/face counts + line_count(B) + pad + flags(I) + 6 offsets
3. **Wrong offset order**: had `cones_off` between boxes and verts; DragonFF order is `spheres_off, boxes_off, lines_off, verts_off, faces_off, tri_off`
4. **Wrong vertex count method**: used `(faces_off - verts_off) / 6`; DragonFF derives from face indices: `max(a, b, c) + 1` across all faces

### Build 170 — Fix paint selection + cursor + drag-select (3 issues)
- `_get_selected_model` (initial attempt): tries both list widgets using row as index
- Default cursor changed from `OpenHandCursor` to `ArrowCursor` so pointer tip is precise during face selection
- Pan retains `ClosedHandCursor`; paint mode uses `CrossCursor`
- `_drag_selecting` flag: LMB held after clicking a face → `_pick_face()` called on every `mouseMoveEvent` → brush-style add to selection; in paint mode also paints each passed face

### Build 169 — Fix `_get_selected_model` wrong list lookup
- `col_compact_list` stores no `UserRole` — row index IS model index
- `collision_list` stores `UserRole` on col 0, not col 1
- Both paths now use row number directly, matching `_select_model_by_row`

### Build 168 — COL viewport face picking + material paint mode
- `_pick_face()`: centroid-based hit test, 20px pick radius; face loop uses `enumerate`
- Click face → selects it (yellow highlight); Ctrl+click multi-select; Escape deselects
- Material paint mode (`_open_paint_editor`): searchable picker of all 179 SA / 35 VC materials with group colour swatches; enter paint mode → crosshair cursor, HUD banner shows current material + `[Esc to exit]`; click/drag faces to paint; Escape exits; paint button shows 🔴 Exit Paint while active
- Viewport material colours: upgraded from 14-entry hardcoded dict to full `col_materials.py` group palette; auto-detects SA vs VC from COL version

### Build 167 — Rewrite `col_workshop_loader.py` — 6 bugs fixed
1. `_load_multi_model_archive()`: dead code referencing undefined `signatures` variable — removed
2. `is_multi_model()`: called `is_multi_model_archive()` as unbound function with no args — now `len(models) > 1`
3. Three divergent load paths (`load`, `load_from_file`, `load_from_data`) — all now funnel through `_load_bytes()` → `_parse_all_models()`
4. Missing `import struct` at module level
5. `get_info()` / `validate()`: inconsistent `model.name` access — unified to shortcut
6. `_parse_all_models` offset advance: was `max(parsed, next)` risking model skips — uses `parsed_end` when it advances, `next_offset` as fallback

### Build 166 — Fix COL1 parse order: skip-4 must follow sphere DATA not box data
- Build 163 moved the skip-4 to the right concept but wrong position — between boxes and vertices
- DragonFF `__read_legacy_col` places skip-4 **after sphere data, before `num_boxes`**
- Correct COL1 order: `num_spheres → spheres[] → skip4 → num_boxes → boxes[] → num_verts → verts[] → num_faces → faces[]`
- Fixed in both `parse_model()` and `parse_col1_model()`
- Verified with synthetic COL1: S=0 B=1 V=3 F=1 parses correctly

### Build 165 — Fix PAL4 nibble order + DXT5 alpha interpolation (TXD)
- **PAL4 decoder** (`_decompress_uncompressed`): nibble order was reversed — low nibble decoded first, swapping every pixel pair. High nibble = first pixel, low = second. Matches DragonFF: `idx1, idx2 = (i >> 4) & 0xf, i & 0xf`. Fixes shifted/scrambled PAL4 textures (GTA III era)
- **DXT5 alpha decoder**: interpolation uses `round()` with fractional weights matching DragonFF `bc3`; both `a0>a1` (6 intermediates) and `a0<=a1` (4 intermediates + 0/255) fixed
- **DXT5 alpha encoder** (`_encode_alpha_block`): was building wrong number of intermediates (5 or 3 instead of 6 or 4) causing encoder/decoder mismatch on exported textures

### Build 164 — Mesh editor: replace stale material dicts with `col_materials.py`
- Remove hardcoded `SURFACE_MATERIALS` (35 wrong entries) and `MATERIAL_COLORS`
- Import `col_materials`: `get_material_name`, `get_materials_for_version`, group colour cache
- Game version selector (SA / VC+GTA3) auto-detected from COL version on open
- `_refresh_material_combo()`: rebuilds Add Face combo (179 SA or 35 VC entries)
- `_on_game_changed()`: switches game, refreshes combo + face table + viewport
- Viewport face colours driven by group colour map (14 groups)

### Build 163 — Fix 4 COL1 parser bugs + add `col_materials.py`
Parser fixes verified against DragonFF:
- COL1 `parse_model`: removed bogus facegroups block, correct skip-4 after spheres
- `parse_boxes_alt`: COL1 box size was 32 bytes, correct is 28 (`VVS` = 12+12+4); surface reading fixed
- `parse_faces_alt`: COL1 faces read as uint16 (wrong), fixed to uint32×3 + surface = 16 bytes (`IIIS`)
- `COLBounds` dataclass: field defaults added so `COLBounds()` works

**New file**: `apps/methods/col_materials.py`
- Full SA material table (179 materials, 0–178 + vehicle presets)
- Full VC/GTA3 material table (35 materials + vehicle presets)
- Group colour map (14 groups with hex colours for viewport)
- API: `get_material_name/colour/group/qcolor`, `get_materials_for_version`, `get_vehicle_presets`, `material_id_from_name`

### Build 162 — Sync repos + ChangeLog v30
- Col-Workshop and Txd-Workshop repos synced to Build 161

### Duplicate log line bug (pending fix)
- `img_debugger._write()` formats `[HH:MM:SS] LEVEL message` then calls `log_message(line)`
- `gui_layout.log_message()` (line 2736) prepends another `[HH:MM:SS]` before appending to QTextEdit
- Results in double-stamped lines: `[18:23:50] [18:23:50] DEBUG Populating...`
- Fix: check if message already starts with `[DD:DD:DD]` before prepending timestamp

## March 2026 — COL Workshop list views, parser fixes, repo sync

### Build 161 — Fix viewport not rendering on model click
- `open_col_file` called `_on_collision_selected()` which read from
  hidden detail table (always empty) — now calls `_select_model_by_row(0)`
- `set_current_model` resets pan/zoom so each model is centred on load

### Build 160 — Three bugs fixed
- Bug 1: `table.setVisible(True)` NoneType crash in colour_ui_for_loaded_img
- Bug 2: `open_col_editor(entry)` — method lacked entry param, fixed
- Bug 3: COL2/3 parser rewritten with correct offset-table layout:
    counts: num_spheres(u16) num_boxes(u16) num_faces(u16) num_lines(u16)
    offsets: 9 x uint32 relative to block_base
    Previously read as COL1 sequential uint32 — completely wrong

### Build 159 — Fix preview not updating on model click (3 compounding bugs)
- Compact list read selection from hidden detail table → empty
- Model index read from col 1 (version string) not col 0 (model index)
- Thumbnail spin set DecorationRole on text cell (no longer a pixmap)
- Fix: unified `_select_model_by_row(row)` for both list handlers

### Build 158 — Remove 200-model hard cap in COL loader
- Hardcoded `if model_count >= 200: break` in col_workshop_loader.py
- generics.col has 1146 models — 946 were silently truncated

### Build 157 — Fix Type vs Version columns (were identical)
- Type = fourcc decoded: COLL / COL2 / COL3 / COL4
- Version = game target: GTA III/VC / SA PS2 / SA PC/Xbox / SA (unused)

### Build 156 — Detail table: SVG icons on non-zero counts
- Spheres/Boxes/Vertices/Faces show 14px SVG icon when count > 0
- Built once per populate from SVGIconFactory, theme-colour aware

### Build 155 — Detail table: 8 proper columns, no thumbnail
- Columns: Model Name, Type, Version, Size, Spheres, Boxes, Vertices, Faces
- Row height 22px, model index in col 0 UserRole

### Build 154 — [=] compact view: COLCompactDelegate
- Custom QStyledItemDelegate draws each row directly
- Name | COL type badge (colour-coded) | 4 inline icon badges
- No thumbnail, single column, 38px row height

### Build 153 — Compact list stats single-row layout
- Name + version left, 4 icon badges right, all on one horizontal row

### Build 152 — Thumbnail right-click: view axis menu
- Both lists: "Thumbnail View" submenu — Top/Front/Side/Iso/Bottom/Back
- _set_thumbnail_view regenerates all thumbs at new angle instantly

### Build 151 — Fix model selection: unified _select_model_by_row
- Both _on_compact_col_selected and _on_collision_selected delegate to it
- Accesses models[] by row index directly, no table dependency

### Build 150 — Debug build (box/sphere counts on select)

### Build 149 — Fix COL Workshop startup crash
- preview_widget not yet created when icon panel connects buttons
- Fix: lambdas so lookup happens at click time

### Build 148 — COL viewport: proper box/sphere/bounds rendering + render modes
- Boxes: 8 corners projected, 12 AABB edges (was invisible 2D rect)
- Spheres: 3 projected rings, 48-segment polylines each
- Bounds AABB: dashed purple, bounding sphere: dotted purple
- Grid extent includes all geometry types
- Render modes: Wireframe/Semi/Solid — V key, right-click, switch btn
- Left nav buttons all wired: flip, rotate, copy, delete, duplicate, create

### Build 147 — Full COL mesh editing
- Click-to-select in viewport (point-in-triangle + 8px vert radius)
- Ctrl+click multi-select, _proj_cache for hit-testing
- Keyboard: Del, Ctrl+A, Ctrl+Z, Ctrl+D
- Flip Face(s): swap B↔C reverses winding
- Select Connected: BFS flood-fill along shared verts
- Merge Close Vertices: weld + remap + remove degenerate faces

### Build 146 — Thumbnail view axis: right-click menu on both lists

### Build 145 — Full COL editing: boxes/spheres/bounds + gizmo fixes
- Gizmo translate/rotate moves ALL geometry
- Mesh Editor: 4 tabs — Mesh, Boxes, Spheres, Bounds
- Recalculate Bounds from geometry button

### Build 144 — ChangeLog v29


## March 2026 — COL Mesh Editor, 3D viewport, gizmo system

### Build 143 — COL3DViewport fully self-contained
- `paintEvent` now draws everything directly using `self._yaw/pitch/zoom/pan`
- No dependency on `_find_workshop()` or `_paint_model_onto` — removes silent
  failure mode where the workshop reference was missing and the view appeared frozen
- Draws grid, mesh, boxes, spheres, gizmo, HUD all in one method
- Right-drag / middle-drag = rotate, left-drag = pan, scroll = zoom now reliable

### Build 142 — Middle mouse rotates scene
- Middle-drag: pan → rotate (matches right-drag)
- Left-drag remains pan only

### Build 141 — Fix zoom not affecting mesh
- `_paint_model_onto` was calling `_draw_col_model()` which recomputes its own
  `scale` from bounds, ignoring `_zoom` — mesh was fixed-size while grid/gizmo zoomed
- Fix: geometry now drawn inline via `to_screen()` (includes zoom + pan)

### Build 140 — Fix COL viewport: full 3D interaction
- Root cause of locked view: `_draw_col_model` used `_project_model_2d` which
  computed its own origin ignoring pan/zoom — grid and geometry in different spaces
- `COL3DViewport` v2 rewritten as fully self-contained:
  `_proj(x,y,z)`, `_get_scale_origin()`, `_to_screen()` — no workshop dependency
- Right-drag: free rotate (yaw + pitch), scroll: zoom, left/middle: pan
- `_paint_model_onto` v4 uses `vp._get_scale_origin()/_proj()` when available

### Build 139 — World-space gizmo at model centre, translate + rotate modes
- Gizmo moved from bottom-left corner to model centroid in 3D world space
- Translate mode (G key): coloured arrows along X/Y/Z, drag to move vertices
- Rotate mode (R key): projected ellipse rings, drag to spin vertices around axis
- Toggle button top-right of viewport, right-click menu, G/R keyboard shortcuts
- Depth-sorted axes (nearer axis draws on top)

### Build 138 — XYZ gizmo + reference grid
- Reference grid: XY plane (Z=0), auto-sized to model extent, behind geometry
- XYZ gizmo (bottom-left corner): red X, green Y, blue Z arrows with arrowheads
- Both in `_paint_model_onto` and `COLMeshEditorViewport`

### Build 137 — COL Mesh Editor with full undo
- New file: `apps/components/Col_Editor/col_mesh_editor.py`
- `COLMeshEditorViewport`: mini 2D preview with selection highlight
- `COLMeshEditor` dialog: face table, vertex table, add/delete/move operations
- Add face: set A/B/C vertex indices + surface material (71 GTA materials)
- Delete face(s): multi-select; delete vertex: remaps face indices automatically
- Remove orphan vertices; local 50-step undo stack; Apply writes to COLFile
- `_push_undo` / `_undo_last_action` v2 on COLWorkshop (deep-copy model)
- Surface Edit button now opens COLMeshEditor (was "coming soon")

### Build 136 — Fix all missing connected methods across codebase
- Full scan: all 221 files clean, no missing methods, no syntax errors
- `imgfactory.py`: `rebuild_img/fast_rebuild/quick_rebuild/safe_rebuild` delegate
  to `apps/core/rebuild.py`; `rebuild_all_img` placeholder; `toggle_debug_mode`
- `gta_file_editors.py` (`IDEFileEditor`): `reload_file/save_file/find_text` real
  implementations; 6 pass stubs
- `Map_Workshop.py` (`MainGUI`): 64 pass stubs for TXD-style methods
- `gui_layout_custom.py`, `gui_menu.py`, `tear_off.py`, `app_settings_system.py`,
  `gui_template.py`: stubs added


## March 2026 — COL Workshop viewport, panel collapse, TXD button layout

### Build 135 — COL Workshop: compact list as default view
- Middle panel now starts in compact thumbnail view (was detail table)
- `_col_view_mode` initialised to `'detail'`, compact list visible, detail table hidden
- `open_col_file` populates both lists on load; selects first row in active view
- `[T]` / `[=]` button toggles between views as before

### Build 134 — COL viewport middle-mouse pan + thumbnail spin + compact settings
- COL3DViewport: middle-mouse drag pans the view on any axis (same as left-drag)
- Thumbnail spin: selecting a model with geometry starts a 20fps QTimer
  rotating its list thumbnail on a random slow axis (yaw 0.8–1.4°/frame,
  pitch rocks ±35°, stops for bounds-only models)
- IMG Factory Settings → Interface tab v2: compact 2–3 items per row
  (H+V spacing on one row; font+size+bold+italic on one row;
  tab height+width on row 1, style+content+position on row 2)

### Build 133 — Fix COL Workshop preview rendering
- COL3DViewport.paintEvent called `_paint_model_onto` which didn't exist
- Added `_paint_model_onto` to COLWorkshop: applies zoom/pan via painter
  transform, filters geometry by visibility flags, draws HUD in screen space
- `preview_widget._workshop_ref = self` set at creation — direct reference
  instead of unreliable parent-chain walk when docked in IMG Factory
- QSlider and Qt added to imgfactory_ui_settings imports (settings crash fix)

### Build 132 — Fix IMG Factory settings dialog crash
- `QSlider` and `Qt` missing from imgfactory_ui_settings.py imports

### Build 131 — Fix TXD Workshop missing method aliases
- 14 aliases + 4 stubs for methods connected but never defined
  (copy/delete/duplicate/paste_texture, export variants, undo, save-as, refresh)

### Build 130 — COL Workshop: restore clean panel methods, proper show/hide collapse
- Restored `_create_transform_icon_panel/text_panel/_create_right_panel`
  from Build 116 (were broken by earlier refactoring)
- Bottom panel: build both text-row and icon-row at startup, show/hide on resize
  (no more `_create_merged_icons_line` / `_rebuild_bottom_panel` that crashed)
- Side panels: `_transform_icon_panel_ref` stored, starts hidden; text panel visible
- `_update_transform_text_panel_visibility` v2: reads threshold from settings,
  toggles all four containers (side icon, side text, bottom text, bottom icon)

### Build 129 — Panel collapse threshold settings slider + both workshops
- IMG Factory Settings → Interface tab: Workshop Panel Collapse group
  with slider 200–900px (default 550), saved to `panel_collapse_threshold`
- `get_collapse_threshold(main_window)` helper in imgfactory_ui_settings
- Both TXD and COL workshops read threshold from settings
- TXD: collapsing also triggers `_update_all_buttons()` for bottom buttons
- COL: bottom buttons rebuilt as icon row when narrow

### Build 128 — TXD panel collapse threshold 550px
- Text panel only shows when right panel ≥ 550px (was 230px — too tight)
- Preview gets ~90% of space in normal use

### Build 127 — TXD Workshop buttons: centred text, icon-only collapse
- Button text centred (removed left-align override)
- Text panel widened to 170px; collapse threshold 230px
- Visibility method v3: measures `_right_panel_ref.width()` directly

### Build 126 — Fix filter_icon in SVGIconFactory
- `filter_icon` used `_svg_to_icon` (doesn't exist); changed to `_create_icon`

### Build 125 — Add filter_icon to SVGIconFactory
- New `filter_icon` (sliders/EQ icon) for Filters button in TXD text panel

### Build 124 — Fix COL Workshop load crash (QWidget viewport)
- COL3DViewport was still the old QLabel version — replaced with QWidget
  implementing zoom_in/zoom_out/fit_to_window/pan/paintEvent/wheelEvent

### Build 123 — TXD Workshop text panel: icon+text buttons, auto-swap
- Text panel buttons gain icons (left-aligned); never shown simultaneously
  with icon strip — threshold 550px drives which panel is visible
- _create_transform_text_panel v13

### Build 122 — Roll back TXD Workshop to Build 73 + safe splitter collapse
- TXD panels were broken by Build 120; restored to last known-good state
- Re-applied only: splitter ref, splitterMoved signal, collapse methods

### Build 121 — Fix COL Workshop load crash (missing method aliases)
- 25 aliases + 10 stubs for methods connected but never implemented
  (_saveall_file, _save_col_file, _open_col_file, export variants, etc.)

### Build 120 — TXD+COL auto-collapse text panel on splitter drag
- `self._main_splitter` stored; `splitterMoved` connected
- `_on_splitter_moved` → `_update_transform_text_panel_visibility`
- Collapses text panel when right panel < 600px

### Build 119 — COL Workshop: rotate/flip views, proper viewport, all buttons wired
- COL3DViewport replaced with QWidget + paintEvent (zoom/pan/rotate)
- Left-drag=pan, right-drag=free rotate, wheel=zoom, context menu presets
- `_create_transform_icon_panel` v13: all buttons wired at creation
- Bottom panel text+icon buttons connected
- Resize behaviour: text panel hides when workshop width < 700px

### Build 118 — COL Workshop: rotate/flip buttons + lazy thumbnails
- Rotate CW/CCW cycles through XY/XZ/YZ projection planes
- Flip H/V mirror the view
- `_populate_collision_list` v5: >100 models use placeholder thumbnails,
  render on first selection


## March 2026 — COL Workshop rendering, parser RE, routing fixes

### Build 116 — COL Workshop: fix thumbnail/preview renderer + COL routing
- `col_workshop.py`: renderer now supports both `COLVertex.x/y/z` (col_workshop_classes)
  and `COLVertex.position.x` (col_core_classes) — was always hitting AttributeError
- Face drawing: support `a/b/c` fields as well as `vertex_indices` tuple on COLFace
- Box/sphere drawing: dual-attribute support for both class hierarchies
- `open.py` `_load_col_file` v5: all COL open paths now call `open_col_workshop()`
  so `.col` files always open with the full Workshop UI, not a blank table tab

### Build 115 — Fix COL open showing blank tab
- Unified file dialog and `open_col_workshop_docked` now call `open_col_workshop()`
  instead of `_load_col_file_in_new_tab()` — full Workshop UI always shown

### Build 114 — Fix double COL tab + "Send to Col Workshop" context menu
- `_load_col_file_in_new_tab` v4: parse COL first, create exactly ONE tab
- Tab right-click → "Send to Col Workshop" for COL tabs
- Deduplicates: switches to existing workshop tab if already open

### Build 113 — COL parser fully verified against special.col + CollEditor2 RE
- `parse_model` v3: correct interleaved layout
  (n_sph→spheres→n_box→boxes→n_fg→facegroups→n_vert→verts→n_face→faces)
- `parse_spheres` v3: 20 bytes all versions (center+radius+surface+piece+pad)
- `parse_faces` COL1: 16 bytes (uint32 x3 + mat + light + pad)
- Fix Vector3/COLMaterial import; fix COLSphere construction
- All 5 models in special.col parse correctly
- `docs/ref_db/col_format_analysis.md`: complete verified COL1 struct layout

### Build 112 — COL Workshop: use _populate_collision_list + real thumbnails
- `open_col_file` calls `_populate_collision_list()` (with thumbnails)
- Compact list `[T]` view also uses `_generate_collision_thumbnail()`

### Build 111 — COL Workshop: implement thumbnail + preview renderer
- `_generate_collision_thumbnail()`: 64×64 QPainter top-down projection
- `_render_collision_preview()`: full-size render with legend
- `_draw_col_model()`: shared renderer (mesh=green, boxes=yellow, spheres=cyan)
- `COL3DViewport` replaced with working 2D QLabel preview
- `VIEWPORT_AVAILABLE = True`


## March 16, 2026 (3) — PS2/LCS/VCS/iOS formats, COL Workshop integration, theme dialogs

### Build 62 — RW Reference dialog: theme-aware code boxes
**Updated**: apps/gui/gui_layout_custom.py

Colour variables now read from the app theme dict (`_tc`) first, with QPalette only as
last-resort fallback. `<code>` and `<pre>` boxes use `panel_filter` (e.g. `#ffe7e5`)
instead of `QPalette.AlternateBase` which returned dark system colours on custom themes.
Table `<td>` backgrounds use `bg_primary`, even rows use `panel_entries`, headers use
`button_normal`. Added `c_code` variable specifically for inline code boxes. Fonts
improved to Segoe UI/Arial. `apply_dialog_theme()` applied to the dialog frame.

---

### Build 61 — theme_utils.py v2: real theme colour keys
**New/Updated**: apps/core/theme_utils.py

Replaced `_dark_defaults()` (hardcoded `#1e1e1e` etc.) with `_default_colors()` using
the same keys as `app_settings_system.get_theme_colors()`: `bg_primary`, `panel_entries`,
`panel_filter`, `button_normal/hover/pressed`, `table_row_even/odd`, `selection_background`,
`text_primary` etc. `panel_entries` used for list/tree backgrounds, `panel_filter` for
input/filter backgrounds. Dark background in ScanDialog and themed dialogs eliminated.

---

### Build 60 — custom File menu parity + theme-aware dialogs
**Updated**: apps/gui/gui_menu_custom.py, apps/core/scan_img.py, apps/core/theme_utils.py,
apps/core/create.py, apps/core/img_merger.py, apps/core/img_split.py,
apps/core/rebuild_all.py, apps/core/extract.py, apps/core/gui_search.py

Custom hamburger menu (frameless/custom UI mode) was missing "Open COL in COL Workshop"
(`Ctrl+Shift+L`). Added with matching shortcut — both menu systems now have identical
File menu entries.

`apps/core/theme_utils.py` created as shared module with `get_theme_colors(widget)`,
`build_dialog_stylesheet(colors)`, and `apply_dialog_theme(dialog)`. Walks widget parent
chain to find `app_settings.get_theme_colors()`. `apply_dialog_theme(self)` added to:
`ScanResultsDialog`, `RecentScansDialog`, `NewIMGDialog`, `IMGMergeDialog`, `SplitDialog`,
`BatchRebuildDialog`, `ExtractDialog`, `ASearchDialog`.

---

### Build 59 — COL Workshop open integration
**Updated**: apps/components/Col_Editor/col_workshop.py, apps/gui/gui_layout.py,
apps/gui/gui_menu.py, apps/components/Img_Factory/imgfactory.py,
apps/components/Img_Factory/depends/comprehensive.py

Four ways to open a COL file in COL Workshop:

1. **Filelist right-click → "Open in COL Workshop"** — now extracts the actual entry
   bytes from the IMG to a temp file and opens directly (was ignoring the clicked row
   and using dir tree priority).
2. **File menu → "Open COL in COL Workshop..."** `Ctrl+Shift+L` — new item in both
   standard and custom File menus, opens a file dialog for standalone `.col` files.
3. **COL Workshop toolbar → "From IMG" button** — new button that shows a picker dialog
   listing all `.col` entries in the currently loaded IMG; double-click to load.
4. **Col Edit toolbar / taskbar COL button** — `edit_col_file` Priority 2 now extracts
   entry data to temp file instead of passing just the IMG path (browse mode).

Collision list right-click context menu — three TODO stubs implemented:
- **Rename Model** — `QInputDialog`, updates table, marks file modified
- **Export Model as COL** — saves single model as standalone `.col`
- **Replace with COL file** — loads external `.col`, picks model if multiple, swaps in

---

### Build 58 — iOS LCS/VCS LVZ support
**Updated**: apps/core/img_ps2_vcs.py, apps/methods/img_core_classes.py

iOS LVZ uses a completely different two-level DLRW tree vs PS2:
- Outer cells at 0x28: `[L1_blob_offset(4), float_LOD(4)]`
- Level-1 DLRW blocks per grid cell with sub_record_count
- L2 records (0x20 bytes): geometry ptr, sector_count, img_byte_offset, `0x57524C44` sentinel
- 8412 stream entries extracted from `commer.lvz`

`open_ios_lvz()` added. `_open_ps2()` now tries iOS parser first (strict DLRW sentinel),
falls back to PS2 parser. `VERSION_IOS_LVZ = 45` added.

No GAME.DTZ on iOS — uses standard `gta3.dir` + `gta3.img` (VERSION_1, already works).

---

### Build 58b — iOS disc layout, game_trees reference directory
**New**: apps/core/lcs_vcs_disc_layout.py (iOS_LCS entry), apps/game_trees/

`iOS_LCS` added to `DISC_LAYOUTS`: no DTZ, streaming in `Models/`, textures as individual
`.pvr` files in `Textures_PVR/`. `apps/game_trees/` created with:
- `ios_lcs_texture_mapping.csv` — 4549 PVR→TXD name mappings
- `tree_ios_lcs.txt` — full iOS LCS file tree
- `TODO_txd_workshop.md` — TXD Workshop iOS texture features TODO

---

### Build 57 — LCS/VCS disc layout reference
**New**: apps/core/lcs_vcs_disc_layout.py

Disc layout reference for LCS and VCS PS2 with helper functions:
- `find_disc_root(path)` — walks up from any file to find disc root and game type
- `find_game_dtz(disc_root, game)` — locates GAME.DTZ
- `find_cutscene_img(disc_root, game)` — finds CUTS.DIR+IMG (LCS) or MOCAPPS2 (VCS)

Key structural differences encoded:
- VCS: `GAME.DTZ` at disc root; streaming areas in root; `PS2/MOCAPPS2.DIR+IMG`; `.XTX` textures
- LCS: `CHK/PS2/GAME.DTZ`; streaming areas in `MODELS/`; `ANIM/CUTS.DIR+IMG`; `.CHK` textures

`CHK` added to `FileType` enum for LCS PS2 texture format. `_build_mocap_dir()` updated
to find correct companion file per game. `open_dtz()` uses `find_disc_root()` for LCS/VCS detection.

---

### Build 56 — GAME.DTZ v4: all four name sources working
**Updated**: apps/core/img_dtz.py, apps/methods/img_core_classes.py,
apps/components/Img_Factory/imgfactory.py

All four name sources now read directly from the decompressed GAME.DTZ blob:

1. **MDL** — `CBaseModelInfo.m_hashname` (CRC32) resolved via `lcs_vcs_names.py`
2. **TEX** — `CPool<TexListDef>.m_entries[i].m_name` (plain ASCII) at `texListPool` `blob[0x60]`
3. **COL** — `CPool<ColDef>.m_entries[i].m_name` at `colPool` `blob[0x68]`
4. **ANIM** — `CAnimBlock.m_name` array at `blob[0x323DD0]`, 48 bytes/entry, 90 streaming blocks

Source column (col 9) added — visible only for LVZ/DTZ versions, shows companion IMG file
and sector/byte offset. LVZ entries: `AREA.IMG @ 0xOFFSET`. DTZ entries: `GTA3PS2.IMG @ sector N`.

---

### Builds 41–55 — PS2/LCS/VCS format research and UI fixes

**Summary** (see session 5 transcript for full detail):

**UI fixes (Builds 41–45):**
- DAT button `_open_dat_browser` passes correct `target=widget`
- IMG tabs: `QTabWidget > QTabBar::tab` selector fixes tab styling
- DAT bleed-through: `WA_OpaquePaintEvent` removed, `setAutoFillBackground(True)` added
- Per-tool taskbar context menus: DAT/Dir (Show/Close), TXD (Open/Save/Close),
  COL (Open in COL Workshop/Save/Close)
- Filelist right-click: `.col` → "Open in COL Workshop"; `.txd` → "Open in TXD Workshop"

**PS2/LCS/VCS format research (Builds 46–55):**
- `GAME.DTZ`: zlib-compressed blob, magic `GTAG`, contains streaming directory for all models/textures/col/anim
- `apps/core/img_dtz.py` v3: GAME.DTZ parser; 1580 entries (654 mdl + 823 xtx + 16 col2 + 87 anim)
- `apps/core/lcs_vcs_names.py`: CRC32→name lookup, 3658 LCS + 4033 VCS entries from g3DTZ v2.1 (MIT)
- LVZ streaming structure: outer DLRW cells → nested DLRW → `IMG @ sector` offsets; scan stops at `0xAAAAAAAA`; 46 real cells in UNDERG.LVZ
- `VERSION_DTZ_VCS = 46`, `VERSION_DTZ_LCS = 47`, `VERSION_IRX = 48`, `FileType.STRM`
- Build 48: streaming IMG detection — `BEACH.IMG` falsely detected as PS2_V1; companion `.lvz` check added
- Build 49: MALL/COMMER fallback also checks for `.lvz` companion
- Build 50: `open_lvz` IMG byte offset fixed (was storing nested DLRW blob offset, not `DLRW[0x18]`)
- Build 52: scan-based cell parsing (count field was slot count not cell count); stops at `0xAAAAAAAA`
- Build 54: stale `cell_count` variable fixed; `_find_companion` handles `GTA3PS2.IMG ↔ GTA3.DIR` cross-stem
- Build 55: `.strm` extension for LVZ stream entries; `STRM` added to `FileType`


## March 16, 2026 (2) — DLRW parser rewrite, tab status bar, LVZ chain fix

### open_lvz v2 — correct DLRW binary layout

**Updated**: apps/core/img_ps2_vcs.py v10

Previous `open_lvz` read `entry_count` from offset 0x14 (= 3128 for BEACH)
then immediately iterated 3128 * 8 bytes from 0x28 reading random data as
entries — producing rows like "bin_3928 = 2,096,776 MB".

**Correct DLRW layout (researched from BEACH/MALL/MAINLA.LVZ):**
```
[0x00]  "DLRW" magic
[0x04]  0 reserved
[0x08]  total decompressed size
[0x0C]  index table offset  (= end of entry header area)
[0x10]  index table offset  (duplicate)
[0x14]  entry_count         (number of streaming cells)
[0x18]  0 padding
[0x1C]  0 padding
[0x20]  header record: data_area_start(4) + nested_dlrw_area_start(4)
[0x28 + i*8]  cell i: sub_entry_count(4) + nested_dlrw_byte_offset(4)
[index_table] entry_count × 4-byte back-pointers
```

Each cell points to a nested DLRW containing audio/visual stream chunks.
MALL.LVZ now parses to 918 cells, BEACH.LVZ to 3127 cells.

`open_lvz` now returns correct `cell_NNNN` entries with:
- `offset`: byte offset of nested DLRW within decompressed blob
- `size`: approximate byte size (next_cell_offset − this_cell_offset)
- `sub_count`: number of stream chunks within the nested DLRW

---

### LVZ open resolves .img → .lvz companion path

**Updated**: apps/methods/img_core_classes.py

When `VERSION_PS2_LVZ` is opened and `file_path` ends in `.img`, the code now
calls `_find_companion(file_path, '.lvz')` to locate the real archive.
Previously it called `open_lvz(self.file_path)` on the `.IMG` file which
decompresses to nothing useful.

---

### Status bar updates correctly after tab switch

**Updated**: apps/components/Img_Factory/imgfactory.py `_on_tab_changed` v9

`update_img_status` and `selection_status_widget.update_selection` are now
deferred via `QTimer.singleShot(0, ...)` so they run *after* Qt has finished
processing the table population. Previously the status update fired before
the table rows were committed, reading a stale entry count.

IMG branch also skips `_populate_real_img_table` if the table already has
rows (first-visit-only population), preventing redundant reloads on every
tab switch.

TXD Workshop status update also deferred the same way.


---

## March 16, 2026 — Bug fixes: MALL.IMG detection, TXD Workshop, taskbar icons, status bar

### MALL.IMG (VCS PS2 LVZ) now detects correctly

**Updated**: apps/methods/img_core_classes.py, apps/core/img_ps2_vcs.py

**Problem**: MALL.IMG (all-zeros header) fell through to VERSION_1 fallback instead
of VERSION_PS2_LVZ, causing a failed load.

**Root cause 1**: `detect_lvz` used escaped string literals `b'\x78\xda'` which
were being matched as literal text rather than byte values. Fixed to use
`magic[0] == 0x78 and magic[1] in (0xDA, 0x9C, 0x01)`.

**Root cause 2**: `detect_version` never checked for a `.LVZ` companion file before
the standalone V1 fallback. Added `_find_companion(path, '.lvz')` check before
the final size-based V1/V1.5 decision — if a valid LVZ companion exists the file
is detected as VERSION_PS2_LVZ.

---

### TXD Workshop opens without requiring a selection

**Updated**: apps/gui/gui_layout.py `edit_txd_file` v6

New priority order:
1. Dir tree .txd selection → open that file
2. IMG table .txd entry highlighted → open workshop with that file
3. **No selection** → open workshop in browse mode against current IMG
4. No IMG loaded → open workshop empty (was: "No TXD file selected" error)

---

### Taskbar icons visible at startup

**Updated**: apps/components/Img_Factory/imgfactory.py

`refresh_icons(icon_color)` is now called immediately after `_create_toolbar()`
at startup, using `text_primary` from the active theme. Fixes black-on-dark
invisible icons caused by the hardcoded `"#000000"` default colour that was
baked in during toolbar construction.

---

### Status bar updates correctly on tab switch

**Updated**: apps/components/Img_Factory/imgfactory.py `_on_tab_changed` v8,
apps/gui/status_bar.py `update_img_status` v2

**Fixes:**
- `update_img_status` now called *after* `_populate_real_img_table` so entry
  count is accurate (was called before, getting a stale zero)
- Selection count widget (`"N of M selected"`) updated in every branch of
  `_on_tab_changed` (IMG, COL, TXD workshop, empty tab)
- COL branch also resets selection to 0/0 on switch
- Empty/unknown tab branch resets both status bar and selection count

### Status bar version labels expanded

**Updated**: apps/gui/status_bar.py

`_vmap` in `IMGStatusWidget.update_img_status` now covers all 18 `VERSION_`
enum values with human-readable names, e.g.:
- VERSION_PS2_LVZ → "PS2 LVZ/DLRW"
- VERSION_XBOX → "Xbox (LZO)"
- VERSION_SA_ANDROID → "Android SA"

Previously only V1, V1.5, V2, SOL were named; everything else showed the raw
enum name.


---

## March 16, 2026 — VCS PC format research, XTX texture decoder, LVZ/DLRW analysis

### XTX Texture Format — Fully Decoded

**New file**: apps/methods/xtx_reader.py  
**Updated**: apps/components/Txd_Editor/txd_workshop.py

VCS PS2/PC splash screen textures (.XTX) researched from binary analysis of
actual VCS PC files (LOADSC*.XTX, SPLASH*.XTX, SCEE*.XTX, MEMCARD.XTX).

**Format discovered:**
- Magic: `"xet\x00"` (bytes 0x78 0x65 0x74 0x00)
- Header: 1228 bytes total
- CLUT (256-entry RGBA palette): at offset 0xCC (204)
- Pixel data (1 byte/pixel, palette-indexed): at offset 0x4CC (1228)
- Dimensions derived from formula: `file_size = width × height + 1228`
  - 512×512 → 263,372 bytes (LOADSC*, SCEE* logos)
  - 512×256 → 132,300 bytes (MEMCARD, SPLASH1)
  - 256×256 → 66,764 bytes (SPLASH2–10)
- Pixel format field [20:24] = 7 (PS2 PSMT8 — 8-bit indexed)
- 0xCC fill padding (PS2 SDK uninitialised memory marker)
- Alpha: PS2 range 0–128, scale ×2 for standard 0–255
- No pixel tile-swizzle (linear row-major)
- Colour order: RGBA (standard)

**TXD Workshop changes:**
- Open file filter now includes `*.xtx`
- `.xtx` files routed to `_open_xtx_file()` before TXD parser
- `_open_xtx_file()`: reads XTX, decodes to QImage, shows in workshop
- `_display_xtx_texture()`: populates texture list item, preview, info labels
- Title bar shows: `[XTX — VCS PS2 Palettized 512×512]`

**xtx_reader.py exports:**
- `is_xtx(path)` — magic check
- `read_xtx(path)` → dict with clut, pixels, rgba_data, width, height
- `xtx_dimensions(file_size)` → (width, height)
- `xtx_to_qimage(path)` → QImage (RGBA8888)
- `xtx_to_qpixmap(path, max_size)` → scaled QPixmap

---

### VCS PC Streaming Format Research

Analysed BEACH.IMG, MAINLA.IMG, MALL.IMG and their companion .LVZ files.

**BEACH/MAINLA/MALL.IMG:**
- Custom VCS PC streaming format, magic 0x54 at offset 0
- NOT a standard GTA IMG — does not contain a readable directory
- Companion .LVZ is the compressed index

**BEACH/MAINLA/MALL.LVZ:**
- zlib-compressed (0x78DA deflate header)
- Decompresses to DLRW format
- DLRW structure: `magic(4) "DLRW"` + 8-byte (offset, size) entry pairs
- Offsets point within the decompressed blob itself
- The blob IS the streaming data; the .IMG contains bulk asset data
- Beach: 5.1 MB decompressed → 219 MB .IMG (44× larger)
- STATUS: Read-only detection added; full DLRW index parsing TODO

**VCS_FILES_OF_INTEREST:**
- `.IRX` = PS2 IOP processor MIPS ELF modules (system files, not GTA archives)
- `IOPRP300.IMG` = PS2 IOP kernel replacement image (NOT a GTA IMG)

---

### RW Version Labels Added

apps/methods/rw_versions.py:
- `0x35002000` → `"3.5.0.2 (VCS PS2/PSP)"`
- `0x35001000` → `"3.5.0.1 (LCS PS2/PSP)"`


---

## March 15, 2026 (final) — RW Reference rewrite, ChangeLog v22

### RW Reference Dialog — Complete Rewrite (v3)

**Updated**: apps/gui/gui_layout_custom.py `_show_rw_reference` #vers 3

Expanded from 5 tabs to 7 tabs, replacing sparse placeholder content with
exhaustive human-readable documentation of every format researched during
IMG Factory development. All content is theme-aware (QPalette colours, no
hardcoded hex values).

**New tabs:**
- **IMG Formats** — binary layouts for every supported format with byte offsets,
  field names, and "how we derived this" annotations (e.g. the GTA3 PS2 hex dump
  analysis that revealed the 12-byte PS2_V1 format)
- **RW Versions** — all three encoding styles (plain-int / packed 0xFFFF /
  non-standard), full version table, RW chunk header layout, how version
  scanning works in IMG Factory (multi-offset probe at +0/+4/+8)
- **TXD / Textures** — RwTexDictionary structure tree, D3D9 native header offsets,
  platform IDs (PS2=4, Xbox=5, iOS/PVRTC=8, Android/ETC1=9), mobile TXD notes
- **COL Collision** — COLL/COL2/COL3/COL4 magic bytes, COL1 header layout, SA
  extension summary, COL Workshop notes
- **DAT / IDE / IPL** — section keywords for IDE (objs/tobj/cars/peds/txdp/2dfx)
  and IPL (inst/cull/zone/pick/path), key .dat files, DAT Browser integration
- **Platform Matrix** — full table of all 18 VERSION_ enums with container type,
  sector size, entry format, and current support status; disambiguation table for
  PS2_V1 vs Bully vs PS2_VCS; false-positive case studies; rebuild logic diagrams
- **Troubleshooting** — "file opens as wrong format", "RW version shows Unknown",
  "export produces wrong content", "rebuild makes file larger", LCS iOS streaming
  segments, Ctrl+Up/Down reordering, IMG Factory component version matrix


---

## March 15, 2026 (evening) — RW version display, move entries, detection fixes

### RW Version Column Fixed

**Updated**: apps/methods/rw_versions.py, apps/methods/populate_img_table.py,
apps/methods/img_core_classes.py

**Problem**: TXD/DFF files from Bully PS2 showed "Unknown" in the RW Version column.

**Root causes (3):**

1. `is_valid_rw_version()` v5 didn't recognise `0x1C02000A` (Bully) or PS2 plain-int
   versions (`0x310` etc). Fixed in v6: adds Bully entries, PS2 plain-ints, and a
   fallback that checks `get_rw_version_name()` — so any future named version
   automatically validates without updating this function.

2. `_is_valid_rw_version()` in `img_core_classes.py` was a local duplicate that also
   missed Bully. Fixed to delegate to the canonical `rw_versions.is_valid_rw_version()`.

3. `get_rw_version_light()` v5 only read from `entry._cached_data` (often empty for
   lazy-loaded entries). Fixed in v6: when no cached data, reads the first 16 bytes
   directly from the IMG file (resolving `.dir` → `.img` via `_find_companion`).

---

### Move Entries Up / Down

**New**: `_move_entries()`, `_move_entries_up()`, `_move_entries_down()` in
apps/components/Img_Factory/imgfactory.py

**Keyboard**: `Ctrl+Up` / `Ctrl+Down` in the file list window.

**Context menu**: Right-click → "Move Up" / "Move Down" (appears when entries selected).

Moves selected entries one position in `img_file.entries` list, refreshes the table,
and restores the selection on the new positions. Aborts silently if any selected row
would go out of bounds. Multi-selection moves all selected rows together.

---

### Bully PS2 Format — open_bully v2

**Updated**: apps/core/img_ps2_vcs.py v8

`open_bully()` updated with correct format understanding:
- Bully WORLD.IMG / GTA3.IMG: standard V1 DIR+IMG pair — handled by `_open_version_1`
- CUTS.IMG: count[4] + N*64-byte name-only entries (no offsets) — handled here
- Added sanity check on count (1–10000), data_start approximation, and note about
  HXD block scanning needed for accurate sizes.

---


---

## March 15, 2026 (late) — PS2 format deep-dive, case-sensitivity fix, Bully analysis

### Critical Fix: Case-Sensitive .dir/.img Extension on Linux

**Updated**: apps/methods/img_core_classes.py

Root cause of GTA3 PS2 (LC) showing garbage entries: opening `GTA3.IMG` directly on
Linux checked for `GTA3.dir` (lowercase) which doesn't exist — the companion is `GTA3.DIR`.
`os.path.exists()` is case-sensitive on Linux. The check failed silently, fell through
all format checks, and `detect_ps2_v1` matched the raw TXD data at offset 0 as a PS2_V1
directory — producing 938 garbage "entries" with Korean/binary decoded names.

**Fix**: Added `_find_companion(base_path, ext)` helper that tries lowercase, uppercase,
then does a case-insensitive directory scan as last resort. Applied to every `.dir`/`.img`
companion lookup throughout `img_core_classes.py`, `img_shared_operations.py`, and
`rebuild.py`.

---

### Bully PS2 Format (WORLD.IMG / GTA3.IMG)

**Analysis of actual Bully PS2 binary** (WORLD.DIR + WORLD.IMG, 275 MB):

Bully Canis Canem Edit PS2 uses **standard V1 DIR+IMG format** — identical to GTA3/VC PC:
- `.DIR`: 32-byte entries (`offset[4] size[4] name[24]`)
- `.IMG`: 2048-byte sectors, data starts at sector 0
- 10,680 entries (WORLD.IMG), named `ASY_Building.txd`, `ASY_Lobby.dff` etc.
- RW version: `0x1C02000A` (Bully-specific, added to rw_versions.py)

Previous `VERSION_BULLY` (value 44) was based on incorrect format assumptions
(64-byte name-only entries with no offsets). The actual files load correctly as
`VERSION_1` once `_find_companion` handles the uppercase `.DIR` extension on Linux.

`rw_versions.py` updated with Bully entries:
- `0x1C02000A` → `"3.7.0.2-Bully (PS2/PC)"`
- `0x1C020085` → `"3.7.0.2-Bully variant"`

---

### PS2 Detection Fixes (continued from previous entries)

`detect_ps2_v1` v3 — confirmed working on actual GTA3 PS2 (LC) files:
- Rejects files that have a `.DIR` companion (handled by `_find_companion` → VERSION_1)
- Correctly handles standalone PS2_V1 files (12-byte entries, no count header)

`detect_bully` v2 — Bully files don't need special detection:
- Bully WORLD.IMG has a `.DIR` companion → detected as VERSION_1 (correct)
- `VERSION_BULLY` / `open_bully` retained for CUTS.IMG variant (different format)

---

### Outstanding PS2 Work

- LCS PS2 / VCS PS2: `detect_ps2_vcs` logic to be verified with actual files
- `VERSION_BULLY` open_bully: may need revision if CUTS.IMG format differs from assumptions


---

## March 15, 2026 (evening) — Export fix, Rebuild rewrite, PS2 detection fixes

### Export Bug Fixed — entries exported individually

**Updated**: apps/methods/img_export_entry.py v3, apps/methods/img_export_functions.py v2

**Bug**: Exporting 7 selected entries produced 7 files but with wrong content — all reading
from `img_archive.file_path` directly. For DIR+IMG pairs (V1) this opened the `.dir` file
and read raw directory bytes as entry data.

**Fix**: `export_entry()` now calls `img_archive.read_entry_data(entry)` which correctly
resolves `.dir` → `.img` path, handles Xbox LZO decompression, and covers all format variants.

**Fix**: `_get_selected_img_entries()` now uses `get_active_table()` (active tab's table,
not the shared `gui_layout.table`) and maps by entry name instead of row index, so sorting
and filtering don't cause row/index mismatches.

---

### Rebuild Size Growth Fixed — V1 DIR+IMG now rebuilt as pair

**Updated**: apps/core/rebuild.py, apps/methods/img_shared_operations.py

**Bug**: Rebuilding a V1 (DIR+IMG pair) file grew from 104 MB → 312 MB. The rebuild wrote
header + directory + all entry data into a single temp file then replaced the `.dir` file
with it. The `.dir` became a full IMG file (116 MB) while the original `.img` was untouched.

**Fix**: `_perform_native_rebuild` now detects V1/V1.5/SOL formats and routes to
`_rebuild_v1_pair()` which:
1. Writes all entry data sequentially into a `.img` temp file, recording each entry's
   sector offset as it goes
2. Writes a proper `.dir` temp file (32 bytes × N entries, offsets from step 1)
3. Atomically replaces both `.dir` and `.img` files

V2/V3 single-file formats use `_rebuild_single_file()` which writes data first then seeks
back to fill in the directory with correct offsets (no more placeholder pass).

`get_entry_data_safely()` also fixed — now calls `read_entry_data()` first, then falls back
to a corrected direct read that resolves `.dir` → `.img` path.

---

### PS2 IMG Detection Fixes (continued)

**Updated**: apps/core/img_ps2_vcs.py v7

`detect_ps2_v1` v3 — complete rewrite based on actual format understanding:
- Format has NO count header — entries start at byte 0 (sec_off / asset_id / sec_sz)
- Entry count derived from `first_entry.sec_off * 512 / 12`
- Removed `0x16` from RW type rejection list (22 = valid sector offset)
- Cross-validates: asset_id high byte must not be printable ASCII (rules out Bully names)

`detect_bully` v2 — requires first byte of name field (byte 4) to be printable ASCII with
4+ consecutive printable chars; rejects non-ASCII first bytes that PS2_V1 asset_ids produce.

`open_ps2_v1` — removed erroneous `dir_data = dir_data[4:]` offset shift; now correctly
skips null/zero-size padding entries.

---


---

## March 15, 2026 — IMG Format Audit, Folder Scanner, Layout Fixes

### IMG Format Audit — New Version Enums and Detection

**Updated**: apps/methods/img_core_classes.py

Added missing `IMGVersion` enum values covering all known GTA platforms:

- `VERSION_XBOX = 50` — GTA3/VC Xbox, DIR+IMG pair with LZO-compressed entries
- `VERSION_SA_ANDROID = 51` — GTA SA Android, VER2 header + mobile texture DB
- `VERSION_LCS_ANDROID = 52` — LCS Android, VER2 header with 0x1005FFFF TXDs embedded
- `VERSION_LCS_IOS = 53` — LCS iOS, 12-byte entries, 512-byte sectors, `*_pvr.img`
- `VERSION_STREAMING_SEG = 60` — Raw streaming segment (LCS/VCS iOS/PSP), no internal directory

**`detect_version()` v5** — new detection paths:
- `.dir` files: Xbox LZO magic probed before falling back to V1/V1.5
- VER2 files: LCS Android detected by filename (`lcs`/`liberty`); SA Android by mobile DB sibling files (`texdb.dat`, `texdb.toc`, `streaming.dat`)
- `*_pvr.img` files: LCS iOS distinguished from GTA3/VC iOS by filename
- Standalone `.img` with no header and sibling `gta3.img` (VER2) → `VERSION_STREAMING_SEG`

**`detect_img_platform()` v3** — content-based probes:
1. Xbox LZO magic in first entry (95% confidence)
2. Mobile texture DB files alongside (Android, 90% confidence)
3. `*_pvr` suffix → iOS (85% confidence)
4. Filename keywords as fallback

**`open()` dispatch** — new branches for all new versions:
- `VERSION_XBOX` → `_open_xbox()` (reuses V1 dir parser, tags entries as LZO)
- `VERSION_SA_ANDROID` → `_open_version_2()` (same as PC SA, correct sector size)
- `VERSION_LCS_ANDROID` → `_open_lcs()` (VER2 path)
- `VERSION_LCS_IOS` → `_open_lcs()` (12-byte PS2_V1 path)
- `VERSION_STREAMING_SEG` → sets `_streaming_segment_error`, returns `False`

**New methods**:
- `_open_xbox()` v1 — reuses `_open_version_1()`, sets platform=XBOX, marks entries as LZO
- `_open_lcs()` v1 — VER2 for Android, PS2_V1 12-byte for iOS
- `read_entry_data()` v3 — correctly resolves `.img` from `.dir` for all DIR+IMG variants (V1, V1.5, SOL, Xbox)

**Removed**: 368-line duplicate block (second `IMGEntry` class + duplicate `_scan_rw_version`, `detect_img_platform`, `detect_img_platform_inline`, `get_platform_specific_specs`). Python was running the old broken v1 versions of everything because last-definition-wins.

**Added**: `detect_lcs_android()` in `apps/core/img_ps2_vcs.py` — probes VER2 files for 0x1005FFFF TXD entries

---

### LCS iOS Streaming Segment Handling

**Updated**: apps/components/Img_Factory/imgfactory.py

`indust.img`, `suburb.img`, `underg.img`, `commer.img` in LCS iOS `Models/` are **raw streaming segment files** — they contain asset data but have no internal directory. The directory for all segments lives in `gta3.img`. These files cannot be opened as standalone archives.

- Previously: generic "Failed to open IMG file: VERSION_1" error
- Now: clear message — _"X.img is a streaming segment file. Open gta3.img from the same folder instead."_
- `VERSION_STREAMING_SEG` detected when: no magic header, no `.dir`, but sibling `gta3.img` (VER2) exists in same directory

`gta3.img` itself opens correctly as VER2 — the ~497,000 entries are real (LCS streams the whole game from one master archive split across segment files).

---

### Recursive IMG Folder Scanner

**New file**: apps/core/scan_img.py

**File → Scan Folder for IMGs…** (`Ctrl+Shift+F`) — recursively scans any folder for IMG-compatible files.

- Background `ScanThread` walks entire tree, results appear live as found
- Shows: Name, Version (V1/V2/Xbox/SA Android/LCS iOS/etc.), Platform, Size, Path
- Subtle background tint per version family for at-a-glance identification
- Filter bar — narrow by name, version, or platform as you type
- Platform dropdown — PC / Xbox / PS2 / Android / iOS / PSP
- Select by Platform button
- Double-click or **Open Selected** to open files in new tabs
- Warns before opening more than 10 files at once
- `ScanResultsDialog` and `ScanThread` exported for reuse

**Updated**: apps/gui/gui_menu.py — `MenuAction("scan_img_folder", ...)` added to File menu

**Updated**: apps/components/Img_Factory/imgfactory.py — `scan_img_folder()` method wired to menu

---

### Hybrid Load + Scan Folder added to toolbar and Settings

**Updated**: apps/gui/gui_layout.py `_get_img_buttons_data()` v4

- **Hybrid Load** button added to IMG Files toolbar panel
- **Scan Folder** button added to IMG Files toolbar panel
- Both added to `_create_method_mappings()` so they fire correctly

**Updated**: apps/utils/app_settings_system.py `_create_buttons_tab()`

- Hybrid Load and Scan Folder added to **Settings → Buttons → IMG Files Buttons** colour editor

---

### Settings Colors Tab Layout Fix

**Updated**: apps/utils/app_settings_system.py  
**Updated**: App-Settings-System repo (github.com/X-Seti/App-Settings-System)

Three bugs fixed in the Colors tab:

1. **Colour list not stretching** — `right_layout.addWidget(scroll_area)` had no stretch factor. Changed to `addWidget(scroll_area, 1)` so the colour list expands when the window grows; sliders and action buttons stay at natural height.

2. **`QHBoxLayout(self)` corrupting dialog layout** — `theme_layout = QHBoxLayout(self)` passed the dialog as parent, silently replacing its top-level layout. Changed to `QHBoxLayout()`.

3. **Left panel not resizable** — replaced the `QHBoxLayout` containing left/right panels with a `QSplitter(Horizontal)`. Left panel has `min=220, max=400`, right panel gets `setStretchFactor(1, 1)`. User can now drag the divider.

---

### Version Matrix (complete as of March 15, 2026)

| Version | Value | Platform | Format | Status |
|---------|-------|----------|--------|--------|
| VERSION_1 | 1 | PC | DIR+IMG 32-byte entries 2048-byte sectors | ✅ |
| VERSION_1_5 | 15 | PC | DIR+IMG extended >2GB | ✅ |
| VERSION_SOL | 25 | PC | DIR+IMG (SOL) | ✅ |
| VERSION_2 | 2 | PC | VER2 single file | ✅ |
| VERSION_3 | 3 | PC | GTA IV unencrypted | ✅ |
| VERSION_3_ENC | 30 | PC | GTA IV AES-256 ECB | ✅ |
| VERSION_XBOX | 50 | Xbox | DIR+IMG LZO-compressed | ✅ |
| VERSION_SA_ANDROID | 51 | Android | VER2 + mobile texture DB | ✅ |
| VERSION_LCS_ANDROID | 52 | Android | VER2 + 0x1005FFFF TXDs | ✅ |
| VERSION_PS2_VCS | 40 | PS2 | Embedded-dir 512-byte sectors | ✅ |
| VERSION_PS2_LVZ | 41 | PS2 | zlib DLRW streaming | ✅ |
| VERSION_PS2_V1 | 42 | PS2/Android | 12-byte entries 512-byte sectors | ✅ |
| VERSION_1_IOS | 47 | iOS | 12-byte entries *_pvr.img | ✅ |
| VERSION_LCS_IOS | 53 | iOS | 12-byte entries LCS variant | ✅ |
| VERSION_STREAMING_SEG | 60 | iOS/PSP | Raw segment, no directory | ℹ️ (shows info, open gta3.img) |
| VERSION_ANPK | 43 | PSP | Named DGAN clips | ✅ |
| VERSION_BULLY | 44 | PS2 | Named 64-byte entries | ✅ |
| VERSION_HXD | 45 | PS2 | Bone/animation data | ✅ |

---

## March 10, 2026 (evening) — Hybrid Load, COL column, DAT Browser xref improvements

### Hybrid Load

**Added**: File → **Hybrid Load (IMG + COL)...** `Ctrl+Shift+H`

**Updated**: apps/components/Img_Factory/imgfactory.py
- `open_hybrid_load()` v2: opens an IMG file and automatically pairs every DFF entry with its matching COL data before the table renders. COL sources checked in priority order:
  1. COL entries **inside the IMG itself** (GTA III / VC / SA world props)
  2. **Sibling `.col` file** in the same directory (e.g. `game_sa.col` next to `game_sa.img`, `game_vc.col` next to `game_vc.img`)
  3. **`models/coll/`** external category archives for SA/SOL (`vehicles.col`, `peds.col`, `weapons.col`) — sub-model names read directly from COL binary headers
- Game type detected from DAT Browser / `game_root`; SA/SOL external scan only runs when appropriate
- Log summary e.g. `Hybrid Load: game_sa.img  |  2734 DFF entries  |  2190 paired  |  544 no COL  |  312 sibling COL sub-models`
- Pairs stored in `self._pending_hybrid_pairs` before async thread starts; consumed in `_on_img_loaded()` once table is actually populated (fixes timing bug where column was filled before table existed)
- `_on_img_loaded()` v5: checks `_pending_hybrid_pairs` after `_populate_img_table_widget()`; calls `populate_col_column()`, logs match count, clears pending data

**Updated**: apps/gui/gui_menu.py
- `MenuAction("hybrid_load", "Hybrid &Load (IMG + COL)...", "Ctrl+Shift+H")` added to File menu after Open Multiple

### COL column (column 8)

**Updated**: apps/methods/populate_img_table.py
- `setup_table_for_img_data()` v4: column count → 9; added **COL** header at index 8; `setColumnHidden(8, True)` — invisible on normal open, revealed only by hybrid load; resize mode set for all 9 columns
- `populate_table_with_img_data()`: same 9-column setup with COL hidden by default
- **Added `populate_col_column(table, paired)`** v1: iterates all rows; for DFF rows looks up stem in paired list — `✓ stem (source)` in green if matched, `✗ missing` in red if not; non-DFF rows left blank; calls `setColumnHidden(8, False)` to reveal column; sortable so missing entries can be grouped by clicking header

### DAT Browser / xref improvements

**Updated**: apps/methods/gta_dat_parser.py
- `build_xref()` v2: accepts optional `game_root`; for SA/SOL also scans `models/coll/` COL archives and indexes sub-model name stems into `col_stems` — tooltips now correctly show `has col` for vehicle/ped/weapon DFFs whose collision lives in an external archive rather than inside the IMG

**Updated**: apps/components/Dat_Browser/dat_browser.py
- `_on_load_done()`: passes `_thread.game_root` to `build_xref()` so SA/SOL external COL scan runs automatically on DAT load

---

## March 10, 2026 — DAT Browser enhancements, Dir Tree improvements, click-drag multi-select

### DAT Browser

**Updated**: apps/components/Dat_Browser/dat_browser.py
- `_game_combo` v2: added **"Game Root (Dir Tree)"** entry (index 5); combo width increased to 155 px
- `_on_game_combo_changed()` v1: new slot wired to `currentIndexChanged` — selecting "Game Root (Dir Tree)" immediately reads `directory_tree.current_path` (falls back to `main_window.game_root`), fills the path field, detects the game, switches the combo to the detected game entry, and calls `_start_load()` automatically — no Browse or Load click required
- `_start_load()` v4: cleaned up (removed dead index-5 block now handled by `_on_game_combo_changed`)
- `_auto_fill_game_root()` v1: silently pre-fills path and game combo from dir tree on every open/re-open; only fires if path field is currently empty (never overwrites a manually set path)
- `show_dat_browser()` v2: calls `_auto_fill_game_root` on show and on tab re-add
- `integrate_dat_browser()` v4: calls `_auto_fill_game_root` after widget creation
- `_make_table()` v3: switched base class to `DragSelectTableWidget`; added `ExtendedSelection` — all three tables (Objects, Instances, Zones) now support click-drag row selection
- Responsive toolbar v2: `Browse…` / `Load` buttons collapse to 32×32 icon-only squares below 520 px width; icons loaded lazily on first compact transition (folder icon / go-arrow icon); no fixed widths in full mode — Qt sizes naturally
- Load-order tree right-click context menu: **Edit** (opens text editor) for `.ide .ipl .dat .txt .cfg .ini`; **Open in IDE Editor** for `.ide`; **Copy path** for all entries
- `_setup_tree_context_menu()` v1, `_on_tree_context_menu()` v1, `_open_path_in_editor()` v1, `_open_in_ide_editor()` v1

**Updated**: apps/methods/gta_dat_parser.py
- `GTAWorldXRef.tooltip_for()` v2: richer hover bubble — `"Model defined in: vehicles.ide"`, `"Type: Vehicle"`, `"TXD: landstal.txd"`, optional `"COL: landstal.col  [present]"`; TXD-only files list up to 5 model names that share the TXD; COL files confirm COLFILE directive presence

**Updated**: apps/methods/populate_img_table.py
- `apply_xref_tooltips()` v2: sets tooltip on **all columns** of each matching row (not just Name column) so the info bubble appears wherever the cursor lands on the row
- **Added `DragSelectTableWidget`** v1: `QTableWidget` subclass implementing click-hold-drag row selection via `mousePressEvent` / `mouseMoveEvent` / `mouseReleaseEvent` overrides; `DragEnabled=False`, `NoDragDrop`, `ExtendedSelection`, `SelectRows` set by default; Shift+Click and Ctrl+Click still work normally; exported in `__all__`

### Dir Tree

**Updated**: apps/components/File_Editor/directory_tree_browser.py
- `populate_tree_recursive()`: permissions column now shows **`755  rwxr-xr-x`** (octal + symbolic) for both files and folders via new `_perms_str(mode)` inner helper
- `show_context_menu()` v3: **Edit** action for `.ide .ipl .dat .txt .cfg .ini .zon .cut .fxt` files (opens `IMGFactoryTextEditor`); **Open in IDE Editor** action for `.ide` files
- `_edit_text_file()` v1, `_open_ide_editor()` v1: delegate to `notepad.open_text_file_in_editor` and `ide_editor.open_ide_editor`

### IMG Factory file window / IDE Editor buttons

**Updated**: apps/gui/gui_layout.py
- `edit_ipl_file` mapping: wired to `_open_selected_text_file('.ipl')` (was `_log_missing_method`)
- `_open_selected_text_file()` v1: opens currently selected file from dir tree if it is a text-editable type; falls back to QFileDialog filtered by extension
- `_get_dir_tree_selected_file()` v1: returns currently selected file path from dir tree widget or `_dir_tree_selected_file` attr
- `_open_file_in_text_editor()` v1, `_open_file_in_ide_editor()` v1: helpers for dir-list context menu
- `_on_directory_list_context_menu()` v2: **Edit** and **Open in IDE Editor** actions for `.ide .ipl .dat .txt .cfg .ini .zon .cut .fxt` in the directory file list; COL Workshop action preserved
- Main table: switched to `DragSelectTableWidget` (was plain `QTableWidget`)

### Click-drag multi-select (all tables)

**Added**: apps/methods/populate_img_table.py — `DragSelectTableWidget` (see above)

**Updated**: apps/methods/img_core_classes.py
- `IMGEntriesTable` v2: now inherits `DragSelectTableWidget` instead of `QTableWidget`; redundant `setSelectionBehavior/Mode` calls removed (set by base class)

**Updated**: apps/components/Img_Factory/imgfactory.py
- `_create_initial_tab()`: tab tables now use `DragSelectTableWidget`

**Updated**: apps/methods/dragdrop_functions.py
- `setup_table_entry_drag()` v2: **removed `setDragEnabled(True)` and `DragDrop` mode** — these were stealing the left-button gesture away from row selection and showing a `+` drag cursor on first click; drag-out logic preserved as `table._explicit_start_drag()` (callable from right-click menu); drop-in (files → import) still works via `acceptDrops=True`

**Updated**: apps/core/right_click_actions.py
- Added **"Drag to Desktop / Folder…"** action under Extract Selected; calls `table._explicit_start_drag()` if present

---

## March 09, 2026 — RW button icon/visibility, SIGSEGV fix, stylesheet bug fix

**Updated**: apps/methods/imgfactory_svg_icons.py
- `SVGIconFactory.rw_scan_icon()`: magnifying glass with "RW" label inside lens; themed via `_create_icon`

**Updated**: apps/gui/gui_layout.py
- `rw_scan_btn`: now uses `rw_scan_icon()` SVG — no more blank button
- `refresh_icons()` v2: updates rw_scan_btn icon on theme change
- `_update_rw_btn_visibility()` v1: shows button only when active tab is IMG; connected to `main_tab_widget.currentChanged`
- `_apply_status_window_theme_styling()`: fixed `color: #{text_primary}` → `color: {text_primary}` (was emitting `##hex`, causing stylesheet parse error)

**Updated**: apps/methods/column_width_manager.py
- `setup_column_width_tracking()`: guard `new_size > 0` on sectionResized; `setSectionsMovable(False)` now set here — column drag-reorder disabled (was causing SIGSEGV when signal fired mid-move on C++ Qt object)

---


## March 09, 2026 — RW Version Scan dialog implemented in activity bar

**Updated**: apps/gui/gui_layout_custom.py
- `_show_rw_scan_dialog()` fully implemented (was a stub wired to a button but had no body)
- Shows table of all DFF/TXD entries: Name, Type, RW Hex, RW Version name
- Summary counts by version at top (e.g. `3.1.0: 120  |  Unknown: 12`)
- Unknown entries shown in dimmed placeholder-text colour
- **Force Rescan All** button: resets cached rw_version on every DFF/TXD entry, re-runs detect_file_type_and_version() from disk, refreshes column 5 of active table without full reload
- All colours from QPalette (theme-aware)

---

## March 09, 2026 — RW Scan button: forced rescan + version frequency dialog

**Updated**: apps/gui/gui_layout.py
- `RW` button added to activity log header (24×24, sits left of the log button)
- `_show_rw_scan_dialog()`: QPalette-themed dialog showing:
  - File name, format version, total entries, DFF/TXD count, detected count, unknown count
  - Version frequency table — RW version string, count, % of DFF/TXD; unknown rows highlighted orange
  - **Rescan RW Versions**: re-reads first 128 bytes of every DFF/TXD entry from disk and probes every 4-byte-aligned offset 0..64 (wider net than the original 8/12/16 probe)
  - **Reload Table**: repopulates the active IMG table widget with updated `entry.rw_version` data after a rescan
  - Progress bar during rescan; status label shows scanned/updated counts
- `_rescan_rw_versions(img_file, progress_cb)`: standalone method; handles `.dir`→`.img` path redirect; returns `(scanned, updated)` counts

---

## March 09, 2026 — VERSION_1_IOS: separate iOS detection, fix _read_header_data for V1 family

**Updated**: apps/methods/img_core_classes.py
- `IMGVersion.VERSION_1_IOS = 47` — dedicated enum for iOS GTA3/VC (`*_pvr.img`); same 12-byte/512-byte-sector format as `VERSION_PS2_V1` but kept separate so iOS files are never conflated with Android or PS2 files
- Removed `VERSION_1_MOBILE = 46` — this was architecturally wrong (iOS files do not use a companion `.dir`; they are self-contained with embedded 12-byte entries, same as `VERSION_PS2_V1`)
- Removed `_probe_dir_sector_size()` — no longer needed; restored `_detect_v1_or_v1_5()` to its original simple form
- Detection in `detect_version()`: before `detect_ps2_v1()` check, test if filename contains `_pvr` → assign `VERSION_1_IOS`; otherwise `VERSION_PS2_V1` (Android/PS2)
- `_open_ps2()`: `VERSION_1_IOS` now routes to `open_ps2_v1()` alongside `VERSION_PS2_V1`
- Open dispatch: `VERSION_1_IOS` added to PS2 block; removed from V1 block
- `_read_header_data()` v2: V1-family (VERSION_1, VERSION_1_5, VERSION_SOL) opened via `.dir` path now correctly redirects to companion `.img`; uses `endswith('.dir')` check instead of unconditional `.replace('.dir', '.img')` which could corrupt paths that don't end in `.dir`

---

## March 09, 2026 — iOS/Android GTA3/VC: V1_MOBILE detection (512-byte sectors)

**Fixed**: apps/methods/img_core_classes.py
- `IMGVersion.VERSION_1_MOBILE = 46` — new enum for .dir+.img pairs using 512-byte sectors (iOS/Android GTA3 and VC ports)
- `_probe_dir_sector_size(dir_path, img_path)` — new helper: reads first 32 .dir entries, computes max byte address at both 2048 and 512 sectors, returns 512 if 2048-sector layout overshoots the .img file size but 512-sector layout fits
- `_detect_v1_or_v1_5()` v2: calls `_probe_dir_sector_size` before name inspection; returns `'V1_MOBILE'` when 512-byte sectors detected
- `detect_version()` v5: maps `'V1_MOBILE'` result to `IMGVersion.VERSION_1_MOBILE` in both the .dir entry path and the .img-with-companion-.dir path
- `_open_version_1()` v6: reads `sector_size = 512` when `version == VERSION_1_MOBILE`, otherwise `2048`; all entry `offset` and `size` calculations use the probed sector size
- Open dispatch: `VERSION_1_MOBILE` added to the V1/V1.5/SOL routing block

**Updated**: apps/gui/gui_layout_custom.py — format reference dialog
- iOS/Android table: GTA III and VC rows updated to show `.dir+.img pair, 512-byte sectors (V1_MOBILE)`; SA row retains VER2/2048; LCS still under investigation
- Sector addressing table: added explicit row for `iOS / Android GTA3/VC (.dir+.img) → 512 bytes, detected automatically as V1_MOBILE`
- Status tab: replaced `Version 2 — GTA III/VC iOS/Android` rows with `Version 1 Mobile — GTA III/VC iOS/Android (512-byte sectors)` — read ✓, write ✗ (read-only)

---

## March 08, 2026 — Format Reference: iOS platform docs, palette-based colours

**Updated**: apps/gui/gui_layout_custom.py — `_show_rw_reference` v3
- **IMG Archive tab**: added iOS/Android platform table covering all War Drum Studios ports (GTA III Dec 2011, VC Dec 2012, SA Dec 2013 — all confirmed loading OK; LCS Jun 2015 — fails, under investigation); VCS noted as never released on iOS/Android (PSP/PS2 only); sector size table updated to distinguish PC/iOS/Android (2048 B) from PS2/PSP (512 B)
- **Status tab**: IMG archive section expanded with individual rows for GTA III iOS/Android ✓, VC iOS/Android ✓, SA iOS/Android ✓, LCS iOS/Android ~ (investigating); VCS never-released note added
- **All colour values**: replaced every hardcoded hex fallback with live `QPalette` role lookups (`Base`, `AlternateBase`, `Text`, `PlaceholderText`, `Highlight`, `Mid`, `Button`, `ButtonText`, `Link`, `LinkVisited`) — dialog renders correctly on any Qt theme (light, dark, system, custom)
- About dialog labels: replaced `color: #666` / `color: #888` with `color: palette(placeholder-text)` — no hardcoded hex anywhere in gui_layout_custom.py

---

## March 08, 2026 — RW Reference Dialog, RW Version Detection Complete (GTA III PC)

**Added**: apps/components/Txd_Editor/txd_workshop.py
- `_show_rw_reference` v1: RW Reference dialog — 6-tab reference covering everything researched for GTA III PC support in IMG Factory 1.6
  - **RW Versions tab**: all three encoding formats (plain 0x300–0x3FF, old compact 0x30000–0x3FFFF, packed 0xFFFF low-word); full version table with platform annotations; validation rules including Xbox offset scan and 0-byte guard
  - **Section Types tab**: all RW section IDs (0x0001–0x001F + Criterion plugin extensions 0x0253F2xx); header layout (type/size/version at offsets 0/4/8)
  - **TXD Format tab**: TXD container structure; tex_count differences (GTA III/VC uint32 vs SA uint16+device_id); Texture Native struct field-by-field platform comparison; pixel format detection priority order; data_size field presence rules per platform
  - **Platforms / Xbox tab**: full Xbox compression byte map (0x00/0x0B/0x0C/0x0E/0x0F/0x10/0x11); Xbox name corruption explanation and known-extension whitelist; platform_id table; PS2 vs PC differences
  - **IMG Archive tab**: V1 (GTA III/VC), V2 (SA), V1.5 (extended) formats with field layouts; sector addressing rules (2048-byte sectors); special entry display rules (Empty, Unknown)
  - **Status tab**: complete read/write support matrix for all texture formats, RW version ranges, and IMG archive versions
- Toolbar: `rw_ref_btn` added immediately after `settings_btn` — "RW Ref" with info icon and tooltip

**Added**: apps/methods/rw_versions.py (commits 5e0a45b → 2ae2999)
- `0x00000300` = "3.0.0 (GTA3 PC early)" — plain integer, earliest builds
- `0x00000304` = "3.0.4 (GTA3 PC early)" — confirmed by GTAElift.DFF
- `is_valid_rw_version` v5: plain-integer range widened from single 0x310 special case to full 0x300–0x3FF range, covering all GTA III PC pre-packed versions

**Added**: apps/methods/img_core_classes.py
- `_is_valid_rw_version` v2: mirrors rw_versions change — 0x300–0x3FF range replacing 0x310 single check

---

**Previous session commits (March 08, 2026 — earlier):**

commit 4f384de — Xbox IMG RW version detection
- `_scan_rw_version()` module-level helper: scans bytes at offsets 8/12/16 for valid RW version; handles standard and Xbox-prefixed header layouts
- `_is_valid_rw_version()` module-level helper in img_core_classes.py
- `_detect_rw_version()` / `detect_rw_version()` on IMGEntry use scanner
- `detect_rw_version_from_data()` in rw_detection.py scans multiple offsets
- `get_rw_version_light()` in populate_img_table.py validates before accepting
- `is_valid_rw_version()` in rw_versions.py: range extended to include 0x1400FFFF (Xbox)
- `0x1400FFFF` = "3.4.0.0 (GTA III/VC Xbox)" added to name table

commit a8d40e6 — V1 DIR name corruption (split-on-null)
- `rstrip(b'\x00')` → `split(b'\x00')[0]` at all four name-decode sites

commit 3d889c7 — V1 DIR name corruption (known-extension whitelist)
- `_KNOWN_GTA_EXTENSIONS` set and `_parse_entry_name()` module-level helper
- Stops at first null, finds last dot, checks chars after against known extension set; handles non-null garbage bytes like 0x77 0x78 after extension
- Fallback: keep only `[A-Za-z0-9_\-@+.]` chars
- Applied to all four name-decode sites; `detect_file_type_and_version` re-sanitizes via `_parse_entry_name`

commit 5e0a45b — Early GTA3 RW versions
- `0x00000310` = "3.1.0 (GTA3 PC)" — plain integer, not packed
- `0x0401FFFF` = "2.0.0.1 (GTA3 early TXD)" — packed but below old 0x0800FFFF lower bound
- `is_valid_rw_version` v4: uses `(v & 0xFFFF) == 0xFFFF AND 0x0400 <= (v >> 16) <= 0x1C03` discriminator for packed format; explicit special cases for 0x310 and 0x1C020037

commit 6fd5e3a — 0-byte entry display
- `get_rw_version_light()` v5: DFF/TXD entries with size==0 return "Empty"
- `get_rw_address_light()` v3: same 0-byte guard
- `get_version_text()` v3 on IMGEntry: same 0-byte guard



**Fixed**: apps/methods/dragdrop_functions.py
- drag_move v2: fixed auto-scroll to use viewport coordinates; scroll speed increased to 12px; drop now shows Copy/Move/Cancel dialog before acting

**Updated**: apps/components/File_Editor/directory_tree_browser.py
- _setup_tree_columns v2: 7 columns - Name, Type, Size, Created, Modified, Perms, RW Ver; all Interactive resize mode with fixed default widths
- _show_column_toggle_menu v2: updated for 7-column labels
- _toggle_column v1: toggles visibility across both panels; state persisted per session
- _read_rw_version v1: reads first 12 bytes of DFF/TXD, extracts RW version word at offset 8
- _move_selected_to_parent v1: moves selected items up one directory level; refreshes tree
- populate_tree_recursive v2: fills all 7 columns using os.stat(); Created=ctime, Modified=mtime, Perms=octal mode
- show_context_menu v3: added Move to /parent option under copy/cut section

**Fixed**: apps/components/Img_Factory/imgfactory.py
- autoload_game_root v5: defers dir tree placement via QTimer.singleShot(200) after show()
- _autoload_dir_tree v1: places dir tree into content_splitter at full width (state 2)
- _create_initial_tab: removed No File tab - tab bar starts empty until file loaded
- Panel toggle button: TopRightCorner setCornerWidget; cycles tabs-full/split/tree-full via _dirtree_state
- showEvent v1: repositions panel toggle button after show
- resizeEvent v2: repositions panel toggle button on resize

**Fixed**: apps/components/File_Editor/directory_tree_browser.py
- integrate_directory_tree_browser v5: removed Tab 0 splitter-hunting block; placement handled by _autoload_dir_tree
- _toggle_tree_maximise v2: cycles 3 states matching tab bar corner button

**Fixed**: apps/methods/tab_system.py
- create_tab v7: auto-switches to split view when new file tab opens with dir tree at full width

## March 03, 2026 - Unified Debug System, Date Stamping, Bug Fixes

**Added**: apps/debug/debug_functions.py
- IMGDebugger v2: routes output to terminal, log file, and activity window; all controlled by Settings > Debug Log
- set_debug_main_window v1: call once at startup to attach main window; syncs flags from img_settings
- debug_log v1: single call point for all feature debug output; silent if feature not ticked or debug mode off
- is_feature_enabled v1: returns True if feature key is enabled in Settings > Debug Log
- FEATURE_KEYS list: canonical list of all feature keys matching Settings toggles
- col_debug_log v2: routes through unified debug_log instead of standalone system
- integrate_col_debug_with_main_window v2: uses unified system
- All helper functions (create_debug_menu, add_status_indicators, etc.) rewritten to v2; removed emojis

**Added**: apps/methods/img_factory_settings.py
- debug_mode default False: master debug on/off switch
- debug_output_terminal default True: route to stdout
- debug_output_file default False: route to log file
- debug_output_activity default True: route to activity window
- debug_log_functions default []: per-feature enable list

**Updated**: apps/methods/imgfactory_ui_settings.py
- _create_debug_log_tab v2: added Debug Mode master switch group; added Output Destinations group (Terminal / Log file / Activity window); feature list expanded to include split and merge keys
- _save_settings v2: saves debug_mode, debug_output_terminal/file/activity; re-syncs live img_debugger after save

**Fixed**: apps/components/Img_Factory/imgfactory.py
- startup: calls set_debug_main_window(self) after _restore_settings so debugger is live from launch
- load_file_unified v8: COL branch now routes to _load_col_file_in_new_tab (was calling load_col_file_safely directly causing double tab); removed 51 lines of dead unreachable IMG fallback code after return True

**Fixed**: apps/methods/update_ui_for_loaded_img.py
- update_ui_for_loaded_img v6: added None guard on gui_layout.table before calling setVisible; was crashing with NoneType has no attribute setVisible when COL loaded with no active IMG tab

**Fixed**: apps/gui/gui_menu.py
- _update_recent_files_submenu: two inline QAction imports corrected from PyQt6.QtWidgets to PyQt6.QtGui; was raising ImportError on every recent file update

**Fixed**: apps/methods/img_core_classes.py
- add_entry v4: stamps date_modified on new entries at creation time; all debug prints removed; structure repaired after regex damage
- set_entry_date v5: fallback img_path resolution (file_path → img_path → dir_path); debug prints removed

**Fixed**: apps/core/undo_system.py
- set_entry_date v5: removed debug print calls; silent on persist error

**Fixed**: apps/core/pin_entries.py
- save_pin_file v1: removed debug print loop; silent on error

**Fixed**: apps/gui/gui_layout.py
- load_and_apply_pins v4: removed debug print calls

**Fixed**: apps/core/import_via.py
- _import_log: debug_only path now calls debug_log(main_window, 'import_via', msg) instead of inline settings check

**Fixed**: apps/methods/populate_img_table.py, apps/methods/col_structure_manager.py, apps/methods/col_workshop_loader.py, apps/methods/col_workshop_structures.py, apps/components/Txd_Editor/txd_workshop.py
- Removed all DummyDebugger/DebugFallback/img_debug_logger fallback classes; these printed unconditionally bypassing the debug gate; replaced with direct import of img_debugger from apps.debug.debug_functions


## February 25, 2026 - Date Tracking, Pin File Integrity, Row Colours, Version Detection

**Fixed**: apps/core/rename.py
- rename_img_entry v5: debug logging at each step; active table passed to _populate_real_img_table; rename notify uses settings popup/log flags
- _rename_with_img_archive v4: calls pin_file_sync_rename to update pin file key after rename
- rename_col_model v3: rename notify uses settings popup/log flags
- integrate_rename_functions v3: all 4 rename routes (right-click, toolbar, menu, custom) point to single rename_entry

**Fixed**: apps/core/remove.py
- remove_selected_function v6: pin filter runs before confirm dialog; skipped pins logged/popup per settings
- _remove_entries_with_tracking v3: calls pin_file_sync_remove to delete removed entry keys from pin file
- remove_entries_by_name v4: filters pinned entries during name lookup

**Fixed**: apps/core/undo_system.py
- set_entry_date v4: persists date_modified to pin file via load/update/save round-trip
- get_pin_row_colours v2: theme-aware QColor for pinned rows (dark: amber, light: pale amber)
- get_import_row_colours v1 Fixed: new=blue, replaced=red; theme-aware dark/light variants
- pin_file_sync_rename v1 Fixed: renames entry key in pin file on entry rename
- pin_file_sync_remove v1 Fixed: removes entry keys from pin file on entry delete
- check_pinned_lock v3: reads pin_warn_popup/pin_warn_log from app_settings
- refresh_after_undo v3: passes active table to _populate_real_img_table

**Fixed**: apps/core/pin_entries.py
- _save_pin_config v2: was writing plain JSON list overwriting v2.0 structure; now loads existing pin data, updates only pinned state, preserves date_modified and all other fields
- _migrate_from_v1 v2: preserves date_modified, source_file, notes when migrating old format entries

**Fixed**: apps/core/right_click_actions.py
- show_context_menu v4: uses get_active_table() instead of hardcoded gui_layout.table; duplicate Remove action removed

**Fixed**: apps/gui/gui_layout.py
- load_and_apply_pins v3: restores date_modified from pin file to all entries on load; date cell updated in table

**Fixed**: apps/gui/status_bar.py
- update_img_status v2: shows "Version 1", "Version 1.5", "Version 2", "Version SOL" instead of raw enum names

**Fixed**: apps/methods/tab_system.py
- refresh_current_tab_data v4: uses get_active_table() + _populate_real_img_table instead of shared gui_layout.table + populate_img_table; ensures rebuild refreshes correct tab

**Fixed**: apps/components/Img_Factory/imgfactory.py
- _populate_real_img_table v5: row colours applied for new (blue), replaced (red), pinned (amber); import refresh passes active table
- get_entry_rw_version v4: V1 files read from .img not .dir (was seeking directory index instead of file data)
- is_pinned second pass: only sets is_pinned=True when pin_data pinned=True (was pinning any entry present in pin file)
- import loop: case-insensitive name match + fallback to last entry for date stamp

**Fixed**: apps/methods/img_core_classes.py
- IMGVersion enum: VERSION_1_5 = 15 added for extended DIR/IMG (up to 4GB, long filenames)
- _detect_v1_or_v1_5: detects V1.5 by IMG size >2GB or entry name field with no null terminator
- detect_img_version: .dir path now calls _detect_v1_or_v1_5 to distinguish V1 from V1.5

**Added**: apps/utils/app_settings_system.py
- Settings > Interface > Rename Notifications group: popup and log toggles (rename_notify_popup, rename_notify_log)
- Settings > Interface > Pinned Entry Warnings group: popup and log toggles (pin_warn_popup, pin_warn_log)


## February 24, 2026 - Icons, Buttons, Startup Fixes

**Added**: imgfactory_svg_icons.py
- All 217 icons updated: stroke-width 2.5, stroke-linecap round, stroke-linejoin round (handdrawn style)
- _create_icon: injects coloured square background rect (rx=4) behind icon paths
- All 67 wrapper functions accept bg_color parameter, composite via QPainter
- get_close_all_icon v1: two X marks side by side, distinct from single close
- get_rebuild_all_icon v1: circular arrows with stacked lines, distinct from rebuild and save
- undo_icon v8: clear curved-arrow with filled arrowhead, replaces circular blob
- get_undobar_icon v2: same curved-arrow style, consistent with undo_icon
- get_extract_icon v2: dotted-border box with downward arrow, distinct from export

**Fixed**: gui_layout.py
- create_pastel_button: stores icon as Qt property stored_icon/stored_bg/full_label
- _get_svg_icon: passes size=24, theme colour, bg_color per button
- icon_map: extract key now maps to get_extract_icon (was get_export_icon)
- icon_map: rebuild-all maps to get_rebuild_all_icon (was document-save)
- icon_map: window-close-all maps to get_close_all_icon
- Button tuples: Close All uses window-close-all, Rebuild All uses rebuild-all
- _set_right_panel_icon_only: buttons 36x36 icon-only when panel narrow (<250px)
- _update_button_display_mode: text-only default, splitter resize triggers icon-only
- create_status_window: f_entries_btn uses safe hasattr lambda (method only in subclass)

**Added**: apps/app_info.py
- App_name, App_build, App_auth constants, avoids circular imports across 15 files

**Fixed**: imgfactory.py
- _apply_button_display_mode_from_settings v2: text_only at startup, no icon+text flash
- All hardcoded "IMG Factory 1.5" runtime strings replaced with App_name/App_build

**Restored**: apps/gui/directory_tree_system.py
- File was missing from working tree, restored from 43fcb09


## February 22, 2026 - Dir Tree Twin Panel, Drag/Drop, Undo/Trash

**Added**: directory_tree_browser.py
- _single_container wraps address bar + tree as one unit for reliable hide/show
- Twin panel (_enable_twin_panel v3): two independent panels each with address bar, Go button, tree
- 4-state layout cycle button (hidden in single mode, visible in twin): W1L|W2R, W1T/W2B, W2L|W1R, W2T/W1B
- _cycle_layout v1: cycles _twin_splitter orientation and panel order, updates SVG icon each state
- _enable_single_panel v3: restores tree to _single_container, layout stretch correct
- _refresh_all_panels v2: refreshes left and right panels independently using _right_current_path
- _populate_second_tree v2: uses finally block to safely restore self.tree after swap, tracks _right_current_path
- _active_tree tracking in show_context_menu v2: uses self.sender() to know which panel triggered
- delete_selected v4: uses _active_tree so right panel deletions get correct selected items
- _copy_selected_files v2: pushes undo entry after copy
- delete_selected v3→v4: uses send2trash for system trash instead of permanent delete
- Drag/drop wired on both trees via _setup_tree_dragdrop
- Refresh button and context menu refresh both call _refresh_all_panels

**Added**: dragdrop_functions.py
- setup_tree_drag_drop v1: drag from tree, drop onto folder with shutil copy, pushes undo entry
- setup_table_entry_drag v1: drag IMG/COL entries from table, drop files onto table to import
- setup_tree_as_extract_target v2: drop table entries onto dir tree folder to extract them
- Hover highlight on drag_move using theme palette highlight colour at 50% opacity
- drag_leave clears hover, drop clears hover
- Fixed: hasData → hasFormat for QMimeData
- Fixed: import_multiple_files now gets img_archive from current tab before calling
- Desktop drag: entries extracted to temp dir first so OS gets real files not sticky note

**Added**: imgfactory_svg_icons.py
- get_arrow_right_icon v3: filled polygon arrowhead + double shaft lines
- get_arrow_left_icon v3: filled polygon arrowhead + double shaft lines
- get_go_icon v1: arrow-in-circle for Go buttons
- get_layout_w1left_icon v1: filled left panel, outline right
- get_layout_w1top_icon v1: filled top panel, outline bottom
- get_layout_w2left_icon v1: outline left, filled right panel
- get_layout_w2top_icon v1: outline top, filled bottom panel

**Fixed**: gui_layout.py
- _toggle_merge_view_layout v3: 4-state cycle matching dir tree layout cycle
- Split toggle button uses layout SVG icons instead of split_horizontal/vertical
- self.file_window stored as instance variable (was local) for hide/show from imgfactory.py
- file_window.hide() on dir tree active, show() on file tab active (was hiding main_tab_widget only)

**Fixed**: imgfactory.py
- _on_tab_changed v5: hides file_window entirely when dir tree active, content_splitter 50/50 when file tab open

**Fixed**: tab_system.py
- setup_table_entry_drag wired on every new table widget

**Added**: requirements.txt
- send2trash, PyQt6



## February 21, 2026 - COL Loading, Tab System & UI Fixes

**Fixed**: col_core_classes.py
- COL1 parser: removed incorrect num_unknown field from counts struct (4 fields not 5)
- Garbage billion-sized counts no longer produced on COL1 parse

**Fixed**: col_parsing_functions.py
- col_file.load() replaced with load_from_file(file_path) - correct API call
- COLFile(file_path) replaced with COLFile() - correct constructor

**Fixed**: col_loader.py
- Same load()/COLFile(file_path) fixes as above
- Broken load_col_file_object repaired (mismatched try/except/if)

**Fixed**: populate_col_table.py
- Removed duplicate load_col_file_safely (vers 1) that shadowed the fixed vers 2
- load_col_file_safely now uses create_tab() and populates tab's own table
- setup_col_tab no longer requires close_manager to create a new tab
- Broken load_col_file_object repaired

**Fixed**: tab_system.py
- create_tab() no longer calls create_main_ui_with_splitters - prevented DIR Tree overwrite
- Each tab now gets its own standalone QTableWidget instead of shared GUI components

**Fixed**: gui_layout.py
- _create_file_window now contains content_splitter for merge view toggle
- _on_directory_file_selected for .col now calls load_file_unified instead of col_workshop
- Added right-click context menu to directory file list (Open in COL Workshop for .col files)
- Added _toggle_merge_view_layout: toggles content_splitter between horizontal/vertical
- All log bar buttons now icon-only (File Entries, Merge View, Search, Show Logs)
- Show Logs: opens log file dialog when file logging enabled, toggles widget otherwise
- Added _show_log_file method with Clear Log File option

**Fixed**: gui_menu.py
- Added Open Selected in COL Workshop to COL menu (enabled only when .col highlighted)
- Added _open_selected_in_workshop static method to COLMenuBuilder

**Fixed**: imgfactory.py
- _on_tab_changed v3→v4: uses _dir_tree_tab_widget reference not index==0
- DIR Tree tab insertion stores self._dir_tree_tab_widget for reliable identification
- Removed QTimer.singleShot(200, setCurrentIndex(0)) that hijacked first file load
- create_main_ui_with_splitters called once in _create_ui, right panel/log outside tabs
- content_splitter.replaceWidget(0) correctly swaps table for main_tab_widget
- _load_img_file_in_new_tab v2: uses create_tab first, stores _loading_img_tab_index
- _on_img_loaded v5: uses stored tab index, populates tab's own table_ref
- _populate_real_img_table v4: accepts optional table parameter
- _populate_img_table_widget added as wrapper for tab-specific population
- log_message v3: writes to file when log_to_file setting enabled
- Window title updated to IMG Factory 1.6

**Fixed**: img_factory_settings.py
- Added log_to_file (default False) and log_file_path defaults

**Added**: imgfactory_svg_icons.py
- get_split_horizontal_icon: two panels side by side
- get_split_vertical_icon: two panels stacked

**Renamed**: Dir Tree / Directory Tree button → Merge View (button/tooltip only, tab keeps Dir Tree label)



**Fixed**: status_bar.py
- File size now reads from os.path.getsize() - IMGFile has no file_size attribute
- Version display uses enum .name correctly
- update_img_status() called in _on_img_loaded() - status now updates on file load
- set_ready_status() called in _update_ui_for_no_img() - resets on file close
- All emojis replaced with SVG icons (file, info, reset, checkmark, close)

**Fixed**: imgfactory_ui_settings.py
- Dialog now uses main_window.img_settings instance instead of creating a new one
- Tab settings (height, min width, style, position) now save correctly to JSON

**Fixed**: imgfactory.py
- apply_tab_settings() called at startup after GUI build - settings now load on start

## February 21, 2026 - Theme & SVG Icon Fixes

**Fixed**: theme_integration.py
- SVG icon color now reads text_primary from theme on every theme change
- refresh_icons() called on active layout after theme switch
- Menu bar re-applies styling on theme change via _apply_menu_bar_styling()
- Fixed missing except block in on_theme_changed()

**Fixed**: gui_layout.py
- Added refresh_icons(color) method - updates all toolbar button icons on theme change
- set_theme_mode() now reads text_primary and calls refresh_icons()
- Toolbar buttons pass icon_color at creation time

**Fixed**: gui_layout_custom.py
- Removed hardcoded #ffffff icon color - now reads text_primary from theme
- Added refresh_icons(color) method for custom toolbar buttons
- All icon_factory calls pass icon_color at creation time

**Fixed**: gui_menu_custom.py
- _get_themed_stylesheet() was using wrong color keys (background, text)
- Corrected to use bg_secondary, text_primary, text_secondary

**Fixed**: imgfactory_svg_icons.py
- Default fallback color changed from #ffffff to #000000

**Fixed**: imgfactory.py
- SVGIconFactory.set_theme_color() now called at startup before any UI builds

## December 24, 2025 - SVG Icon System Consolidation

### Fixed
- Consolidated svg_shared_icons.py and svg_icon_factory.py into single imgfactory_svg_icons.py
- Added backward compatibility wrappers for get_*_icon() functions
- Fixed circular import in _create_icon() with cached theme color approach
- All SVG icons now use SVGIconFactory class with standalone function wrappers

### Technical
- Added SVGIconFactory.set_theme_color() for cached color management
- Prevents circular AppSettings import during icon creation
- Maintained theme-aware icon support without initialization loops

# X-Seti - October22 - December 04 2025 - IMG Factory 1.5 ChangeLog

# IMG Factory 1.5/1.6 - ChangeLog - (New System)

Complete history of fixes, updates, and improvements.

**Fixed**: - December 28, 2025
- Many functions have been fixed and not documented
- Search function has been fixed, botton and menus
- Replaced old memory core for storing img data
- inverse has been fixed.
- import. remove functions now show clean file window lists, no more corruption.
- reload has been fixed, now safely reloads the img file.
- Tab system has been reworked.

---
**Fixed**: - December 13, 2025
- Collision boxes will now render correctly with proper min/max point coordinates
- Collision mesh faces will now render correctly with proper vertex positions
- Shadow mesh faces will now render correctly with proper vertex positions
- The 3D viewport will properly display collision geometry as intended

**Fixed**: - December 07, 2025
methods/svg_shared_icons.py - get_app_icon() Version: 2
- Fixed color placeholder replacement
- Changed from runtime theme colors to hardcoded values
- Icon now renders correctly with gradient background

**Fixed**: - December 04, 2025
gui_menu.py
gui_layout.py
- Fixed search functions
- Fixed tab check for search functions
- Rewrite on the GUI interface.
- Local langauge settings - needs work
- Icon settings, Button Settings
- Extaction functions, export png images for textures in the img file.

**Fixed**: - December 02, 2025
img_core_classes.py
img_entry_operations.py
rename.py
- Rename has been fixed for the menu bar, right click and panel rename button.
- Tabbing across all opened files, works flowlessly.
- Pin selected entries - locking files from being changed

**Fixed**: - December 02, 2025
gui/gui_menu.py
- optimized menu bar, shows only img related menu's unless other apps are docked.

**Fixed**: - November 29, 2025
methods/common_functions.py
- Created new shared function module to consolidate duplicate functions
- Consolidated sanitize_filename, detect_file_type, and detect_rw_version from core/impotr.py and core/import_via.py
- Eliminates function duplication between import modules

methods/img_core_classes.py
- Added missing rebuild_img_file() method to IMGFile class
- Fixes error: 'IMGFile' object has no attribute 'rebuild_img_file'
- Method calls appropriate version-specific rebuild (_rebuild_version1 or _rebuild_version2)
- Version updated to 2 for save_img_file and 1 for rebuild_img_file

**New**: - November 21, 2025
Added AI access to help resolve bugs I can not seem to fix myself.

**Fixed**: - November 20, 2025

core/impotr.py
methods/img_import_functions.py
methods/img_entry_operations.py
- IMG Import Functions - NO AUTO-SAVE during import
- ✅ No rebuild_img_file() calls during import
- ✅ Marks entries as is_new_entry for Save Entry
- ✅ Uses tab-aware import

**Fixed**: - November 18, 2025
- Tab system is finally fixed once and for all.

core/rebuild.py
methods/remove.py
methods/remove_via.py
- ✅ FIXED: Now distinguishes between found and missing entries
- ✅ Accurate user feedback ("Removed 1, 15 not found")
- ✅ Uses tab-aware file detection
- ✅ No global file_object/file_type

methods/export.py
- ✅ Uses tab-aware file detection from active tab
- ✅ Removed global file_object/file_type
- ✅ Now imports get_current_file_from_active_tab

methods/export_via.py
- ✅ 'str' object has no attribute 'name' error
- ✅ Exports real IMG entry objects (not strings)
- ✅ Uses correct export_entry (offset/size)
- ✅ NO dependency on gui.ide_dialog
- ✅ Uses apps.methods.ide_parser_functions
- ✅ Tab-aware with proper imports
- ✅ Handles both IDE and text file export lists
- ✅ Fixes "IDE dialog system not available" error

methods/rw_versions.py
- ✅ Comprehensive version mapping for all GTA games
- ✅ Prevents IMG corruption by preserving correct RW versions
- ✅ Syntax error in get_model_format_version function

methods/populate_img_table.py
- ✅ Clean separator for status info
- ✅ Proper highlighting of new entries

**Unresolved**: - November 17, 2025
core/impotr - still bugged - filelist corruption
- ✅ Now sets is_new_entry=True on imported entries
- ✅ Uses tab-aware refresh
- ✅ Handles highlighting correctly
- ✅ Tuple unpacking for import count

core/import_via.py
- ✅ Uses tab-aware file detection
- ✅ Marks imported entries as is_new_entry=True
- ✅ Proper duplicate handling

**Unresolved**: - November 15, 2025
- ❌ Tab system is still creating problems, Trying to export entries we get error messages "loaded img file can not be found". ??

### 1. tab_system.py (Version 6)
**Location**: apps/methods/tab_system.py
**Changes**:
- `validate_tab_before_operation` (vers 3) - Now checks tab widget data directly
- `get_current_file_from_active_tab` (vers 2) - Gets data from tab widget, not current_img
- `get_tab_file_data` (vers 4) - Removed fallback to current_img
- `get_current_active_tab_info` (vers 2) - Uses tab widget exclusively

**Key Fix**: Validation now checks the actual tab widget data instead of main_window.current_img

### 2. file_validation.py (Version 1)
**Location**: apps/methods/file_validation.py
**Purpose**: Universal file validation that works with IMG, COL, and TXD files

**Functions**:
- `validate_img_file()` - For IMG-only operations
- `validate_col_file()` - For COL-only operations
- `validate_txd_file()` - For TXD-only operations
- `validate_any_file()` - For operations that work with any file type
- `get_selected_entries_for_operation()` - Validates AND gets selected entries

**Update**: - November 15, 2025
- ✅ Dynamic file type detection
- ✅ Proper error messages per file type
- ✅ Works with tab system automatically
- ✅ No more hardcoded "Current tab does not contain an IMG file"


**Fixed**: - November 14, 2025
- Sussussfully fixed the tab systen, each img, col and txd gets its own tab.
- ✅ SVG icons integration for the img factory app.

**Fixed**: - November 11, 2025
- Sussussfully moved img Factory to its new location with all the other tools.
- ✅ moved all file paths from methods to apps.methods
- ✅ moved all file paths from core to apps.core
- ✅ moved all file paths from components to apps.components
- ✅ moved all file paths from debug to apps.debug
- ✅ Added better tab handling

## October 2025 - small break. 

**Fixed**: - Oct 24, 2025
- app_settings_system updated, Theme save function repaired
- ✅ Added all QT6 colors, no more buggy looking app windows. 
- ✅ Added Gadgets tab, Customizable gadgets, buttons and scrollbars.

**Added**: - Oct 22, 2025
- New color variables for complete theme support:
- ✅ button_pressed - Pressed button state color
- ✅ selection_background - Selection highlight color for tables/trees
- ✅ selection_text - Text color for selected items
- ✅ table_row_even - Even row background color
- ✅ table_row_odd - Odd row background color

- Oct 22, 2025
- ✅ update_themes_script.py:
- ✅ get_smart_colors_for_theme() - Added base colors and new calculated colors
- ✅ Updated script output messages (removed emojis, using brackets)
- ✅ Script now ensures all 17 base colors exist in theme files

- ✅ utils/app_settings_system.py:
- ✅ get_theme_colors() #vers 2 - Added fallback support for missing colors
- ✅ _get_hardcoded_defaults() #vers 1 - NEW METHOD - Returns complete default color set
- ✅ _generate_stylesheet() #vers 1 - NEW METHOD - Shared stylesheet generator
- ✅ get_stylesheet() #vers 4 (AppSettings class) - Now calls _generate_stylesheet()
- ✅ get_stylesheet() #vers 4 (SettingsDialog class) - Now calls _generate_stylesheet()
- ✅ Updated stylesheet to use new color variables (button_pressed, selection_background, selection_text)

- ✅ components/File_Browser/dolphin_dialog.py - NEW FILE:
- ✅ Complete Dolphin-style file browser dialog
- ✅ Replaces native Qt dialogs with themed custom browser
- ✅ Full theme integration from IMG Factory
- ✅ SVG icons (no emojis)
- ✅ Features: single/multi-select, create folder, rename, delete, properties
- ✅ Places sidebar with common locations
- ✅ Project Folders sidebar (replaces Devices)
- ✅ File preview with system command integration (file/mdls/PowerShell)

**Fixed**: - Oct 22, 2025
- ✅ Black rows in file dialogs on light themes (native Qt dialog theme conflict)
- ✅ Missing color definitions causing fallback to hardcoded values
- ✅ Inconsistent selection colors across widgets
- ✅ Button pressed state not using theme colors

**Updated**: - Oct 22, 2025
- ✅ 5 theme JSON files updated with missing color variables
- ✅ 26 theme files already had complete color sets
- ✅ All 31 themes backed up to themes_backup/


### October 22, 2025 - COL Viewer Complete
**Added**:
- ✅ Complete COL 3D Viewer from scratch
- ✅ COL_Parser.py - Clean parser (no legacy bugs)
- ✅ COL_Materials.py - Material database (214 materials)
- ✅ col_viewer.py - OpenGL 3D viewport
- ✅ col_viewer_integration.py - Right-click integration
- ✅ Material groups organized by type
- ✅ Auto game detection (GTA III/VC/SA)
- ✅ Theme integration support
- ✅ Camera controls (orbit, pan, zoom)
- ✅ Complete documentation

**Features**:
- View COL files in 3D
- Show mesh, spheres, boxes, bounds
- Material names display
- Right-click context menu
- Theme-aware colors
- 3DS Max style controls

---
  
## September 2025

### September 4, 2025 - Dump Command Fix
**Fixed**:
- ✅ Dump command has been fixed
- ✅ Proper file dumping functionality
- ✅ Error handling improved

---

## August 2025

### August 26, 2025 - Rebuild System
**Fixed**:
- ✅ Rebuild system is fixed
- ✅ Rebuild all now works with menu
- ✅ Rebuild open tabs option
- ✅ Rebuild folder contents option
- ✅ Better progress feedback

---

### August 15, 2025 - Export & Dump Functions
**Fixed**:
- ✅ Fixed Export functions
- ✅ Fixed Dump functions
- ✅ Better error handling

**Removed**:
- ❌ Quick Export (replaced with improved Export)

---

### August 14, 2025 - IDE Editor & Menu
**Fixed**:
- ✅ IDE Editor - Updated and bugs fixed
- ✅ Menu Options fixed
- ✅ Better IDE file handling
- ✅ Improved menu navigation

---

### August 12, 2025 - COL Editor Core
**Fixed**:
- ✅ Col Editor - Core utility ready
- ✅ Collision system restored
- ✅ Collision system working
- ✅ Basic COL editing functional

**Note**: This was the foundation. October 2025 COL Viewer is complete rewrite.

---

### August 10, 2025 - Tab System
**Fixed**:
- ✅ Tab system for IMG's fixed
- ✅ Close first tab fixed
- ✅ Multipl**Fixed**:e tabs work properly
- ✅ Tab switching improved

---

### August 9, 2025 - Startup System
**Fixed**:
- ✅ Init startup order fixed
- ✅ Smoother IMG loading
- ✅ Better initialization sequence
- ✅ Reduced startup errors

---

### August 7, 2025 - Theme System Update
**Fixed**:
- ✅ Light/Dark theming system updated
- ✅ core/theme_integration.py improved

**Partial Fix**:
- 🔶 Import function needs work
- 🔶 import_via ide error handling
- 🔶 Still needs additional work (see TODO.md)

**Still Needs Work**:
- Theme system needs adjusting for other styles
- More theme variations needed

---

### August 6, 2025 - Multiple Fixes
**Fixed**:
- ✅ File Window Display List
- ✅ Status Window theming
- ✅ File Window Theming
- ✅ Reload function works again
- ✅ Status/Progress Bar fixed and moved to methods/Progressbar.py

**Removed**:
- ❌ Just Green Theme Base
- ❌ Rebuild_As removed from all files

**Added**:
- ✅ New theme functions
- ✅ Save Entry menu option
- ✅ Shared progressbar function

**Theme Changes**:
```json
// Added Save Entry with themed colors
{
  "text": "Save Entry...",
  "icon": "document-save-entry",
  "action": "save_img_entry",
  "color": "#E8F5E8"
}
```

---

### August 4, 2025 - Testing & Verification
**Checked**:
- ✅ Loading single IMG
- ✅ Loading multiple IMG
- ✅ Closing single IMG  
- ✅ Closing multiple IMG
- ✅ All core operations verified

---

## July 2025

### July 31, 2025 - UI Improvements
**Changed**:
- ✅ Rebuild_As removed
- ✅ "Save Entries" seemed more logical
- ✅ Update_list renamed to refresh_table

**Old Code**:
```python
("Refresh", "update", "view-refresh", "#F9FBE7", "refresh_table")
```

**New Code**:
```json
{
  "text": "Refresh",
  "action": "update",
  "icon": "view-refresh",
  "color": "#F9FBE7"
}
```

**Reason**: Better naming convention, more logical structure

---

### July 2025 - Project Start
**Initialized**:
- ✅ IMG Factory 1.5 project started
- ✅ New changelog system
- ✅ Clean code approach
- ✅ No legacy bugs philosophy
- ✅ Proper documentation standards

---

## Version History Summary

### Version 1.5 (Current - October 2025)
**Major Features**:
- Complete COL 3D Viewer
- Material database (214 materials)
- Theme system improvements
- Better file operations
- Enhanced error handling
- Comprehensive documentation

**Line Count**: ~70KB of clean code for COL viewer alone
**Files Added**: 10+ new components
**Bugs Fixed**: 20+ issues resolved


### Version 1.0-1.4 (July-September 2025)
**Foundation Work**:
- Core IMG functionality
- Basic COL support
- Theme system foundation
- File operations
- UI improvements
- Menu system
- Tab management

---

## Statistics

### June 2025
- **Conception**: Img Factory 1.4 - X-Seti 
- **Successer to**: Img Factory 1.2 - MexUK
- **Revision**: Img Factory 1.3 (Patched) MexUK / X-Seti
- **Proof of conception**: Img Factory 1.4 was mean't to be a stand alone img editor: Plan and Simple.

### June 2025
- **Conception**: Img Factory 1.5 - X-Seti 
- **Proof of conception**: IMG Factory 1.5 main aim is to replace all existing gta tools.

### August 2025
- **Issues Fixed**: 15+
- **Features Added**: 10+
- **Code Cleaned**: Multiple files
- **Documentation**: Updated

### September 2025
- **Issues Fixed**: 5+
- **Features Added**: 3+

### October 2025  
- **Major Feature**: COL Viewer (complete)
- **Files Created**: 10+
- **Documentation**: 6 files
- **Materials Added**: 214 definitions

---

## Naming Conventions Applied
Throughout development, these rules have been enforced:

✅ **DO USE**:
- Simple, clear names
- Version numbers on methods
- Proper headers

❌ **DO NOT USE**:
- "Enhanced"
- "Fallback" 
- "Improved"
- "Fixed"
- "Fix"
- "Patch"
- "Patched"
- "Updated"
- "Integrated"
- "Clean"

**Reason**: Avoid confusion and duplication

---

## Known Issues (Moving to TODO)

Items from old changelog moved to TODO.md:
1. Tab system export/dump issues
2. Export combining files incorrectly
3. Dump function needs same logic as export
4. COL dialog hardcoded backgrounds
5. Import via IDE errors
6. Folder import options needed
7. Text file import needed
8. Drag and drop support
9. Highlighting function inaccuracy
10. Save Entry function issues
11. Theme switching from first page

See `TODO.md` for complete task list.

---

## Development Philosophy

**Established Standards**:
1. ✅ Clean code - no legacy bugs
2. ✅ No fallback code - works or doesn't
3. ✅ No patch files
4. ✅ Simple, clear naming
5. ✅ Check for duplicates first
6. ✅ Files under 90k
7. ✅ Proper version tracking
8. ✅ Complete documentation
9. ✅ User-first approach
10. ✅ Community-focused

---

## Contributors

**Primary Developer**: X-Seti (2025)
**Original COL Data**: Steve M., illspirit (2005)
**Community**: Testing and feedback

See `Credits.md` for complete attribution.

---

## Next Release

See `TODO.md` for planned features and fixes.

**Target Areas**:
- Tab system improvements
- Export/Dump fixes
- Theme system enhancements
- Import system improvements
- DFF texture mapping (future)

---

**Last Updated**: October 22, 2025
**Total Commits**: 100+ improvements
**Lines of Code**: 10,000+ (clean, documented)
**Community Impact**: Ongoing

---

### Build 78-95 — DFF Texture List, IDE Cross-Reference, Missing TXD Scanner

**New files**:
- apps/core/dff_texlist.py — RW chunk walker (linear scan), parse_dff_textures, check_txd_in_img, ide_txd_in_img, find_missing_txds
- apps/gui/dff_texlist_dialog.py — DFFTexListDialog, MissingTXDDialog (batch scanner, large-IMG threshold)
- apps/core/img_ide_find.py — find_not_in_ide, find_orphan_txd, find_orphan_col, find_all_col, find_all_dff_in_ide

**Updated**:
- apps/core/right_click_actions.py — show_context_menu v6 (clean layout, SVG icons, submenus per file type); show_dff_texture_list v3 (real parser, IDE xref lookup); _xref_for_img (os.path.commonpath matching)
- apps/components/Dat_Browser/dat_browser.py — project game_root priority over Dir Tree; xref stored per game_root in xref_by_root dict; table updates deferred via QTimer to prevent segfault
- apps/methods/populate_img_table.py — apply_xref_status v2 (Status column updated with In IDE/Not in IDE/Orphan TXD/In COLFILE, detects column by name); IDE Model + IDE TXD hidden columns (cols 9/10 for standard layout); _set_cell guard
- apps/methods/gta_dat_parser.py — xref tagged with game_root
- apps/gui/gui_menu.py — Tools > Find in IDE/COL submenu (5 entries)
- apps/components/Img_Factory/imgfactory.py — column count 9->11 for standard layout, 10->12 for LVZ/DTZ

**Fixes**:
- Segfault from column out-of-bounds access (_set_cell guard, deferred xref apply)
- IDE TXD check was checking texture names not the IDE-declared TXD name
- DAT Browser was using Dir Tree last-browsed path instead of project game_root
- xref game mismatch (VC files showing orphan when SA xref loaded) — os.path.commonpath fix

---

### Builds 162–196 — TXD Workshop overhaul, COL Workshop fixes, PyInstaller support

**Session**: March–April 2026 (Claude AI pair programming)

---

#### TXD Workshop (txd_workshop.py)

**Parser fixes (Build 163–165, 178–180, 189):**
- COL1 parse order fixed (skip-4 after spheres, before boxes)
- COL2/3 SA: 5 bugs fixed vs DragonFF reference (block_base, flags field, offset order, vertex count, multi-model advance)
- PAL4 nibble order: high nibble = first pixel
- DXT5 alpha: correct 6/4 intermediates
- GTA3/VC palette RGBA vs SA BGRA (`palette_is_bgra` flag)
- PAL8 pixel offset: palette raw + pixel data 4-byte size prefix
- **Build 189**: D3D9 SA textures (platform_id=9) wrongly detected as DXT1 — D3D8 `platform_prop==1/3/5` check now guarded by `platform_id==8`
- **Build 189**: Name/mask fields: `find(b'\x00')` first-null termination instead of `rstrip` — fixes garbled alpha names from garbage bytes

**Navbar buttons (Build 184–188):**
- Flip/Rotate: pure Python pixel loops replaced with PIL `Image.transpose()` (instant vs frozen)
- Thumbnail (col 0) now refreshed after flip/rotate/filters — was only updating text col 1
- `_reload_texture_table` v4: restores row selection after rebuild
- Copy/Paste/Clone/Delete: selection restored after table reload
- `_convert_texture` v3: actual PIL conversion for all 8 formats (was only setting format flag)
- `_edit_main_texture` v2: selects texture in parent workshop, raises window
- Removed duplicate `MipmapManagerWindow` class (428 dead lines)
- `edit_btn` removed from `_update_all_buttons` (local var, not `self.X`)
- **Build 188**: Icon panel buttons never enabling — text panel overwrites `self.X` refs; `_set_transform_buttons_enabled()` now walks `findChildren(QPushButton)` on both panels

**Import button (Build 187):**
- Always enabled (was disabled until TXD loaded)
- Single file + selected texture: Replace/Add/Cancel dialog
- Replace: LANCZOS resample to original dims, keep format/name
- `_validate_texture_dimensions` defined (was called but missing → AttributeError on every import)
- New texture dict includes all required fields (mipmap_levels, raster_format_flags, etc.)

---

#### COL Workshop (col_workshop.py)

**Icon panel buttons (Build 190):**
- Same overwrite bug as TXD: `_set_col_buttons_enabled()` walks both panels via `findChildren`
- `surface_type_btn` and `build_from_txd_btn` wired to handlers (both panels)

**Delete/wrapper crash (Build 191):**
- 22 alias wrappers: `(*a, **kw)` → `(*_, **__)`, drop Qt signal args before forwarding
- Qt `clicked` signal passes `bool(checked)` — was forwarded to methods taking only `self` → TypeError + core dump

**Material editor (Build 191–196):**
- Three modes: Apply to Selected Faces / Apply to ALL Faces / Enter Paint Mode
- Shows current face material at top of dialog
- Undo pushed before every paint operation
- Paint toolbar (Build 192–196): replaces yellow HUD text banner
  - Material dropdown with 16×16 colour swatch icons per item
  - 22×22 colour swatch label beside combo (updates live)
  - ↩ Undo button, ✕ Exit Paint button
  - **Build 196**: toolbar is a floating overlay parented to COLWorkshop, positioned via `mapToGlobal` over viewport (fixes Qt layout reflow issue)
  - **Build 196**: 🖌 Paint | 💧 Dropper (pick material, auto-reverts) | ▣ Fill (flood same-material faces) tools

**Right-click face context menu (Build 194):**
- Right-click a face in viewport (normal or paint mode): info header with colour icon, Copy material, Paste material (shows clipboard value), Apply to N selected faces, Clear this face, Clear all faces, Open material editor
- All mutations push undo; right-click on empty space = rotation drag (unchanged)

**Large file support (Build 190):**
- Files >64 MB: `mmap.mmap(ACCESS_READ)` — no 2GB RAM spike
- Progress reporting every 5% + `QApplication.processEvents()`
- >512 MB: confirmation dialog; >32 MB: WaitCursor
- Sanity limits raised: vertices/faces 200k→2M, spheres/boxes 10k→50k

**Stubs implemented (Build 185):**
- `_convert_surface`: version change dialog (COL1/2/3)
- `_build_col_from_txd`: scan TXD → create stub COL models
- `_show/_create/_remove_shadow_mesh`: full shadow mesh management
- `_compress_col`: informative; `_uncompress_col`: reload from disk
- `_show_shaders_dialog`: wireframe/solid/painted preset picker

---

#### PyInstaller support (Build 195)

- `imgfactory.spec` created with `PyQt6.QtNetwork` in hiddenimports (file:// protocol handler), `apps/` and `assets/` in datas, WebEngine excluded (~200MB saving)
- `_qurl_from_path()` wrapper in `dragdrop_functions.py`: `os.path.abspath()` before `QUrl.fromLocalFile()` — fixes "unknown protocol file://" in frozen builds
- 4 call sites in dragdrop_functions, 1 in img_browser replaced

---

**Files changed this session:**
- `apps/components/Txd_Editor/txd_workshop.py`
- `apps/components/Col_Editor/col_workshop.py`
- `apps/methods/col_workshop_loader.py`
- `apps/methods/col_workshop_parser.py`
- `apps/methods/dragdrop_functions.py`
- `apps/components/Img_Browser/img_browser.py`
- `imgfactory.spec` (new)


---

#### DFF Parser fix (May 2026)

**Mesh explosion on VC vehicles (dff_parser.py Version 6):**
- RW 0x0C02FFFF morph target layout corrected: bsphere(16)+has_pos(4)+has_nrm(4) header precedes triangle data inside morph target, parser was reading triangles before this 24-byte header giving garbage indices
- Added `_parse_binmesh()` method: EXTENSION chunk (0x03) containing BinMesh plugin (0x050E) was never parsed; BinMesh indices now take precedence over inline triangles when present
- All triangle indices now 100% valid across VC vehicle DFFs (banshee, angel, mule tested)
- Fix applied to all copies: `apps/methods/`, `apps/components/Col_Editor/depends/`, `apps/components/Model_Editor/depends/`

**DFF frame world transform (_DFFGeometryAdapter, model_workshop.py Version 118):**
- `_DFFGeometryAdapter` was using raw local vertex coordinates with no frame transform
- Added `_world_matrix()` static method: walks frame parent chain accumulating rotation matrices and translations
- Each geometry piece (wheels, chassis, extras) now renders at correct world position
- `_display_dff_model` updated to pass `dff_model` and `atomic` to adapter constructor

---

#### COL Workshop sphere fix (May 2026)

**COL1 sphere parsing wrong axis (col_workshop_parser.py Version 9):**
- `parse_spheres` and `parse_spheres_alt` read `center(12) + radius(4)` but COL1 binary stores `radius(4) + center(12)`
- Result was negative/wrong radii and sphere centers displaced by one field width
- Fixed in all 4 copies across Img-Factory-1.6 and Col-Workshop repos
- Verified against vehicles.col binary: all 19 deluxo spheres now have positive radii, centers within vehicle bounds

**Files changed:**
- `apps/methods/dff_parser.py`
- `apps/components/Col_Editor/depends/dff_parser.py`
- `apps/components/Model_Editor/depends/dff_parser.py`
- `apps/components/Model_Editor/model_workshop.py`
- `apps/methods/col_workshop_parser.py`
- `apps/components/Col_Editor/depends/col_workshop_parser.py`
- `apps/components/Model_Editor/depends/col_workshop_parser.py`


---

#### Path Workshop (May 2026)

**New: apps/components/Path_Workshop/path_workshop.py Version 1**
Three tabs covering all VC/SA text path formats:
- Train Paths — train.dat + train2.dat (x,y,z,speed,flags per waypoint, loop terminator)
- Flight Paths — flight.dat/2/3 (VC dodo AI routes, x,y,z,speed)
- Static Paths — spath0.dat VC text format (x,y,z nodes terminated by END)

PathMapCanvas: 2D overhead view with pan (middle/right drag), zoom (wheel), node drag.
Direction arrows on path lines, fit-all [F], labels toggle, radar background loader.
Waypoint panel: full XYZS field editor, add/del/move-up/move-down.
smart_file_router updated: train*.dat, flight*.dat, spath0.dat → Path Workshop.

**Files changed:**
- `apps/components/Path_Workshop/path_workshop.py` (new)
- `apps/methods/smart_file_router.py`


## May 16 2026 - Vehicle Workshop rendering + GTA3/VC/SA texture/wheel fixes

**PAL8 texture decoding (txd_parser.py):**
- GTA3/VC: mip data starts immediately after 88-byte header — no outer size prefix
- Palette is 1024 bytes BGRA, followed by 4-byte pixel size field, then w*h indices
- Previously read 4-byte prefix that doesn't exist → garbage mip_size → wrong data
- Fixed offset: palette=mip_data[:1024], indices=mip_data[1028:1028+w*h]
- SA D3D9 uncompressed: all formats now decode (A8R8G8B8, RGB565, ARGB1555, ARGB4444, L8, A8L8)

**GTA3/VC/SA vehicle IDE wheel data (_parse_sa_vehicles_ide v4):**
- GTA3 uses default.ide (no vehicles.ide), wheel IDs 160-166
- VC uses default.ide, wheel IDs 237-256 (different from GTA3)
- SA uses vehicles.ide, wheel scale in fields [12]/[13], class-based wheel type
- GTA3 field layout: wheelId=[10], wheelScale=[11] (no animFile field)
- VC/SA field layout: animFile at [6], wheelId=[11], frontScale=[12], rearScale=[13]
- dat_browser now caches default.ide as vehicles_ide key for GTA3/VC

**Texture matching (_try_txd_data):**
- Fixed: armytruk8bit (in miss) vs armytruk8bit128 (in TXD) — strip numeric suffix on both sides
- GTA3 txd.img sibling scan for vehicle TXDs not in gta3.img
- SA: vehiclegeneric256.txd etc. searched inside gta3.img by exact name

**TXD Workshop:**
- Segfault fix: cancel_btn.disconnect() → try: cancel_btn.clicked.disconnect()
- Tab name strips streaming suffix (barracks_hli9ksta → barracks)
- Tab name updated to selected TXD name when entry chosen from list
- PAL8 BGRA flag fixed: GTA3/VC PC palette is BGRA not RGBA

**Vehicle Workshop right panel (v3):**
- Compact rows: Wire/Solid/Tex same row, Backface+Grid same row
- Reset+Light same row, Assembly All/Damage/LOD same row
- Play+Speed same row, Wheels+Steer same row
- Model Info collapsible, Edit buttons with icons

**Wheel rendering:**
- Wheels hidden by default, shown with Show Wheels toggle
- Wheel type from IDE numeric ID (exact match)
- Wheel scale from IDE (SA/VC/GTA3)
- Left wheel mirror correct (no X negation after world transform)
- misc.txd + wheels.txd loaded additively for wheel textures
- _get_wheel_geom_data v2: exact frame name match first

**Known bugs to fix (bug day):**
- Double min/close/max buttons in Vehicle Workshop tab
- Car Mods tab label shows "(SA)" for all games
- Edit buttons truncated text (Dummies→Dummie)
- generic.txd loading irrelevant non-vehicle textures
- First model load occasionally shows no textures (GL context timing)

## May 17 2026 - Vehicle Workshop fixes continued

**SA vehicles.ide wheel scale (dat_browser.py):**
- Root cause: vehicles.ide found first, then default.ide overwrote it — break only exited variant loop not fname loop
- Fix: `if key in vdata: continue` prevents overwrite — SA uses vehicles.ide, GTA3/VC use default.ide fallback

**Frame tree checkboxes (vehicle_workshop.py):**
- Missing ItemIsEnabled flag — checkboxes appeared but clicks did nothing
- Fix: explicit flags `ItemIsUserCheckable | ItemIsEnabled | ItemIsSelectable`
- Camera no longer resets on visibility toggle — save/restore yaw/pitch/dist/pan around rebuild
- _hidden_frames filter applied in load_all_geometries (dff_viewport.py)

**Handling.cfg SA boat/plane/bike entries (handling_editor.py):**
- Lines starting with % (boat), $ (plane/heli), ! (bike), & (animation) skipped
- HandlingEntry.from_line v2 — these have different field layouts from cars

**carcols.dat SA format (vehicle_workshop.py):**
- SA uses col/car/end section headers, R,G,B tab-formatted palette
- CarColsParser.load v2 — section state machine, strips # comments, handles SA format

**Wheel size slider:**
- Range expanded to ±30% (was ±10%)
- _wheel_scale_mult applied in load_all_geometries before wheel transform

**Streaming suffix display (model_viewer.py, vehicle_workshop.py):**
- _hli9ksta, _dfheih3 etc. stripped from DFF list display names
- Raw entry.name preserved in UserRole for all file operations

**sentinel.txd reload reduced:**
- Removed duplicate singleShot(500, _auto_load_shared_txds) in _meta_then_wheels
- _toggle_show_wheels already calls _auto_load_shared_txds — was loading 4x per vehicle switch

**Docked-tool settings tab contribution (app_settings_system.py, apps/utils):**
- New SettingsDialog._collect_settings_contributions() - scans main_window.main_tab_widget for any open tab exposing get_settings_contribution() (duck-typed, no specific-tool import) and pulls its tabs + apply callback into the main app Settings dialog
- First consumer: Map Workshop (get_settings_contribution() added in map_workshop.py, split out of the old monolithic _show_workshop_settings) -  "the map workshop settings dialogue when standalone, which isn't available when it's docked with img factory, so we need a way to push those settings into img factory's settings, as extra tabs"
- Any future embedded tool (Model Workshop, COL Workshop, etc.) gets the same integration for free by implementing the same method name
- Each contributed apply callback wrapped individually in _apply_settings so one tool's broken settings logic can't block another's or the dialog's own save

## Older entries (from CHANGELOG.md)

- **Aug 19, 2026** — Added Game Path Presets,  "I'd like to
  add, in [Menu] Project settings -> Game path presets, the locations
  of those games installed on your system, so you can pick them in
  Dat Browser for quick access." GTA III/Vice City/San Andreas only -
  "lets ignore GTASOL for now" means GTASOL is genuinely never one of
  the preset keys at all, not merely hidden from a list that still
  has room for it.

  Investigated the existing DAT Browser first rather than assuming
  what needed building: `detect_game()`/`find_dat_file()` already
  correctly handle all three games' own main DAT filenames (gta3.dat/
  gta_vc.dat/gta.dat) - my own framing ("We know GTAIII uses
  gta3.dat and automatically load the dat file...") was confirming
  already-working behaviour as context for the new feature, not
  describing a gap to fix. What was actually missing was a quick-
  access layer on top - storing each game's install path once instead
  of browsing to it fresh every session.

  New `get_game_path_presets`/`set_game_path_preset` (apps/gui/
  file_menu_integration.py), stored in the same `QSettings("IMG
  Factory", "Project Settings")` group every other project setting on
  that page already uses, rather than a new, separate storage
  mechanism. `set_game_path_preset` only ever stores a known key
  ('GTA3'/'VC'/'SA') - an unrecognised key is silently ignored, same
  "only known keys get stored" convention `MapSettings.set()` already
  uses in Map Workshop, for the same reason: a typo shouldn't create
  a permanent settings entry nothing will ever read back.

  New "Game Path Presets" group added to the existing Project
  Settings dialog (`handle_project_settings`), between the existing
  Override Settings and Quick Actions groups - one row per game, a
  read-only path field plus its own Browse... button, saving directly
  through `set_game_path_preset` the moment a folder's picked.

  New "Presets ▾" button in the DAT Browser's own toolbar, right next
  to the existing Game selector. Reads whatever's actually been saved
  and shows it as a small dropdown menu; picking one populates `_path_
  edit` and the Game combo exactly the way `_browse_game_root` already
  does after a manual folder pick, then auto-loads if that preference
  is already on - reuses that exact, already-established behaviour
  rather than a second, parallel reaction path. With nothing saved
  yet, offers a direct shortcut to open Project Settings instead of
  just showing an empty, unhelpful menu.

  Verified the storage logic directly (no real `QSettings`/Qt app
  available in this sandbox, mirrored with an in-memory substitute):
  empty-state returns nothing, partial presets (some games set, some
  not) return correctly, GTASOL is confirmed to never become a
  storable key regardless of what's passed in, and overwriting an
  existing preset correctly updates it. `ast.parse` clean on all
  three touched files; confirmed via AST no duplicate method
  definitions.

- **Aug 20, 2026** — Tackled all three of my own real TODO
  comments left in the code, then wrote them up here: merged Game
  Path Presets into the DAT Browser's own Game combo, built real
  text-IPL-to-binary-IPL conversion, and made the directory tree
  browser lazy-load.

  **Game combo IS the presets now** (`dat_browser.py`) 
  own comment: "\"GTA III\", \"Vice City\", \"San Andreas\", should be
  the presets. so merge the presets into the game_combo." Selecting
  GTA III/Vice City/San Andreas directly from the Game dropdown now
  checks Menu > Project Settings > Game Path Presets and, if a path's
  been saved for that game, fills it straight into the path field and
  starts loading - no separate button needed any more. Removed the
  "Presets ▾" button and its own menu handler entirely 
  own follow-up note ("this can go, once merged into game_combo"),
  not just hidden. **Caught a real bug while wiring this up**:
  `_browse_game_root` was setting the combo programmatically (after
  detecting a game from a real, manually-browsed folder) without
  blocking signals - my own new preset-population logic would have
  fired on that programmatic change and silently overwritten the
  real, just-browsed path with a stale preset path instead. Fixed by
  blocking signals around that one `setCurrentIndex` call, the same
  pattern the existing Dir-Tree handling in the same method already
  used for the identical reason.

  **Text IPL → Binary IPL conversion is real now** (`map_workshop.py`
  + new `write_binary_ipl_inst_only` in `gta_dat_parser.py`), per
  my own comment: "When working with SA files, have the ability
  to click on a text ipl, convert to binary.ipl. save options, save
  to img file, save to desktop." The menu item calling `_save_ipl_
  data_as_binary` already existed in the code - the method itself
  didn't, so clicking it would have thrown an unhandled error. This
  pass covers "save to desktop" (a plain save dialog); saving
  directly into an open IMG archive is real, separate scope (needs
  IMG write support for adding a brand new entry, which this app
  doesn't currently expose) not attempted here.

  Built directly from `BinaryIPLParser`'s own already-confirmed read-
  side structure - same magic, header size, 40-byte inst record
  layout. Instances only: real binary IPL only ever supports `inst`
  and `cars` sections at all (confirmed via research earlier this
  session) - every other section (cull/zone/path/occl/grge/enex)
  genuinely has no binary representation to convert to, and `cars`
  isn't parsed by this app on the read side either, so there's
  nothing loaded to write for it.

  Real, honest limitation put directly in the confirmation dialog
  itself, not just a code comment: only 2 of the binary header's 18
  fields are actually confirmed from documentation; the other 16 are
  written as 0 here - the most conservative choice available, not a
  verified-correct one. Verified what CAN be verified without a real
  game to test against: wrote synthetic instances (including a real,
  non-identity 45-degree rotation quaternion and negative
  coordinates), round-tripped the result back through this app's own
  already-trusted `BinaryIPLParser`, and confirmed an exact match on
  every single field (model_id, full position, full quaternion, lod_
  index) - plus the empty-instance-list edge case producing a
  correct, valid 76-byte header-only file. That proves the writer's
  own output is internally correct and self-consistent; it does NOT
  prove a real, unmodified game would accept the whole file without
  incident, since the file has never been tested in an actual running
  game - the dialog says so plainly, not just this changelog entry.

  **Directory tree browser now lazy-loads** (`directory_tree_browser
  .py`)  own comment: "The folder list folders need to be
  closed, until the folder is opened to show it's contents." Was
  eagerly recursing 3 whole levels deep on every single load before
  this - for a large real game install's own directory tree, that
  could mean walking and building thousands of tree items the person
  may never even look at, every time a root path was set. `populate_
  tree`/`populate_tree_recursive` now only ever populate one level;
  new `_add_lazy_placeholder` gives any folder with real contents a
  single, cheap placeholder child (via `os.scandir`'s own iterator,
  just checking whether at least one entry exists rather than
  building a full list) so its expand arrow shows without actually
  reading its contents yet. New `_on_tree_item_expanded`, wired to
  both the main tree AND the second (twin-panel) tree - the second
  panel reuses `populate_tree`/`populate_tree_recursive` via a
  temporary `self.tree` swap already in place, but needed its OWN
  `itemExpanded` connection or its own placeholders would have sat
  there forever, never actually populating.

  **Caught and fixed a real, live bug introduced mid-edit**: an
  intermediate version of this same change left one old recursive
  call (`self.populate_tree_recursive(tree_item, item_path, max_depth,
  current_depth + 1)`) referencing `max_depth`/`current_depth` after
  those parameters had already been removed from the method's own
  signature - a `NameError` waiting to happen the moment any real
  folder was actually populated. Caught by the routine `ast.parse`+
  duplicate-definition check immediately after, before being
  presented as finished, and confirmed via direct search afterward
  that zero references to either stale parameter name remained
  anywhere in the file.

  Verified the core lazy-loading logic directly against a real,
  populated directory tree (not just reasoning about it): the "does
  this folder have real contents" check correctly matched real entry
  counts across several real subfolders, correctly returned false for
  a genuinely empty directory and a nonexistent one (no crash), and
  the placeholder-detection logic (used to decide whether an expanded
  folder still needs populating) was checked against 4 real cases
  including the specific edge case of a folder with exactly one REAL
  child rather than a placeholder - confirming the dedicated marker
  flag, not just a child-count-equals-one check, correctly tells the
  two apart.

  The "different View options" half of my own directory-tree
  comment (icons/detailed-list/short-list view modes, "replicating a
  proper file browser") is real, separate scope not started this
  pass.

  `ast.parse` clean on all three touched files; confirmed via AST no
  duplicate method definitions in any of them.

- **Aug 20, 2026** — Consolidated IMG Factory's own config files into
  an app-folder-relative `config/` subfolder,  "lets fix map
  workshop and img factory first since we're working on those" -
  same real fix, same reasoning, already applied to Map/Model
  Workshop just before this.

  New `apps/components/Img_Factory/config/`. `IMGFactorySettings`
  (`apps/methods/img_factory_settings.py`) - its own JSON settings
  (last project/game root, fonts, window mode, panel thresholds,
  etc.) - now writes there via new `_img_factory_config_dir()`, the
  same shared-helper approach already used for Map Workshop, adapted
  for the fact this settings class lives in a shared `apps/methods/`
  module rather than directly inside the one app file it configures -
  navigates from this module's own known location up to `apps/` then
  down into `components/Img_Factory/config/`. Same real-write-test
  fallback to `~/.config/img-factory` if that folder genuinely isn't
  writable.

  ** bug found and fixed along the way**: `IMGFactorySettings`
  had `def set(...)` defined TWICE (once untyped, once with a type
  hint) - the second silently shadowed the first, dead duplicate code
  doing the exact same thing. Removed the redundant one.

  **Made the write atomic**, same real reasoning/fix as `MapSettings`
  earlier today - was a direct `write_text` with no protection
  against a torn write; a crash mid-save could have silently
  corrupted this file the same way, reverting every IMG Factory
  setting at once on the next launch. Now temp file + `os.replace`.

  **Consolidated 4 separate `QSettings(...)` call sites in
  `imgfactory.py`** (window geometry/splitter state via `QSettings(
  "XSeti", "IMGFactory")`, `game_root` via `QSettings("IMG-Factory",
  "IMG-Factory")` - two different native-location (org, app) pairs,
  each creating its own separate `~/.config` subfolder on top of
  several OTHER differently-named ones already found elsewhere in
  this app) into one shared, app-folder-relative `.ini` file via new
  `get_img_factory_qsettings()` - `QSettings.Format.IniFormat` with
  an explicit file path, which is what actually makes this app-
  folder-relative rather than just picking yet another differently-
  worded (org, app) pair. The two groups' own keys never collide
  (`game_root` vs `geometry`/`splitter_state`), so one shared file is
  correct, not a risk.

  Verified directly: path resolution (confirms it lands in `apps/
  components/Img_Factory/config/`), a full save/load round-trip
  through a fresh `IMGFactorySettings` instance simulating a real
  restart, no leftover `.tmp` file after a successful save, `ast.
  parse` + a deep `py_compile` pass on both touched files, and a
  direct search confirming zero remaining old-style `QSettings(...)`
  call sites in `imgfactory.py` outside the explanatory comments.
  `.gitignore` updated for the new `config/` folder.

  **Scope note, not yet done**: the wider, app-wide audit (several
  OTHER differently-named `~/.config/imgfactory*` folders still found
  in `notepad.py`, `open.py`, `file_menu_integration.py`, `file_
  dirtree_browser.py`, `directory_tree_browser.py`, plus 3 stale
  duplicate copies of `img_factory_settings.py` in `Map_Editor`/
  `Model_Editor`/`Col_Editor`'s own `depends/` folders) - my own
  explicit plan is Map Workshop + IMG Factory first (this pass), then
  a second audit pass to convert the remaining apps over, alongside
  whatever other layout/bug/data-saving work still needs doing in
  each.

- **Aug 20, 2026** — Fixed two real bugs in Water Workshop, .per:
  "many issues with Waterpro, first the titlebar should not be
  showing when docked, the other is the parsing of SOL waterpro
  files, you can see this in the image."

  **SOL waterpro.dat parsing** - real, confirmed fix using two real
  uploaded SOL sample files (previously flagged as an honest, unfixed
  gap since only vanilla sample data existed). New `_detile_sol_grid()`
  in `gta_dat_parser.py` - SOL's own real grid data is genuinely
  subdivided into 6x6 separate tiles, each stored as its own
  contiguous block, rather than one flat, row-major grid across the
  whole map the way vanilla SA/VC/III data actually is; `parse_
  waterpro_dat` now detects this (grid_width evenly divisible by 6 -
  vanilla SA/VC/III's own real grid_width of 64 never is) and de-
  tiles both grids using the exact same real logic `water_workshop.
  py`'s own reference tool already uses correctly in its DISPLAY code,
  just never in its own file-parsing code until now.

  Verified directly against both real uploaded SOL files: grid_width
  (384) and all 4 real water level heights (6.0, 68.5435, 46.0, 14.5)
  exactly match the real screenshot   provided. Rendered the de-
  tiled visible/physical grids as real images and confirmed directly
  by eye - a coherent, real map-shaped landmass, not the striped/
  banded, scrambled pattern the real screenshot showed before this
  fix. Confirmed via a regression test that a real vanilla (non-SOL,
  grid_width=64) file is correctly left untouched - 64 isn't evenly
  divisible by 6, so `is_tiled` correctly stays False and the
  existing, already-correct flat-grid reading still applies.

  **Titlebar showing when docked** - a real, confirmed bug directly
  visible in my own screenshot: Water Workshop, docked inside
  IMG Factory, still showing its own full internal titlebar (Menu/
  Settings/title text/undo/info/settings/D) duplicating the outer
  tab's own title. Traced to the shared `_create_toolbar` method -
  builds the toolbar/titlebar unconditionally regardless of docked
  state, despite `self.standalone_mode`/`self.is_docked` already
  existing and already being used for other, smaller decisions in
  that same method (which controls - minimize/maximize/close vs a
  dock/undock button - show at the toolbar's own right end). Added
  `self.toolbar.setVisible(self.standalone_mode)` right before the
  method's own return.

  Real, important discovery made while tracing this: this app's own
  workshop tools deliberately do NOT share one central `GUIWorkshop`
  base class import - `apps/methods/gui_workshop.py` is explicitly
  labelled a TEMPLATE ("DO NOT IMPORT THIS FILE INTO YOUR WORKSHOP...
  Each workshop MUST be standalone and self-contained"), meant to be
  copied into each tool's own folder and maintained independently.
  Water Workshop's own real copy is `apps/components/Water_Editor/
  gui_workshop.py`, not the methods/ one - the actual fix was applied
  there, matching where my own real bug report is. A separate,
  genuinely stale, unused duplicate was also found at `apps/
  components/Water_Editor/depends/gui_workshop.py` (an older Aug 14
  copy, confirmed via direct search that nothing anywhere imports it)
  - noted for a future cleanup pass, not touched now since it's
  already dead code, not the source of this real bug.

  Real, honest scope note: given the deliberate "each workshop owns
  its own copy" design just confirmed, this same titlebar-when-docked
  bug likely exists identically in every other `*_Workshop` tool's
  own copy of this same method too - not fixed here, since my
  own report was specifically about Water Workshop; extending this
  same fix to the other tools would be its own, separate, deliberate
  pass rather than something to guess at doing silently here.

  `ast.parse` clean on both touched files; confirmed via AST no
  duplicate method/function definitions.

- **Aug 20, 2026** — Fixed two real bugs   reported directly.

  **MapSettings save crash** - "Failed to save .../map_workshop.json:
  name 'json' is not defined." A real, genuine oversight from this
  session's own earlier atomic-write fix: `MapSettings._load`/
  `_save_now` (`map_workshop.py`) both use `json.dumps`/`json.loads`
  but neither has its own local `import json`, and this module never
  had one at the top level either (only scattered, method-local
  imports elsewhere in the same file) - settings could never actually
  save at all until this was fixed. Added `import json` at the real
  module level rather than another method-local import, since this
  eliminates the whole class of bug for every current and future
  method in this file, not just these two. Confirmed via direct AST
  inspection that it's a genuine top-level statement (not nested
  inside any function), positioned near the very top of the file, and
  that no local variable anywhere in the file shadows the name within
  `MapSettings`'s own method scopes.

  **Radar Workshop's own titlebar showing when docked** - the same
  real complaint already fixed for Water Workshop, but genuinely
  different here, not the same fix copy-pasted: Radar Workshop's own
  toolbar carries real, functional controls (the Game selector, cols/
  rows spin boxes) that aren't duplicated anywhere else in that
  tool's own UI (confirmed via direct search) - hiding the whole
  toolbar frame the way Water Workshop's own fix did would make those
  genuinely inaccessible while docked, a real regression rather than
  just a cosmetic fix. Hid only the window-chrome-style elements that
  actually duplicate the outer tab's own title/controls (Menu,
  Settings, Undo, Info, Theme/Properties - two of which were
  explicitly hardcoded "show in both standalone and docked" before
  this), leaving the functional Game/cols/rows controls untouched and
  visible either way.

  Caught and fixed a second, real gap in the same pass: the visibility
  check for these 5 elements only ran once, at the tool's own initial
  construction - `_dock_to_main`/`_undock_from_main` (the real,
  already-existing dock/undock toggle methods) never touched them at
  all, so dynamically toggling dock state after the tool was already
  open would have left them stuck at whatever visibility they started
  with, not actually reacting to the real, current dock state the way
  the rest of those same methods already correctly do for the other
  toolbar elements. Added the matching hide/show calls to both
  transition methods so this now works correctly for genuine runtime
  toggling too, not just the tool's own first-load state.

  `ast.parse` clean on both touched files; confirmed via AST no
  duplicate method definitions.

- **Aug 20, 2026** — Fixed two real bugs in the Breakable Objects
  Editor (object.dat),  "Breakable objects editor
  (objects.dat) is showing its titlebar, and the open dialog can go,
  let the user decide to open the objects dat."

  **Titlebar showing when docked** - same real complaint already
  fixed for Water/Radar Workshop, applied here with the same real
  distinction Radar Workshop's own fix needed rather than Water
  Workshop's simpler whole-bar-hide: this tool's own toolbar also
  carries real, essential file actions (Open/Save/Export/Import)
  with no equivalent anywhere else in its own UI - hiding the whole
  frame would make those genuinely inaccessible while docked, a real
  regression. Hid only the window-chrome elements (Menu, Settings,
  title text, Undo, Info, Theme/Properties), left Open/Save/Export/
  Import untouched either way. Confirmed this tool's own `toggle_
  dock_mode` is an inherited no-op stub (never overridden here), so
  - unlike Radar Workshop - no separate dock/undock-transition fix
  was needed; the one, construction-time check is sufficient.

  **Forced Open dialog on startup** - traced to two real places,
  fixed both: (1) `imgfactory.py`'s own real `open_breakable_editor`
  (the actual docked-launch entry point) used to silently pull a
  remembered `object.dat` path from `self.vehicle_data_paths` and,
  if set, auto-load it the instant the tab opened via a `QTimer.
  singleShot` straight into `_open_file` - not a literal dialog
  popup, but the same real effect my report describes: the tool
  deciding to open a file on its own rather than the person choosing
  to. Now genuinely opens empty unless a real, explicit path is
  passed in (e.g. DAT Browser's own "Object" entry, which
  legitimately wants a specific, user-chosen file). (2) The file's
  own `if __name__ == '__main__':` standalone-launch block had a
  real, literal forced `QFileDialog.getOpenFileName(...)` when run
  directly without a path argument - removed for the same reason,
  opens empty instead.

  `ast.parse` clean on all three touched files; confirmed via AST no
  duplicate method definitions.

- **Aug 20, 2026 (cont'd)** — Caught 2 more real bugs in Breakable
  Objects Editor while confirming my own follow-up ("Any needed
  buttons on the title bar when docked can follow the same pattern
  as the other tools") - re-reading `__init__` to confirm the earlier
  titlebar fix was actually correct surfaced two genuine, pre-
  existing problems that fix hadn't caught:

  (1) `self.setup_ui()` was called twice in a row - needlessly
  rebuilding every widget a second time on every single launch.

  (2) A real, significant discovery: `self.toolbar.hide()` used to
  run right after that, unconditionally, whenever opened docked -
  this silently hid the WHOLE toolbar frame regardless of what the
  earlier same-day fix to this tool's own `gui_workshop.py` copy
  actually did (the real, careful per-widget visibility logic hiding
  only Menu/Settings/title/Undo/Info/Theme, deliberately leaving
  Open/Save/Export/Import visible either way) - meaning that earlier,
  more careful fix never actually took effect at all while this line
  still existed; Open/Save/Export/Import were being hidden too, the
  exact regression that fix was specifically built to avoid. Removed
  this line entirely so the real, already-correct per-widget logic
  can finally take effect.

  `ast.parse` clean; confirmed via AST exactly one `setup_ui()` call
  remains and no other `self.toolbar.hide()` call exists in the file.

- **Aug 20, 2026 (cont'd)** — Real, structural fix for the titlebar-
  when-docked problem in Breakable Objects Editor,  "so
  compact buttons, like map/model editor, panes and ribbons is the
  way to go, this way when docked those needed buttons can be added
  to the object pane." A concrete, immediate first step toward that
  broader direction (a full ribbon-architecture rework for every
  workshop tool is real, separate, tracked scope, not attempted here).

  New file-action row in `_build_left_panel` (`breakable_editor.py`) -
  Open/Save/Export/Import, compact style (fixed 18px height, tight
  padding) matching Map/Model Workshop's own established dense-
  button-row convention, the specific reference   named. Lives
  directly in the Objects pane, which is always visible regardless of
  dock state - nothing to conditionally hide or show at all, the
  structural fix rather than another patch on top of the toolbar's
  own visibility logic.

  Toolbar's own matching 4 buttons (`gui_workshop.py`) now hidden
  specifically when docked (visible in standalone mode, unchanged) -
  the pane's own copy covers the docked case now, so showing both
  would just be a duplicate, not extra functionality.

  **Real, separate, pre-existing bug found and flagged honestly, not
  fixed here**: the toolbar's own Save button has `setEnabled(False)`
  called once at construction and is never re-enabled anywhere in
  either file - it's been permanently disabled/non-functional the
  whole time, not something this change introduced. The new pane
  button was deliberately NOT given this same disabled state (plain
  `QPushButton`, enabled by default) - carrying over a known-broken
  starting state into the new pane button would have made it equally
  non-functional, defeating the actual point of moving it there.

  **Also stated honestly, not glossed over**: Export/Import (both the
  toolbar's pre-existing copies and this new pane row) call real,
  already-inherited no-op stubs on this tool's own `gui_workshop.py`
  base class, never overridden by `BreakableEditor` itself - both
  buttons exist and are wired, but genuinely do nothing yet. Kept in
  the new row anyway to mirror the toolbar's own existing 4-button
  set exactly, rather than silently narrowing to only the 2 that
  currently work.

  `ast.parse` clean on both touched files; confirmed via AST no
  duplicate method definitions.

- **Aug 20, 2026** — Found and fixed 2 real, pre-existing bugs in the
  app's own core `IMGFile._rebuild_version2` (`apps/methods/img_core_
  classes.py`) while building a new RadarTex.img export feature in
  Map Workshop and verifying it end-to-end against real data, not
  just trusting the established API surface on faith.

  **Missing VER2 magic header** - this method never wrote the real,
  required 4-byte "VER2" magic at all, anywhere - confirmed directly
  by reading its own code, not assumed from a symptom. Every real
  Version 2 archive this app creates starts with this exact magic
  (`create_version_2`'s own initial write already gets this right),
  but `_rebuild_version2` runs on every single `save_img_file()` call
  after any `add_entry(..., auto_save=False)` batch - so it silently
  overwrote that correct initial header with a file starting directly
  at the directory table instead, every time. This app's own real
  `IMGFile.open()` correctly refuses to recognise a file missing this
  magic as a real Version 2 archive at all - so any archive built via
  this exact, otherwise-correct call sequence (`create_new` ->
  `add_entry(auto_save=False)` x N -> `save_img_file`) was silently
  unreadable by this same app's own reader, not a rare edge case.

  **Wrong, unaligned data start offset** - a real, second bug found
  and fixed alongside the first: the data-start offset used to just
  be `directory_size`, with no account for the real 8-byte header
  that needed adding right alongside the magic fix, and no sector
  alignment either - real Version 2 directory entries store their own
  offsets as sectors (`offset // 2048`), so an unaligned data-start
  would have silently truncated the very first entry's own real
  sector number down to 0, making it overlap the header/directory
  table itself rather than sitting cleanly after it. Fixed to round
  up to the next real 2048-byte sector boundary.

  Verified the actual fix directly, not just that it compiles - a
  real, synthetic 3-entry archive built via `create_new`/`add_entry`/
  `save_img_file`, confirmed the saved file's own first 4 bytes are
  now genuinely `VER2`, and confirmed a completely fresh `IMGFile`
  instance can now actually re-open the archive and see all 3 real
  entries with their correct names - the exact failure mode that
  first surfaced this while testing the new RadarTex.img feature.

  New Map Workshop feature (`apps/components/Map_Editor/map_
  workshop.py`) built on top of this now-fixed core API, .per:
  "I am thinking about creating a RadarTex.img option from Radar_
  Workshop, this way the user can just add the new img file to the
  gta_xx.dat file" - a third right-click option on the Radar button,
  "Export as RadarTex.img", packing every generated tile straight
  into one combined archive using SOL's own real, confirmed 4-digit
  tile naming (`radar0000.txd`...), reusing the same real, already-
  verified `TXDSerializer`-based TXD building this session's earlier
  "Send to TXD Workshop" option already uses (now shared via a new
  `_build_radar_tile_txd_bytes` helper rather than duplicated a third
  time). Also removes `create_new`'s own real, confirmed placeholder
  seed entry (`replaceme.dff`, added automatically to every brand new
  archive so it's never left with zero entries) before adding the
  real tiles, or it would sit alongside them as a genuine, unwanted
  extra entry in the final archive.

  Real, honest limitation stated plainly, not glossed over: `IMGVersion`
  has its own real, dedicated `VERSION_SOL` member ("DIR/img pair
  (SOL)") - genuinely, structurally different from vanilla SA's own
  `VERSION_2` (a single combined file, not a DIR/IMG pair at all) -
  but `IMGFile.create_new()` only actually implements `VERSION_1` and
  `VERSION_2` creation; `VERSION_SOL` has no real creator built
  anywhere in this app yet, confirmed directly. Uses `VERSION_2` here
  as the closest genuinely supported option (SOL is built on the SA
  engine, which does use `VERSION_2` for its own real archives), but
  this is a real, stated assumption, not a confirmed match to SOL's
  own actual archive format - flagged in both the code and the
  feature's own real UI tooltip.

  `ast.parse` clean on all touched files; confirmed via AST no
  duplicate method definitions.

- **Aug 20, 2026** — Fixed a real, hard crash   reported directly:
  "AttributeError: '_TileZoomView' object has no attribute '_get_ui_
  color'... Aborted (core dumped)."

  Confirmed the root cause directly: `RadarGridWidget._get_ui_color`
  only ever used generic, real `QWidget`-level concepts (`self.
  palette()`, `self.app_settings`/`self.main_window.app_settings`) -
  nothing specific to that one class's own state at all - but `_Tile
  ZoomView` (a real, separate sibling `QWidget` subclass, not related
  to `RadarGridWidget` by inheritance) called `self._get_ui_color(...)`
  in its own `paintEvent` with no such method ever defined on it,
  crashing the whole app the moment that widget actually painted.

  Extracted the real logic into a new, shared, module-level `_get_
  ui_color_for(widget, key)` function, then gave `RadarGridWidget` a
  thin delegate to it instead of its own separate copy. Then searched
  the whole file directly for every other real call site of `self.
  _get_ui_color(...)` rather than stopping at the one   actually
  hit - found the exact same real gap already latent in two more
  classes, `_BoredomPuzzle` and `RadarWorkshop` itself (the main
  widget), neither of which had ever defined the method either -
  fixed both proactively with the same thin-delegate pattern, rather
  than leaving them as the next crash waiting to happen the first
  time either one actually painted.

  `ast.parse` clean; confirmed via AST exactly one real `_get_ui_
  color_for` and four real `_get_ui_color` delegates (RadarGridWidget/
  _TileZoomView/_BoredomPuzzle/RadarWorkshop), no accidental
  duplicates.

- **Aug 20, 2026** — Fixed real, confirmed root cause of "the radar
  textures saved back to SA are not rendering in-game."

  `RadarTxdReader.write()` (`apps/components/Radar_Editor/radar_
  workshop.py`) hardcoded `rw_ver=0x1003FFFF` (RenderWare 3.4.0.3 -
  the real, correct version for III/VC/LCS/VCS specifically) as its
  own default, baked into every chunk header the function writes -
  and both real call sites (the tile-resize/rebuild path and `_save_
  file`) called it without ever overriding that default, regardless
  of which game was actually being saved to.

  Confirmed directly against my own real, uploaded sample data,
  not assumed: a real vanilla SA `radar00.txd`'s own actual header
  bytes decode to `0x1803FFFF` (RW 3.6.0.3, SA's own real, correct
  version), while a real tile   had saved back specifically to SA
  had `0x1003FFFF` baked in instead - the exact, confirmed mismatch,
  not a guess.

  Added a real `rw_ver` field to every entry in `GAME_PRESETS` (SA/
  SOL: `0x1803FFFF`; III/VC/LCS/VCS and their Android/iOS/PSP variants:
  `0x1003FFFF`, the version those games' own real engines actually
  expect - not a blanket fix that would have broken saving back to
  III/VC instead). Both real call sites now pass `self._game_preset.
  get('rw_ver', 0x1803FFFF)` explicitly, so the version written
  always matches whichever game is actually the current, real target,
  and `write()`'s own default (only relevant if nothing is passed at
  all) changed to SA's version rather than III/VC's, since SA is the
  more common real target for this function's own two call sites.

  Verified the fix directly, not just that it compiles - built a real
  TXD chunk header the same exact way `write()` does, confirmed its
  own real version bytes now match my own real, uploaded vanilla
  SA `radar00.txd` byte-for-byte at the same offset.

  `ast.parse` clean; confirmed via AST no duplicate function
  definitions, and `self._game_preset` confirmed already in scope at
  both fixed call sites (used extensively elsewhere in the same
  class).
- Nov 14 2026 - DP5: View > Slideshow (open tabs / folder) - Left/Right step, Space plays or pauses a GIF from one view, F fit, Esc close.
- Nov 14 2026 - DP5: Edit > Pick colour to alpha and Drape ribbon icon - click colours to make them transparent (Wand tolerance); open area and selected frames respected; Esc ends.
- Nov 14 2026 - DP5: shapes, gradients and Crop stay adjustable - two handles, drag inside moves, OK/Enter keeps, X/Esc cancels; gradient Flip swaps colours; Crop shows a dimmed box. New depends/dp5_pending_edit.py.
- Nov 16 2026 - DP5: floating selection has scale and rotate handles, OK / X / Flip H / Flip V HUD; Shift keeps proportions or snaps 15 degrees. New depends/dp5_float_handles.py.
- Nov 16 2026 - DP5: symmetry axes draggable by knobs, HUD Off/H/V/Quad/Centre. New depends/dp5_symmetry.py.
- Nov 16 2026 - DP5: View > Brush bar - on-canvas size, opacity and strength sliders. New depends/dp5_brush_bar.py.
- Nov 16 2026 - DP5: Ctrl+click with Stamp floats it with scale/rotate handles; click away or OK places it.
- Nov 16 2026 - DP5: Perspective corner pins, Camera move start/end boxes, anim brush paste box on canvas; dialogs now stay open. New depends/dp5_dialog_handles.py.
- Nov 16 2026 - Emojis removed from all code outside DP5 Workshop (324 in 50 files); buttons now use SVG icons, tags use text. Unicode arrows and the Map Editor favourite star kept.
- Nov 16 2026 - App icons in the coloured-tile style for Model, DP5, Radar, Data, Cutscene and Weapon (welcome screen, window icons). Old line icons kept as cutscene_line_icon, weapon_line_icon. Icon sets later.
- Nov 16 2026 - Right panel buttons use the tile app icons (DP5, Model, Data, Radar, Weapon, Cutscene). New tile icons: Model Viewer, IMG Browser, AI Workshop. Old AI circle icon kept as ai_circle_icon.
- Nov 16 2026 - Right panel: tile icons for IFP, DAT, IDE, Dir tree, Cull zones, Carcols, Weather, GXT and Menu so every tool matches.
- Nov 16 2026 - DP5: dock separators now 8px grip (resizable); user palette cell size default 8px; wrap-to-area toggles for user and image palettes in Settings.
- Nov 16 2026 - DP5 Bitmaps panel: seven icon buttons in one row incl. DP5 Settings; full dock width.
- Nov 16 2026 - DP5: right-click on docks now opens the shared ribbon menu, replacing Qt default panel list.
- Nov 16 2026 - DP5: right-column docks can narrow (min width 100); panels clip instead of locking width.
- Nov 16 2026 - DP5: ribbons back to native toolbars round the canvas (inner window) like Model Workshop; menu moves them to window edge.
- Nov 16 2026 - DP5: Image and User palette views keep a 56px minimum so a tabbed or squeezed palette never vanishes.
- Nov 16 2026 - Icons: removed shadowed duplicate get_radar_workshop_icon (later coloured version kept).
- Nov 16 2026 - Dir Tree merged into DAT Browser as 'Dir list' order; Dir Tree button opens it. Detailed/Icons/Compact view toggle added to both (methods/view_modes.py).
- Nov 16 2026 - Dir Tree button removed from right panel; intro card now 'Dir List' (tile icon) opens DAT Browser Dir list.
- Nov 16 2026 - DAT Browser: Dir list buttons now a movable 'Dir' ribbon; sort and view buttons moved onto Load Order title bar; filter rows hide in Dir list.
- Nov 16 2026 - DAT Browser: status line and Filter row now 'Info' and 'Filter' ribbons; Load Order title bar sized for sort and view buttons.
- Nov 16 2026 - Icon view: files show a coloured page icon with extension letters (ext_file_icon); folders keep the folder icon. DAT Browser and Dir list.
- Nov 16 2026 - DAT Browser: Dir List is its own side dock (default right, movable, Tools ribbon toggle); Dir list sort entry removed. Path fields click-toggle short/full; sort box shrinks when narrow. New methods/short_path.py.
- Nov 16 2026 - Icons: added tc_app_icon ([TC] dual-pane Total Commander style) to the SVG hub. DAT Browser Tools ribbon [TC] button opens Dir List with two panes.
- Nov 16 2026 - DAT Browser: Dir List / [TC] dock gets a Full page button; hides load order and tabs, restores on untoggle or close.
- Nov 16 2026 - Dir List twin panels: middle copy column [-->] [<--] [Mirror] [Clone]; Mirror updates older files, extras to Trash or deleted; Clone replaces right with exact copy. New methods/dir_sync.py, twin_copy_column.py.
- Nov 16 2026 - Dir List twin panels: Mirror and Clone run through rsync with progress; retry as root via pkexec on permission errors. Open / Eject buttons extract archives, mount ISO / IMG. Added methods/archive_open.py.
- Nov 16 2026 - Dir List / DAT Browser: panel, tree, menu and view-button icons use the theme colour and update on theme change.
- Nov 16 2026 - Copy column: Dry run toggle; Mirror and Clone only list what they would do.
- Nov 16 2026 - Copy column: Archive (tar.gz, tar.xz, tar.zst, zip, 7z), Connect to another computer (sshfs), Verify (rsync checksum). Connect untested here.
- Nov 17 2026 - App Settings: new Style tab (Default / Amiga Workbench preset, bevelled controls, Amiga title bar). New theme amiga_workbench and methods/ui_style.py.
- Nov 17 2026 - Amiga Workbench preset sets all fonts to Topaz New (bundled Topaznew.ttf).
- Nov 17 2026 - Fonts: added Topaz a500 / a1200, TopazPlus, MicroKnight, MicroKnight Plus, P0T-NOoDLE, mOsOul to the font list.
- Nov 17 2026 - Fonts: Ruby 8 / 12 / 15 converted from AmiKit bitmap fonts to TTF and added to the font list.
- Nov 17 2026 - DP5 Workshop: Icons > Convert Amiga font to TTF (whole name.font or one size). New methods/amiga_font.py.
- Nov 17 2026 - Amiga preset: Workbench gadget images (close/depth/zoom title bar, checkbox, scroll/combo arrows) from AmiKit ColdNowee skin in icons/amiga. Check skin licence before release.
- Nov 17 2026 - Amiga title bar: blue bar, Dopus style close/zoom/depth gadgets drawn in code, header bevels, buttons sized from font; TC bank shows corner mark when right click has an action.
- Nov 17 2026 - Title bar: every button now uses App Settings title bar height/button size (was fixed 35/40 px). Amiga bar is always Workbench blue.
- Nov 17 2026 - Title bar: one normalise pass gives every button the same height (settings value, never shorter than the text); icon-only buttons same width.
- Nov 17 2026 - Amiga gadgets drawn at the full title bar button size, so close, zoom and depth match the other buttons.
- Nov 17 2026 - Amiga gadgets painted over the whole button (style margins made them short); zoom and depth now touch.
- Nov 17 2026 - Amiga preset: bevelled scroll bars, vertical and horizontal, with Workbench arrow buttons at both ends.
- Nov 17 2026 - Scroll bar arrow buttons now win over the theme rules that hid them; shown with Amiga preset or bevels on.
- Nov 17 2026 - Amiga preset: readable tooltips (yellow, black text).
- Nov 17 2026 - ui_style.set_preset: Amiga preset on / off in App Settings (theme, fonts, bevels, title bar). Used by TC Workshop.
- Nov 17 2026 - app_settings_system: dark themes carrying a near-white toolbar, ribbon or title bar colour use their panel colour; missing bar colours follow the theme.
- Nov 17 2026 - ui_style: scroll bar arrows are generated SVG (arrow_svg, scroll_arrows_css) instead of PNG files.
- Nov 17 2026 - File window right-click: Open With, Copy Location, Duplicate, Move to ../, Rotate/Flip, Convert To, Set as Desktop Background, Wastebin, KDE service menus (kde_actions, image_actions). Amiga check box SVG.
- Nov 17 2026 - Right-click: service-menu submenu (Root Actions) shown once, not repeated.
- TODO - TXD Workshop: Image Filters Style (Neo-Noir, B&W, High-contrast, Lego, SDR to HDR) added; test in app
