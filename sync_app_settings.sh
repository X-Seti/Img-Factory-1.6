#!/bin/bash
#this belongs in root /sync_app_settings.sh - Version: 2
# X-Seti - December16 2026 - Copy App Settings from IMG Factory to App-Settings-System and the tools with their own copy
#
# Usage: ./sync_app_settings.sh [folder holding the repos]     (default: the folder IMG Factory is in)
# Other workshops link to App-Settings-System, so they need nothing here.
# Existing themes are never replaced, only missing ones added. Nothing is committed: check, then push as usual.

SRC="$(cd "$(dirname "$0")" && pwd)/apps"
REPOS="${1:-$(dirname "$(dirname "$SRC")")}"
TARGETS=(App-Settings-System Media-Archival-Workshop Morosa-SubSystem TC-Workshop DP5-Workshop Hex-Workshop
         RW_CoreFramework/gui "SOL codebase/RW_CoreFramework/gui")

FILES=(core/theme_utils.py
       methods/{app_fonts,corner_handles,dock_panels,edge_cursor,grip_splitter,img_factory_settings}.py
       methods/{imgfactory_svg_icons,input_bindings,input_bindings_dialog,ribbon_align,titlebar_func}.py
       methods/{ui_sizes,ui_style}.py
       utils/app_settings_system.py
       utils/depends/{App_System_Setting_Svg_icons,appsys_demo_func,appsys_logic_func}.py
       utils/depends/{appsys_panel_test_func,appsys_ui_func,appsys_win_func}.py)

for name in "${TARGETS[@]}"; do
    to="$REPOS/$name/apps"
    [ -d "$to" ] || continue
    if [ -L "$to/utils" ]; then
        echo "$name: linked, skipped"
        continue
    fi
    count=0
    for f in "${FILES[@]}"; do
        cmp -s "$SRC/$f" "$to/$f" && continue
        mkdir -p "$(dirname "$to/$f")"
        cp "$SRC/$f" "$to/$f" && count=$((count + 1))
    done
    for theme in "$SRC"/themes/*.json; do
        base="$(basename "$theme")"
        [[ "${base,,}" == test* || -e "$to/themes/$base" ]] && continue
        mkdir -p "$to/themes"
        cp "$theme" "$to/themes/$base" && count=$((count + 1))
    done
    echo "$name: $count file(s) updated"
done
