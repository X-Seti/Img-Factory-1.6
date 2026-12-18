#!/bin/bash
#this belongs in root /sync_app_settings.sh - Version: 10
# X-Seti - December16 2026 - Copy App Settings from IMG Factory to App-Settings-System and the tools with their own copy
#
# Usage: ./sync_app_settings.sh [folder holding the repos]     (default: the folder IMG Factory is in)
# App-Settings-System gets every file. A tool with its own copy gets App Settings plus the helper files it lacks;
# its own helpers stay. Tools that link to App-Settings-System are skipped.
# Existing themes are never replaced. Nothing is committed: check, then push as usual.
# SYNC_SKIP="repo1 repo2" leaves those repos out (update_all.sh uses it for repos that did not pull).

SRC="$(cd "$(dirname "$0")" && pwd)/apps"
REPOS="${1:-$(dirname "$(dirname "$SRC")")}"

MAIN=(utils/app_settings_system.py
      utils/depends/{App_System_Setting_Svg_icons,appsys_demo_func,appsys_logic_func}.py
      utils/depends/{appsys_panel_test_func,appsys_ui_func,appsys_win_func}.py
      utils/depends/{appsys_gallery_func,appsys_kvantum_write,appsys_theme_read,appsys_theme_write}.py
      utils/depends/{appsys_gadgets,appsys_gadgets_func,appsys_plasma_func,appsys_plasma_style}.py
      utils/depends/{appsys_glass,appsys_glass_func}.py)
HELPERS=(core/theme_utils.py
         methods/{app_fonts,corner_handles,dock_panels,edge_cursor,grip_splitter,img_factory_settings}.py
         methods/{imgfactory_svg_icons,input_bindings,input_bindings_dialog,ribbon_align,titlebar_func}.py
         methods/{ui_sizes,ui_style}.py)

copy() {    # copy <file> <apps folder>: only when different
    cmp -s "$SRC/$1" "$2/$1" && return
    mkdir -p "$(dirname "$2/$1")"
    cp "$SRC/$1" "$2/$1" && count=$((count + 1))
}


# The title bar build number (App_file_version) must match the file's Version: N
main="$SRC/utils/app_settings_system.py"
header=$(head -3 "$main" | grep -o 'Version: [0-9]*' | grep -o '[0-9]*')
number=$(grep -m1 -o '^App_file_version = [0-9]*' "$main" | grep -o '[0-9]*$')
if [ "$header" != "$number" ]; then
    echo "app_settings_system.py: Version $header at the top but App_file_version = $number - make them match first"
    exit 1
fi

for to in "$REPOS"/*/apps "$REPOS"/*/gui/apps "$REPOS"/*/*/gui/apps; do
    [ -f "$to/utils/app_settings_system.py" ] || continue
    [ "$to" -ef "$SRC" ] && continue
    name="${to#"$REPOS"/}"
    name="${name%/apps}"
    if [[ " $SYNC_SKIP " == *" ${name%%/*} "* ]]; then
        echo "$name: not up to date, skipped"
        continue
    fi
    if [ "$to/utils" -ef "$REPOS/App-Settings-System/apps/utils" ] && [ "$name" != App-Settings-System ]; then
        echo "$name: linked, skipped"
        continue
    fi
    count=0
    for f in "${MAIN[@]}"; do copy "$f" "$to"; done
    for f in "${HELPERS[@]}"; do
        [[ "$name" == App-Settings-System || ! -e "$to/$f" ]] && copy "$f" "$to"
    done
    for theme in "$SRC"/themes/*.json; do
        base="$(basename "$theme")"
        [[ "${base,,}" == test* || -e "$to/themes/$base" || ! -e "$to/themes" ]] && continue
        cp "$theme" "$to/themes/$base" && count=$((count + 1))
    done
    echo "$name: $count file(s) updated"
done
