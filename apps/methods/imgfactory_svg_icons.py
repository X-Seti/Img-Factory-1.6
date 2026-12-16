#!/usr/bin/env python3
#this belongs in apps/methods/imgfactory_svg_icons.py - Version: 120
# X-Seti - December17 2025 - Img Factory - Standardized SVG Icons

"""
All icons use consistent format: viewBox only, no fixed dimensions
Scales cleanly from 22x22 to 256x256 - Theme-aware with color parameter support
"""

from PyQt6.QtSvg import QSvgRenderer
from PyQt6.QtGui import QPixmap, QPainter, QIcon, QColor
from PyQt6.QtCore import Qt

##Methods list -
# _create_icon
# _file_io_svg
# add_icon
# add_surface_icon
# alpha_circle_icon
# arrow_down_icon
# arrow_left_icon
# arrow_right_icon
# arrow_up_icon
# ai_app_icon
# ai_circle_icon
# asset_app_icon
# attach_dff_icon
# backface_icon
# backup_now_icon
# batch_convert_icon
# bg_black_icon
# bg_white_icon
# bones_icon
# box_icon
# box_to_mesh_icon
# breakable_app_icon
# browser_app_icon
# brush_freehand_icon
# bug_report_icon
# build_from_dff_icon
# build_img_icon
# build_iso_icon
# bumpmap_ext_icon
# bumpmap_icon
# bumpmap_imp_icon
# burn_disc_icon
# burn_image_icon
# bw_view_icon
# cam_marker_icon
# capture_workshop_icon
# carcols_app_icon
# cast_add_icon
# cast_clear_icon
# cast_export_icon
# cast_game_icon
# cast_import_icon
# cast_remove_icon
# cast_send_icon
# cast_swap_icon
# cast_write_icon
# checkerboard_icon
# chip_icon
# clear_face_groups_icon
# clear_parts_icon
# close_icon
# col_export_icon
# col_import_icon
# col_workshop_icon
# color_picker_icon
# colour_to_alpha_icon
# colour_view_icon
# compact_list_icon
# compress_icon
# controller_icon
# convert_icon
# copy_icon
# copy_lod_icon
# create_face_icon
# create_shadow_icon
# create_texture_icon
# cull_app_icon
# cutscene_app_icon
# cutscene_line_icon
# dat_app_icon
# data_app_icon
# dp5_app_icon
# database_icon
# delay_timer_icon
# delete_face_icon
# delete_icon
# delete_surface_icon
# delete_texture_icon
# delete_vertex_icon
# desktop_capture_icon
# detach_faces_icon
# dff_export_icon
# dff_import_icon
# disc_catalog_icon
# drive_app_icon
# drive_check_icon
# dscan_backup_icon
# dscan_catalog_icon
# dscan_changes_icon
# dscan_discs_icon
# dscan_drives_icon
# dscan_dups_icon
# dscan_errors_icon
# dscan_export_icon
# dscan_find_icon
# dscan_mark_icon
# dscan_pack_icon
# dscan_plan_icon
# dscan_reclassify_icon
# dscan_report_icon
# dscan_smart_icon
# dscan_space_icon
# dscan_undo_icon
# dscan_verify_icon
# duplicate_check_icon
# duplicate_surface_icon
# edit_icon
# eject_drive_icon
# error_watch_icon
# export_cst_icon
# export_csv_icon
# export_icon
# ext_file_icon
# face_groups_icon
# faces_connected_icon
# faces_extrude_icon
# faces_to_box_icon
# file_icon
# fit_icon
# flip_horz_icon
# flip_vert_icon
# folder_icon
# format_convert_icon
# frame_next_icon
# frame_prev_icon
# game_view_icon
# generate_alpha_icon
# generate_mipmaps_icon
# gizmo_axes_icon
# globe_icon
# guide_layer_icon
# gxt_app_icon
# handling_app_icon
# hard_link_icon
# hex_app_icon
# hex_bookmark_icon
# hex_copy_text_icon
# hex_goto_icon
# hex_hash_icon
# hex_insert_bytes_icon
# hex_insert_mode_icon
# hex_offset_base_icon
# hex_save_as_icon
# hex_save_copy_icon
# hex_select_all_icon
# hide_faces_icon
# ide_app_icon
# ifp_app_icon
# import_exchange_icon
# import_icon
# in_place_icon
# info_icon
# invert_alpha_icon
# isolated_verts_icon
# keep_folder_icon
# keep_newest_icon
# keep_oldest_icon
# keep_shortest_icon
# key_all_icon
# key_delete_icon
# key_next_icon
# key_prev_icon
# key_set_icon
# launch_icon
# legal_icon
# light_view_icon
# lighting_icon
# loop_icon
# manage_bumpmaps_icon
# manage_icon
# map_app_icon
# maximize_icon
# mel_app_icon
# menu_app_icon
# merge_files_icon
# mesh_from_shadow_icon
# mesh_icon
# minimize_icon
# mirror_icon
# move_extra_icon
# onion_skin_icon
# open_icon
# optimum_bounds_icon
# package_icon
# paint_icon
# paint_texture_icon
# paste_icon
# model_app_icon
# path_app_icon
# pause_icon
# ped_app_icon
# ped_view_icon
# play_icon
# png_export_icon
# png_import_icon
# prim_select_icon
# properties_icon
# record_icon
# redo_icon
# region_circle_icon
# region_window_icon
# remove_mipmaps_icon
# remove_shadow_icon
# render_mode_icon
# reset_icon
# rotate_ccw_icon
# rotate_cw_icon
# rw_append_icon
# rw_game_convert_icon
# rw_section_size_icon
# rw_texture_list_icon
# rw_userdata_frame_icon
# rw_version_icon
# save_all_icon
# save_icon
# save_selection_icon
# saveas_icon
# scan_drive_icon
# radar_app_icon
# scm_app_icon
# screenshot_icon
# search_icon
# select_inside_icon
# select_material_icon
# select_none_icon
# selection_lock_icon
# settings_icon
# share_blocks_icon
# show_backfaces_icon
# show_face_groups_icon
# show_vertices_icon
# skip_start_icon
# smart_health_icon
# smart_history_icon
# sphere_icon
# sphere_to_mesh_icon
# split_faces_icon
# stop_icon
# surface_scan_icon
# surfaces_from_dff_icon
# svg_edit_icon
# swap_arrows_icon
# swatch_icon
# switch_view_icon
# terrain_app_icon
# terrain_image_icon
# texture_export_icon
# texture_import_icon
# texture_properties_icon
# tc_app_icon
# timecyc_app_icon
# trash_icon
# tree_app_icon
# triad_icon
# txd_export_icon
# txd_import_icon
# txd_workshop_icon
# txd_xbox_icon
# uncompress_icon
# undo_icon
# undo_move_icon
# unhide_faces_icon
# uv_map_icon
# vc_to_sa_icon
# vehicle_app_icon
# viewer_app_icon
# verify_disc_icon
# vertex_position_icon
# video_device_icon
# view_icon
# view_reset_icon
# volume_down_icon
# volume_up_icon
# weapon_app_icon
# weapon_line_icon
# weather_app_icon
# window_capture_icon
# zoom_in_icon
# zoom_out_icon

##class SVGIconFactory -


class SVGIconFactory: #vers 8
    """Factory class for creating theme-aware scalable SVG icons.
    File-first icon loading: place .svg or .png in apps/icons/ to
    override any built-in icon without editing this file."""

    # Shared icons folder — same path works in IMG Factory and all standalones
    _ICONS_DIR = None
    _mono = False          # set while rendering mono ribbon icons

    @staticmethod
    def _get_icons_dir() -> str: #vers 1
        """Return path to apps/icons/, searching upward from this file."""
        import os
        if SVGIconFactory._ICONS_DIR and os.path.isdir(SVGIconFactory._ICONS_DIR):
            return SVGIconFactory._ICONS_DIR
        # Walk up from apps/methods/ to find apps/icons/
        here = os.path.dirname(os.path.abspath(__file__))
        for _ in range(4):
            candidate = os.path.join(here, 'icons')
            if os.path.isdir(candidate):
                SVGIconFactory._ICONS_DIR = candidate
                return candidate
            here = os.path.dirname(here)
        return ''

    @staticmethod
    def _load_from_file(name: str, size: int, color: str = None) -> 'QIcon | None': #vers 1
        """Check apps/icons/name.svg or name.png — return QIcon or None."""
        import os
        icons_dir = SVGIconFactory._get_icons_dir()
        if not icons_dir:
            return None
        # SVG takes priority over PNG
        for ext in ('svg', 'png'):
            fpath = os.path.join(icons_dir, f'{name}.{ext}')
            if not os.path.isfile(fpath):
                continue
            try:
                if ext == 'svg':
                    with open(fpath) as f:
                        svg_data = f.read()
                    if color:
                        svg_data = svg_data.replace('currentColor', color)
                    return SVGIconFactory._create_icon(svg_data, size, color)
                else:
                    from PyQt6.QtGui import QPixmap, QIcon
                    from PyQt6.QtCore import Qt
                    pm = QPixmap(fpath).scaled(
                        size, size,
                        Qt.AspectRatioMode.KeepAspectRatio,
                        Qt.TransformationMode.SmoothTransformation)
                    return QIcon(pm)
            except Exception as e:
                print(f"[SVGIconFactory] icon file error {fpath}: {e}")
        return None

    @staticmethod
    def _create_icon(svg_data: str, size: int = 20, color: str = None,
                      bg_color: str = None, accent_color: str = None) -> QIcon: #vers 4
        """Create QIcon from SVG data with optional coloured background square.
        accent_color, if given, substitutes a second token 'currentAccent' in
        the SVG, separate from 'currentColor' — used by two-tone icons (e.g.
        snap target icons: magnet base in the normal icon colour, pictogram
        overlay in the theme accent colour, mirroring 3ds Max's red-base/
        white-overlay snap icon convention while staying theme-driven)."""
        if color is None:
            if hasattr(SVGIconFactory, "_cached_color"):
                color = SVGIconFactory._cached_color
            else:
                color = "#000000"

        svg_data = svg_data.replace("currentColor", color)
        if SVGIconFactory._mono:                    # mono: every fixed colour becomes the icon colour
            import re
            svg_data = re.sub(r'(fill|stroke|stop-color)="#[0-9a-fA-F]{3,8}"',
                              lambda m: f'{m.group(1)}="{color}"', svg_data)
        if accent_color:
            svg_data = svg_data.replace("currentAccent", accent_color)
        else:
            # No accent given — fall back to the same colour as the base,
            # so two-tone icons still render sensibly (just monochrome)
            # rather than leaving a literal unresolved token in the SVG.
            svg_data = svg_data.replace("currentAccent", color)

        # Inject bg rect + rounded corners before icon paths if bg_color given
        if bg_color:
            # Extract inner content from <svg ...> tag
            import re
            inner = re.sub(r'<svg[^>]*>', '', svg_data, count=1).replace('</svg>', '').strip()
            svg_data = f'''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
  <rect x="0.5" y="0.5" width="23" height="23" rx="4" ry="4" fill="{bg_color}" stroke="none"/>
  {inner}
</svg>'''

        try:
            renderer = QSvgRenderer(svg_data.encode())
            if not renderer.isValid():
                print(f"[SVGIconFactory] invalid SVG (first 300): {svg_data[:300]}")
                return QIcon()

            pixmap = QPixmap(size, size)
            pixmap.fill(Qt.GlobalColor.transparent)
            painter = QPainter(pixmap)
            renderer.render(painter)
            painter.end()
            return QIcon(pixmap)
        except Exception as e:
            print(f"Error: {e}")
            return QIcon()
    
    @staticmethod
    def set_theme_color(color: str):
        """Set cached theme color for icons"""
        SVGIconFactory._cached_color = color

    @staticmethod
    def clear_cache():
        """Clear the cached theme color so next icon call re-reads from theme."""
        if hasattr(SVGIconFactory, '_cached_color'):
            del SVGIconFactory._cached_color


# - PLAYBACK CONTROL ICONS

    
    @staticmethod
    def launch_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Play/Launch icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor" d="M8 5v14l11-7z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def stop_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Stop icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="6" y="6" width="12" height="12" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def pause_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Pause icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="6" y="5" width="4" height="14" fill="currentColor"/>
            <rect x="14" y="5" width="4" height="14" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def bones_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Stick-man bones - joints and limbs"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="4" r="2" fill="none" stroke="currentColor" stroke-width="1.6"/>
            <path d="M12 6v7M12 8l-5 3M12 8l5 2M12 13l-4 8M12 13l4 8" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <circle cx="12" cy="8" r="1.4" fill="currentColor"/><circle cx="12" cy="13" r="1.4" fill="currentColor"/>
            <circle cx="7" cy="11" r="1.4" fill="currentColor"/><circle cx="17" cy="10" r="1.4" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def frame_next_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Next frame - play bar with step line"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M6 5 L15 12 L6 19 Z" fill="currentColor"/><rect x="16" y="5" width="2.5" height="14" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def frame_prev_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Previous frame - step line with reverse bar"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M18 5 L9 12 L18 19 Z" fill="currentColor"/><rect x="5.5" y="5" width="2.5" height="14" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def _file_io_svg(letters: str, export: bool) -> str: #vers 1
        """File type letters over a tray; blue arrow out (export) or red arrow in (import)."""
        arrow = ('<path d="M12 22v-8M8.5 17.5L12 14l3.5 3.5" stroke="#3B8FE0"' if export else
                 '<path d="M12 14v8M8.5 18.5L12 22l3.5-3.5" stroke="#E04848"')
        return f'''<svg viewBox="0 0 24 24">
            <text x="12" y="10" text-anchor="middle" font-family="DejaVu Sans, Arial, sans-serif"
                  font-size="8.5" font-weight="bold" fill="currentColor">{letters}</text>
            <path d="M3 15v5a1.5 1.5 0 001.5 1.5h15A1.5 1.5 0 0021 20v-5" stroke="currentColor" stroke-width="1.8"
                  fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            {arrow} stroke-width="2.4" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''

    @staticmethod
    def dff_export_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """DFF export: letters over a blue arrow out"""
        return SVGIconFactory._create_icon(SVGIconFactory._file_io_svg("DFF", True), size, color)

    @staticmethod
    def dff_import_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """DFF import: letters over a red arrow in"""
        return SVGIconFactory._create_icon(SVGIconFactory._file_io_svg("DFF", False), size, color)

    @staticmethod
    def txd_export_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """TXD export: letters over a blue arrow out"""
        return SVGIconFactory._create_icon(SVGIconFactory._file_io_svg("TXD", True), size, color)

    @staticmethod
    def txd_import_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """TXD import: letters over a red arrow in"""
        return SVGIconFactory._create_icon(SVGIconFactory._file_io_svg("TXD", False), size, color)

    @staticmethod
    def col_export_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """COL export: letters over a blue arrow out"""
        return SVGIconFactory._create_icon(SVGIconFactory._file_io_svg("COL", True), size, color)

    @staticmethod
    def col_import_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """COL import: letters over a red arrow in"""
        return SVGIconFactory._create_icon(SVGIconFactory._file_io_svg("COL", False), size, color)

    @staticmethod
    def png_export_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """PNG export: letters over a blue arrow out"""
        return SVGIconFactory._create_icon(SVGIconFactory._file_io_svg("PNG", True), size, color)

    @staticmethod
    def png_import_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """PNG import: letters over a red arrow in"""
        return SVGIconFactory._create_icon(SVGIconFactory._file_io_svg("PNG", False), size, color)

    @staticmethod
    def game_view_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Game view - 4:3 screen with side bars and a camera"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1.5" y="4" width="21" height="15" rx="1.5" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <path d="M1.5 5.5v12M22.5 5.5v12" stroke="currentColor" stroke-width="4"/>
            <rect x="7" y="9" width="7" height="5.5" rx="1" fill="currentColor"/>
            <path d="M14 11l3.5-2v6.5L14 13.5z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def skip_start_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Back to start - bar with two reverse triangles"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3.5" y="5" width="2.5" height="14" fill="currentColor"/>
            <path d="M13 5L6.5 12L13 19ZM20.5 5L14 12L20.5 19Z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def in_place_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """In place - figure pinned to a spot"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="4" r="2" fill="currentColor"/>
            <path d="M12 7v7M8 10h8M12 14l-3 5M12 14l3 5" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <ellipse cx="12" cy="20.5" rx="6" ry="1.6" fill="none" stroke="currentColor" stroke-width="1.4"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def key_all_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Key all bones - row of keyframe diamonds"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M5 7 L9 12 L5 17 L1 12 Z M12 7 L16 12 L12 17 L8 12 Z M19 7 L23 12 L19 17 L15 12 Z" fill="currentColor"/>
            <path d="M3 20h18" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def key_delete_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Delete key - diamond with cross"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 3 L20 12 L12 21 L4 12 Z" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <path d="M9 9l6 6M15 9l-6 6" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def key_next_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Next key - arrow to diamond"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 12h9M9 8l4 4-4 4" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <path d="M18 7 L22 12 L18 17 L14 12 Z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def key_prev_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Previous key - diamond and back arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 12h-9M15 8l-4 4 4 4" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <path d="M6 7 L10 12 L6 17 L2 12 Z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def key_set_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Set key - filled keyframe diamond"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 3 L20 12 L12 21 L4 12 Z" fill="currentColor"/>
            <path d="M12 8v8M8 12h8" stroke="#ffffff" stroke-width="1.6" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def loop_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Loop - circular arrows"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M5 12a7 7 0 0 1 12-5" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <path d="M19 12a7 7 0 0 1-12 5" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <path d="M17 3v4h-4M7 21v-4h4" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def onion_skin_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Onion skin - faded figures either side of a solid one"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <g fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round">
                <g opacity="0.35"><circle cx="5" cy="5" r="1.6"/><path d="M5 7v6M5 13l-2 6M5 13l2 6"/></g>
                <g opacity="0.35"><circle cx="19" cy="5" r="1.6"/><path d="M19 7v6M19 13l-2 6M19 13l2 6"/></g>
                <circle cx="12" cy="4.5" r="2"/><path d="M12 7v7M9 10h6M12 14l-3 6M12 14l3 6"/>
            </g>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def ped_view_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Ped view - figure inside a turning arrow (front / right / back / left)"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <g fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round">
                <circle cx="12" cy="6.5" r="1.8"/><path d="M12 8.5v5M9.5 10.5h5M12 13.5l-2 4M12 13.5l2 4"/>
                <path d="M3.5 12a8.5 8.5 0 0 0 15 5.5"/><path d="M20.5 12a8.5 8.5 0 0 0-15-5.5"/>
            </g>
            <path d="M19.5 14.5l-1 3.6-3.5-1z M4.5 9.5l1-3.6 3.5 1z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def play_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Play - right triangle"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M7 5 L19 12 L7 19 Z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

# - FILE & FOLDER ICONS

    @staticmethod
    def folder_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Folder icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M10,4H4C2.89,4 2,4.89 2,6V18A2,2 0 0,0 4,20H20A2,2 0 0,0 22,18V8C22,6.89 21.1,6 20,6H12L10,4Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def save_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Save/floppy icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M15,9H5V5H15M12,19A3,3 0 0,1 9,16A3,3 0 0,1 12,13A3,3 0 0,1 15,16A3,3 0 0,1 12,19M17,3H5C3.89,3 3,3.9 3,5V19A2,2 0 0,0 5,21H19A2,2 0 0,0 21,19V7L17,3Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def save_all_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Save all - floppy disk with ALL on its label"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M2.5 2.5h15l4 4v15h-19z" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round"/>
            <rect x="6" y="2.5" width="9" height="4" fill="currentColor"/>
            <text x="12" y="19.5" font-size="10" font-weight="bold" font-family="Arial, sans-serif"
                text-anchor="middle" fill="currentColor" letter-spacing="-0.5">ALL</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def saveas_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Save As icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M19 21H5a2 2 0 01-2-2V5a2 2 0 012-2h11l5 5v11a2 2 0 01-2 2z"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <polyline points="17 21 17 13 7 13 7 21"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <polyline points="7 3 7 8 15 8"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def file_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """File/document icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M14,2H6A2,2 0 0,0 4,4V20A2,2 0 0,0 6,22H18A2,2 0 0,0 20,20V8L14,2M18,20H6V4H13V9H18V20Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def open_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Open file icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M14 2H6a2 2 0 00-2 2v16a2 2 0 002 2h12a2 2 0 002-2V8l-6-6z"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M14 2v6h6M12 11v6M9 14l3 3 3-3"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

# - SETTINGS & CONFIGURATION ICONS


    @staticmethod
    def settings_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Settings gear icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M12,8A4,4 0 0,1 16,12A4,4 0 0,1 12,16A4,4 0 0,1 8,12A4,4 0 0,1 12,8M12,10A2,2 0 0,0 10,12A2,2 0 0,0 12,14A2,2 0 0,0 14,12A2,2 0 0,0 12,10M10,22C9.75,22 9.54,21.82 9.5,21.58L9.13,18.93C8.5,18.68 7.96,18.34 7.44,17.94L4.95,18.95C4.73,19.03 4.46,18.95 4.34,18.73L2.34,15.27C2.21,15.05 2.27,14.78 2.46,14.63L4.57,12.97L4.5,12L4.57,11L2.46,9.37C2.27,9.22 2.21,8.95 2.34,8.73L4.34,5.27C4.46,5.05 4.73,4.96 4.95,5.05L7.44,6.05C7.96,5.66 8.5,5.32 9.13,5.07L9.5,2.42C9.54,2.18 9.75,2 10,2H14C14.25,2 14.46,2.18 14.5,2.42L14.87,5.07C15.5,5.32 16.04,5.66 16.56,6.05L19.05,5.05C19.27,4.96 19.54,5.05 19.66,5.27L21.66,8.73C21.79,8.95 21.73,9.22 21.54,9.37L19.43,11L19.5,12L19.43,13L21.54,14.63C21.73,14.78 21.79,15.05 21.66,15.27L19.66,18.73C19.54,18.95 19.27,19.04 19.05,18.95L16.56,17.95C16.04,18.34 15.5,18.68 14.87,18.93L14.5,21.58C14.46,21.82 14.25,22 14,22H10M11.25,4L10.88,6.61C9.68,6.86 8.62,7.5 7.85,8.39L5.44,7.35L4.69,8.65L6.8,10.2C6.4,11.37 6.4,12.64 6.8,13.8L4.68,15.36L5.43,16.66L7.86,15.62C8.63,16.5 9.68,17.14 10.87,17.38L11.24,20H12.76L13.13,17.39C14.32,17.14 15.37,16.5 16.14,15.62L18.57,16.66L19.32,15.36L17.2,13.81C17.6,12.64 17.6,11.37 17.2,10.2L19.31,8.65L18.56,7.35L16.15,8.39C15.38,7.5 14.32,6.86 13.12,6.62L12.75,4H11.25Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def lod_test_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """LOD Test icon - two overlapping circles, one hollow, one
        solid (Aug 1 2026)"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="9" cy="12" r="6.5" fill="none" stroke="currentColor" stroke-width="1.6"/>
            <circle cx="15" cy="12" r="6.5" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def properties_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Properties/theme icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M12,15.5A3.5,3.5 0 0,1 8.5,12A3.5,3.5 0 0,1 12,8.5A3.5,3.5 0 0,1 15.5,12A3.5,3.5 0 0,1 12,15.5M19.43,12.97C19.47,12.65 19.5,12.33 19.5,12C19.5,11.67 19.47,11.34 19.43,11L21.54,9.37C21.73,9.22 21.78,8.95 21.66,8.73L19.66,5.27C19.54,5.05 19.27,4.96 19.05,5.05L16.56,6.05C16.04,5.66 15.5,5.32 14.87,5.07L14.5,2.42C14.46,2.18 14.25,2 14,2H10C9.75,2 9.54,2.18 9.5,2.42L9.13,5.07C8.5,5.32 7.96,5.66 7.44,6.05L4.95,5.05C4.73,4.96 4.46,5.05 4.34,5.27L2.34,8.73C2.21,8.95 2.27,9.22 2.46,9.37L4.57,11C4.53,11.34 4.5,11.67 4.5,12C4.5,12.33 4.53,12.65 4.57,12.97L2.46,14.63C2.27,14.78 2.21,15.05 2.34,15.27L4.34,18.73C4.46,18.95 4.73,19.03 4.95,18.95L7.44,17.94C7.96,18.34 8.5,18.68 9.13,18.93L9.5,21.58C9.54,21.82 9.75,22 10,22H14C14.25,22 14.46,21.82 14.5,21.58L14.87,18.93C15.5,18.67 16.04,18.34 16.56,17.94L19.05,18.95C19.27,19.03 19.54,18.95 19.66,18.73L21.66,15.27C21.78,15.05 21.73,14.78 21.54,14.63L19.43,12.97Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def paint_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Paint brush icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M20.71,4.63L19.37,3.29C19,2.9 18.35,2.9 17.96,3.29L9,12.25L11.75,15L20.71,6.04C21.1,5.65 21.1,5 20.71,4.63M7,14A3,3 0 0,0 4,17C4,18.31 2.84,19 2,19C2.92,20.22 4.5,21 6,21A4,4 0 0,0 10,17A3,3 0 0,0 7,14Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def manage_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Settings/manage icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M12,15.5A3.5,3.5 0 0,1 8.5,12A3.5,3.5 0 0,1 12,8.5A3.5,3.5 0 0,1 15.5,12A3.5,3.5 0 0,1 12,15.5M19.43,12.97C19.47,12.65 19.5,12.33 19.5,12C19.5,11.67 19.47,11.34 19.43,11L21.54,9.37C21.73,9.22 21.78,8.95 21.66,8.73L19.66,5.27C19.54,5.05 19.27,4.96 19.05,5.05L16.56,6.05C16.04,5.66 15.5,5.32 14.87,5.07L14.5,2.42C14.46,2.18 14.25,2 14,2H10C9.75,2 9.54,2.18 9.5,2.42L9.13,5.07C8.5,5.32 7.96,5.66 7.44,6.05L4.95,5.05C4.73,4.96 4.46,5.05 4.34,5.27L2.34,8.73C2.21,8.95 2.27,9.22 2.46,9.37L4.57,11C4.53,11.34 4.5,11.67 4.5,12C4.5,12.33 4.53,12.65 4.57,12.97L2.46,14.63C2.27,14.78 2.21,15.05 2.34,15.27L4.34,18.73C4.46,18.95 4.73,19.03 4.95,18.95L7.44,17.94C7.96,18.34 8.5,18.68 9.13,18.93L9.5,21.58C9.54,21.82 9.75,22 10,22H14C14.25,22 14.46,21.82 14.5,21.58L14.87,18.93C15.5,18.67 16.04,18.34 16.56,17.94L19.05,18.95C19.27,19.03 19.54,18.95 19.66,18.73L21.66,15.27C21.78,15.05 21.73,14.78 21.54,14.63L19.43,12.97Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def package_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Package/box icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M21,16.5C21,16.88 20.79,17.21 20.47,17.38L12.57,21.82C12.41,21.94 12.21,22 12,22C11.79,22 11.59,21.94 11.43,21.82L3.53,17.38C3.21,17.21 3,16.88 3,16.5V7.5C3,7.12 3.21,6.79 3.53,6.62L11.43,2.18C11.59,2.06 11.79,2 12,2C12.21,2 12.41,2.06 12.57,2.18L20.47,6.62C20.79,6.79 21,7.12 21,7.5V16.5M12,4.15L6.04,7.5L12,10.85L17.96,7.5L12,4.15M5,15.91L11,19.29V12.58L5,9.21V15.91M19,15.91V9.21L13,12.58V19.29L19,15.91Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


# - WINDOW CONTROL ICONS

    @staticmethod
    def info_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Info icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10" stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M12 16v-4M12 8h.01" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def legal_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Legal page: balance scales"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="3.5" r="1.2" fill="currentColor"/>
            <path d="M12 4.5v15M4 6.5h16M8 20.5h8" stroke="currentColor" stroke-width="2" stroke-linecap="round" fill="none"/>
            <path d="M5 6.5L2.5 13M5 6.5L7.5 13M19 6.5L16.5 13M19 6.5L21.5 13" stroke="currentColor" stroke-width="1.5" stroke-linecap="round" fill="none"/>
            <path d="M2 13h6a3 3 0 0 1-6 0zM16 13h6a3 3 0 0 1-6 0z" stroke="currentColor" stroke-width="1.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_copy_text_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Copy as text: two pages, front one with a T"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="12" height="14" rx="1.5" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <rect x="8" y="7" width="13" height="14" rx="1.5" stroke="currentColor" stroke-width="2" fill="none"/>
            <path d="M11 11h7M14.5 11v7" stroke="currentColor" stroke-width="2" stroke-linecap="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_select_all_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Select all: dashed frame round filled rows"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2.5" y="2.5" width="19" height="19" rx="1.5" stroke="currentColor" stroke-width="1.5" stroke-dasharray="3 2" fill="none"/>
            <path d="M7 8h10M7 12h10M7 16h10" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_goto_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Go to offset: arrow into a marked row"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M2 12h11M9 8l4 4-4 4" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <path d="M17 4v16" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <path d="M20 7v10" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_bookmark_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Bookmark: ribbon tag"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M6 3h12v18l-6-4.5L6 21z" stroke="currentColor" stroke-width="2" stroke-linejoin="round" fill="none"/>
            <path d="M12 7v5M9.5 9.5h5" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_insert_mode_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Insert mode: text cursor between two bytes"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1.5" y="8" width="7" height="8" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <rect x="15.5" y="8" width="7" height="8" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M12 4v16M9.5 4h5M9.5 20h5" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_insert_bytes_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Insert N bytes: byte row with a plus"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="13" width="6" height="7" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <rect x="9" y="13" width="6" height="7" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <rect x="16" y="13" width="6" height="7" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M12 2v8M8 6h8" stroke="currentColor" stroke-width="2.2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_offset_base_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Offsets decimal / hex: 0x over 10"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <ellipse cx="6" cy="7" rx="3" ry="4.5" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <path d="M12 4l6 6M18 4l-6 6" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <path d="M4 15.5l2-1.5v8" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <ellipse cx="15" cy="18" rx="3" ry="4" stroke="currentColor" stroke-width="1.8" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_hash_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Hashes: number sign"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M9 3L7 21M17 3l-2 18M4 8.5h17M3 15.5h17" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def rw_section_size_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """RW section sizes: ruler"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="8" width="20" height="8" rx="1" stroke="currentColor" stroke-width="2" fill="none"/>
            <path d="M6 8v4M10 8v3M14 8v4M18 8v3" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def rw_version_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """RW version: tag with a V"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 4h10l8 8-8 8H3z" stroke="currentColor" stroke-width="2" stroke-linejoin="round" fill="none"/>
            <path d="M6 9l2.5 6L11 9" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def rw_append_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """RW append sections: stacked blocks with a plus"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="3" width="13" height="5" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <rect x="2" y="10" width="13" height="5" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <rect x="2" y="17" width="9" height="4" rx="1" stroke="currentColor" stroke-width="1.5" stroke-dasharray="2 1.5" fill="none"/>
            <path d="M19 14v8M15 18h8" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_save_as_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Save As: disk with a pencil"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 4.5A1.5 1.5 0 0 1 4.5 3H14l4 4v4" stroke="currentColor" stroke-width="2" stroke-linejoin="round" fill="none"/>
            <path d="M3 4.5V19.5A1.5 1.5 0 0 0 4.5 21H10" stroke="currentColor" stroke-width="2" stroke-linecap="round" fill="none"/>
            <path d="M7 3v5h6V3" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M13 21l1-3.5 6.5-6.5 2.5 2.5-6.5 6.5z" stroke="currentColor" stroke-width="1.6" stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def rw_texture_list_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """RW texture names: checker swatch beside list lines"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="4" width="9" height="9" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M2 8.5h9M6.5 4v9" stroke="currentColor" stroke-width="1"/>
            <rect x="2" y="4" width="4.5" height="4.5" fill="currentColor"/>
            <rect x="6.5" y="8.5" width="4.5" height="4.5" fill="currentColor"/>
            <path d="M14 6h8M14 10h8M3 17h19M3 21h19" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def rw_game_convert_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Convert between game versions: up and down arrows beside a file"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 3h7l3 3v15H3z" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round" fill="none"/>
            <path d="M15 20V5M12 8l3-3 3 3" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <path d="M20 4v15M17 16l3 3 3-3" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hex_save_copy_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Save Copy As: disk behind a second disk"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 15V4.5A1.5 1.5 0 0 1 4.5 3H12l3 3v1" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round" fill="none"/>
            <path d="M9 10.5A1.5 1.5 0 0 1 10.5 9H18l3 3v7.5a1.5 1.5 0 0 1-1.5 1.5h-9A1.5 1.5 0 0 1 9 19.5z" stroke="currentColor" stroke-width="2" stroke-linejoin="round" fill="none"/>
            <path d="M12 9v4h5V9M12 21v-4h6v4" stroke="currentColor" stroke-width="1.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def rw_userdata_frame_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """User Data to Frame: data card arrow to a named frame"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="4" width="8" height="10" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M4 7.5h4M4 10.5h4" stroke="currentColor" stroke-width="1.3" stroke-linecap="round"/>
            <path d="M8 18h6M11.5 15.5L14 18l-2.5 2.5" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <path d="M15 4h7v7h-7z" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <path d="M18.5 11v7.5" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <circle cx="18.5" cy="7.5" r="1.3" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def txd_xbox_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """PC TXD to console TXD: swatch arrow to a console box"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="3" width="8" height="8" rx="1" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <rect x="2" y="3" width="4" height="4" fill="currentColor"/>
            <rect x="6" y="7" width="4" height="4" fill="currentColor"/>
            <path d="M12 7h5M15 4.5L17.5 7 15 9.5" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <rect x="4" y="14" width="18" height="7" rx="2" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <path d="M8 17.5h3M17 16.5l2 2M19 16.5l-2 2" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cutscene_line_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cutscene Workshop: clapperboard"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2.5" y="9" width="19" height="12" rx="1.5" stroke="currentColor" stroke-width="2" fill="none"/>
            <path d="M2.5 9L20 4.2l.9 3.3L3.4 12.3z" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round" fill="none"/>
            <path d="M7.5 7.6l2.2 2.9M12.6 6.2l2.2 2.9M17.5 4.9l2 2.6" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <path d="M10 13.5v4.5l4-2.25z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cam_marker_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cutscene path camera marker: blue movie camera facing right"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="8" width="13" height="9" rx="1.5" fill="#2F7FE0" stroke="#FFFFFF" stroke-width="1"/>
            <path d="M15 11l6-3.5v10L15 14z" fill="#2F7FE0" stroke="#FFFFFF" stroke-width="1" stroke-linejoin="round"/>
            <circle cx="5.5" cy="5.5" r="2.5" fill="none" stroke="#2F7FE0" stroke-width="1.6"/>
            <circle cx="11" cy="5.5" r="2.5" fill="none" stroke="#2F7FE0" stroke-width="1.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def plan_view_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Plan view: top-down grid with a camera view cone and a node path"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="2" width="20" height="20" rx="2" stroke="currentColor" stroke-width="1.5" fill="none"/><path d="M5 19l14-9" stroke="currentColor" stroke-width="0.8" stroke-dasharray="1.5 1.5"/><path d="M5 19L9 6 14 17z" fill="#2F7FE0" fill-opacity="0.35" stroke="#2F7FE0" stroke-width="1.3" stroke-linejoin="round"/><circle cx="5" cy="19" r="1.8" fill="#2F7FE0"/><path d="M15 6l3 4 2 5" stroke="#E0A030" stroke-width="1.5" fill="none" stroke-linecap="round"/><circle cx="15" cy="6" r="1.3" fill="#E0A030"/><circle cx="18" cy="10" r="1.3" fill="#E0A030"/><circle cx="20" cy="15" r="1.3" fill="#E0A030"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def scan_drive_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Scan drive: disk with a magnifier"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="5" width="14" height="9" rx="1.5" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <circle cx="12.5" cy="9.5" r="1" fill="currentColor"/>
            <circle cx="17" cy="16" r="3.5" stroke="#3B8FE0" stroke-width="2" fill="none"/>
            <path d="M19.5 18.5L22 21" stroke="#3B8FE0" stroke-width="2.2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def keep_newest_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Keep newest: file with a green star"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M5 2h8l5 5v13a1 1 0 01-1 1H5a1 1 0 01-1-1V3a1 1 0 011-1z" stroke="currentColor" stroke-width="1.8" fill="none" stroke-linejoin="round"/>
            <path d="M11 10l1.4 2.9 3.1.4-2.3 2.2.6 3.1-2.8-1.5-2.8 1.5.6-3.1-2.3-2.2 3.1-.4z" fill="#3CB371"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def keep_oldest_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Keep oldest: file with an amber clock"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M5 2h8l5 5v13a1 1 0 01-1 1H5a1 1 0 01-1-1V3a1 1 0 011-1z" stroke="currentColor" stroke-width="1.8" fill="none" stroke-linejoin="round"/>
            <circle cx="11" cy="14" r="4.5" stroke="#F0A030" stroke-width="1.8" fill="none"/>
            <path d="M11 11.5V14l1.8 1.3" stroke="#F0A030" stroke-width="1.6" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def keep_shortest_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Keep shortest path: short and long bars"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 7h6M3 12h12M3 17h18" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <circle cx="12" cy="7" r="2.5" fill="#3CB371"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def keep_folder_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Keep from a chosen folder: folder with a tick"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M2 6a1 1 0 011-1h6l2 2h10a1 1 0 011 1v11a1 1 0 01-1 1H3a1 1 0 01-1-1z" stroke="currentColor" stroke-width="1.8" fill="none" stroke-linejoin="round"/>
            <path d="M8 13.5l3 3 5-5.5" stroke="#3CB371" stroke-width="2.2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def move_extra_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Move extra copies: file going into a red bin"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M4 9h12l-1 12H5z" stroke="#E04848" stroke-width="1.8" fill="none" stroke-linejoin="round"/>
            <path d="M3 9h14M8 9V7h4v2" stroke="#E04848" stroke-width="1.8" fill="none" stroke-linecap="round"/>
            <path d="M18 2v7M15.5 6.5L18 9l2.5-2.5" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def share_blocks_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Share disk blocks: two files joined to one block"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="3" width="7" height="8" rx="1" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <rect x="15" y="3" width="7" height="8" rx="1" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <path d="M5.5 11v3h13v-3M12 14v3" stroke="#3CB371" stroke-width="1.8" fill="none" stroke-linejoin="round"/>
            <rect x="8" y="17" width="8" height="5" rx="1" fill="#3CB371"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def smart_health_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Drive health: disk with a green pulse line"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="5" width="20" height="14" rx="2" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <path d="M4 12h4l2-4 3 8 2-4h5" stroke="#3CB371" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def drive_check_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Drive check: disk with an amber question mark"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="6" width="13" height="12" rx="1.5" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <circle cx="11.5" cy="15" r="1" fill="currentColor"/>
            <path d="M16.5 8.5a2.8 2.8 0 115 1.8c-.8.9-1.9 1.3-1.9 2.7" stroke="#F0A030" stroke-width="2" fill="none" stroke-linecap="round"/>
            <circle cx="19.6" cy="17" r="1.2" fill="#F0A030"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def eject_drive_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Unmount: eject triangle over a bar"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 4l8 9H4z" stroke="currentColor" stroke-width="1.8" fill="none" stroke-linejoin="round"/>
            <rect x="4" y="16" width="16" height="3" rx="1" fill="#3B8FE0"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_drives_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Drives list: three stacked drive bays"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="18" height="5" rx="1" stroke="currentColor" stroke-width="1.6" fill="none"/><rect x="3" y="10" width="18" height="5" rx="1" stroke="currentColor" stroke-width="1.6" fill="none"/><rect x="3" y="17" width="18" height="4" rx="1" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="18" cy="5.5" r="1" fill="#3B8FE0"/><circle cx="18" cy="12.5" r="1" fill="#3B8FE0"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_dups_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Duplicates: two overlapping pages with equals"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="11" height="14" rx="1.5" stroke="currentColor" stroke-width="1.6" fill="none"/><rect x="10" y="7" width="11" height="14" rx="1.5" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M13 12h5M13 15h5" stroke="#E0A030" stroke-width="1.8" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_errors_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Errors: red warning triangle"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 3l9 16H3z" stroke="#E04040" stroke-width="1.8" fill="none" stroke-linejoin="round"/><path d="M12 9v5" stroke="#E04040" stroke-width="2" stroke-linecap="round"/><circle cx="12" cy="16.5" r="1.1" fill="#E04040"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_find_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Find: magnifier over a file"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M4 3h8l3 3v6" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><path d="M4 3v16h6" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="15" cy="15" r="4" stroke="#3B8FE0" stroke-width="1.8" fill="none"/><path d="M18 18l3.5 3.5" stroke="#3B8FE0" stroke-width="2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_mark_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Mark: folder with a flag"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 7h6l2 2h10v10H3z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><path d="M13 18V3M13 3h7l-2 2.5 2 2.5h-7" stroke="#E0A030" stroke-width="1.6" fill="none" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_pack_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Pack: box with a disc going in"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 11h18v10H3z" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M3 11l3-4h12l3 4" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><circle cx="12" cy="5" r="3" stroke="#3B8FE0" stroke-width="1.6" fill="none"/><path d="M9 15h6" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_plan_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Plan: disc split into segments"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="9" stroke="currentColor" stroke-width="1.8" fill="none"/><circle cx="12" cy="12" r="2" stroke="currentColor" stroke-width="1.4" fill="none"/><path d="M12 3v7M12 14v7M3 12h7" stroke="#3B8FE0" stroke-width="1.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_reclassify_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Reclassify: tag with circular arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 4h7l4 4-7 7-4-4z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><circle cx="6" cy="7" r="1" fill="currentColor"/><path d="M14 19a5 5 0 0 0 7-5M21 14l1.5 2M21 14l-2 1" stroke="#3B8FE0" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_report_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Report: page with ruled lines and a tick"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="5" y="3" width="14" height="18" rx="1.5" stroke="currentColor" stroke-width="1.8" fill="none"/><path d="M8 8h8M8 12h8M8 16h4" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/><path d="M14 17l1.5 1.5L19 15" stroke="#3CB371" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_verify_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Verify: disc with check mark"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="10" cy="12" r="8" stroke="currentColor" stroke-width="1.8" fill="none"/><circle cx="10" cy="12" r="1.5" fill="currentColor"/><path d="M14 17l3 3 6-7" stroke="#3CB371" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def backup_now_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Back up: drive with up arrow to second drive"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="15" width="20" height="6" rx="1.5" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="18" cy="18" r="1" fill="currentColor"/><path d="M12 13V3M8 7l4-4 4 4" stroke="#3CB371" stroke-width="1.9" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def build_img_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Build IMG: disc image file"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M5 2h10l4 4v16H5z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><circle cx="12" cy="13" r="4.5" stroke="#3B8FE0" stroke-width="1.6" fill="none"/><circle cx="12" cy="13" r="1" fill="#3B8FE0"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def build_iso_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Build ISO: disc with ISO label"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="9" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="12" cy="12" r="1.5" fill="currentColor"/><text x="12" y="21.5" font-size="6" text-anchor="middle" fill="#3B8FE0" font-family="sans-serif" font-weight="bold">ISO</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def burn_disc_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Burn disc: disc with flame"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="10" cy="13" r="8" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="10" cy="13" r="1.5" fill="currentColor"/><path d="M18 2c2 3 4 4 4 7a3.5 3.5 0 0 1-7 0c0-1.5 1-2.5 1.5-3.5.3 1 1 1.5 1.5 1.5 0-2-.5-3.5 0-5z" fill="#E0A030"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def burn_image_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Burn image: file to disc arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M2 3h7l3 3v6H2z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><circle cx="16" cy="16" r="6" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="16" cy="16" r="1.2" fill="currentColor"/><path d="M7 15v4h4M7 19l3-3" stroke="#E0A030" stroke-width="1.7" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def disc_catalog_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Disc catalogue: stacked discs with list"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <ellipse cx="9" cy="7" rx="7" ry="3" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M2 7v4c0 1.7 3.1 3 7 3s7-1.3 7-3V7M2 11v4c0 1.7 3.1 3 7 3" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M15 15h7M15 18h7M15 21h5" stroke="#B060D0" stroke-width="1.6" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_backup_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Command backup: folder with up arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 7h6l2 2h10v11H3z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><path d="M12 18v-6M9.5 14.5L12 12l2.5 2.5" stroke="#3CB371" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_catalog_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Command catalog: disc with plus"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="10" cy="12" r="8" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="10" cy="12" r="1.5" fill="currentColor"/><path d="M19 3v6M16 6h6" stroke="#B060D0" stroke-width="1.9" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_changes_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Command changes: plus minus delta"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 3l9 17H3z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><path d="M9 14h6" stroke="#E04040" stroke-width="1.8"/><path d="M12 9v3M10.5 10.5h3" stroke="#3CB371" stroke-width="1.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_discs_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Command discs: three discs in a row"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="6" cy="12" r="4.5" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="12" cy="12" r="4.5" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="18" cy="12" r="4.5" stroke="#B060D0" stroke-width="1.6" fill="none"/><circle cx="18" cy="12" r="1" fill="#B060D0"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_export_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Command export: page with out arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M4 2h9l4 4v6" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><path d="M4 2v20h9" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M13 17h9M19 14l3 3-3 3" stroke="#E0A030" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_smart_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Command smart: heart beat line"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M2 12h4l2-5 3 10 3-8 2 3h6" stroke="#E04040" stroke-width="1.8" fill="none" stroke-linejoin="round" stroke-linecap="round"/><rect x="2" y="3" width="20" height="18" rx="2" stroke="currentColor" stroke-width="1.6" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_space_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Command space: horizontal size bars"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 5h18M3 10h12M3 15h7M3 20h4" stroke="#3B8FE0" stroke-width="2.4" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def dscan_undo_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Command undo: counter-clockwise arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M5 9a8 8 0 1 1 1 7" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linecap="round"/><path d="M5 4v5h5" stroke="#3CB371" stroke-width="1.8" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def error_watch_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Error watch: eye with red alert dot"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M1.5 12S5.5 5 12 5s10.5 7 10.5 7-4 7-10.5 7S1.5 12 1.5 12z" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="12" cy="12" r="3" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="19.5" cy="5" r="2.5" fill="#E04040"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def export_csv_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """CSV export: table grid with arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="4" width="13" height="16" rx="1" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M3 9h13M3 14h13M8 4v16" stroke="currentColor" stroke-width="1.2"/><path d="M16 12h6M19.5 9.5L22 12l-2.5 2.5" stroke="#3CB371" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hard_link_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Hard link: two files joined by chain"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="3" width="8" height="11" rx="1" stroke="currentColor" stroke-width="1.6" fill="none"/><rect x="14" y="10" width="8" height="11" rx="1" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M9 17h3a2 2 0 0 0 2-2M15 7h-3a2 2 0 0 0-2 2" stroke="#3B8FE0" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def smart_history_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """SMART history: line graph with clock"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 3v18h18" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M6 16l4-5 3 3 5-7" stroke="#3B8FE0" stroke-width="1.8" fill="none" stroke-linejoin="round"/><circle cx="18" cy="17" r="3.5" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M18 15.5V17h1.3" stroke="currentColor" stroke-width="1.3"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def undo_move_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Undo move: curved arrow out of a bin"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M6 10h12l-1 11H7z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><path d="M4 10h16" stroke="currentColor" stroke-width="1.6"/><path d="M9 6a5 5 0 0 1 8 2M9 6V2.5M9 6h3.5" stroke="#3CB371" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def verify_disc_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Verify disc: disc with md5 shield"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="10" cy="11" r="8" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="10" cy="11" r="1.5" fill="currentColor"/><path d="M18 12l4 1.5v3c0 2.5-2 4.5-4 5.5-2-1-4-3-4-5.5v-3z" stroke="#3CB371" stroke-width="1.5" fill="none" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_add_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast add: figure with plus"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="10" cy="7" r="3" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M4 20c0-3.5 2.7-6 6-6s6 2.5 6 6" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M19 8v6M16 11h6" stroke="#3CB371" stroke-width="1.9" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_clear_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast original: figure with undo arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="7" r="3" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M6 20c0-3.5 2.7-6 6-6s6 2.5 6 6" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M3 9a5 5 0 0 1 4-5M3 9V5.5M3 9h3.5" stroke="#3CB371" stroke-width="1.6" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_export_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast export: arrow out of figure"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="9" cy="7" r="3" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M3 20c0-3.5 2.7-6 6-6s6 2.5 6 6" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M15 12h7M19.5 9.5L22 12l-2.5 2.5" stroke="#E0A030" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_game_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast to game: figure on a gamepad"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="5" r="2.5" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M8 12c0-2 1.8-3.5 4-3.5s4 1.5 4 3.5" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M4 15h16a2 2 0 0 1 2 2v1a3 3 0 0 1-5 2l-1-1H8l-1 1a3 3 0 0 1-5-2v-1a2 2 0 0 1 2-2z" stroke="#B060D0" stroke-width="1.5" fill="none" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_import_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast import: arrow into figure"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="15" cy="7" r="3" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M9 20c0-3.5 2.7-6 6-6s6 2.5 6 6" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M2 12h7M6.5 9.5L9 12l-2.5 2.5" stroke="#3B8FE0" stroke-width="1.8" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_remove_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast remove: figure with minus"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="10" cy="7" r="3" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M4 20c0-3.5 2.7-6 6-6s6 2.5 6 6" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M16 11h6" stroke="#E04040" stroke-width="1.9" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_send_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast send: figure to window arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="12" y="4" width="10" height="14" rx="1.5" stroke="#3B8FE0" stroke-width="1.6" fill="none"/><circle cx="5.5" cy="8" r="2.5" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M1.5 17c0-2.5 1.8-4.5 4-4.5s4 2 4 4.5" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M9 6h6M13 4l2 2-2 2" stroke="#E0A030" stroke-width="1.5" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_swap_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast swap: two figures with swap arrows"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="6" cy="6" r="2.5" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M2 14c0-2.5 1.8-4 4-4s4 1.5 4 4" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="18" cy="12" r="2.5" stroke="#3B8FE0" stroke-width="1.6" fill="none"/><path d="M14 20c0-2.5 1.8-4 4-4s4 1.5 4 4" stroke="#3B8FE0" stroke-width="1.6" fill="none"/><path d="M12 4h5l-1.5-1.5M12 20H7l1.5 1.5" stroke="#E0A030" stroke-width="1.5" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def cast_write_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cast write: figure into IMG archive"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 13h18v8H3z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/><path d="M3 13l3-3h12l3 3M9 17h6" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="12" cy="4.5" r="2" stroke="#3CB371" stroke-width="1.5" fill="none"/><path d="M12 7v4M10 9.5l2 2 2-2" stroke="#3CB371" stroke-width="1.5" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_scan_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Surface scan: platter with read head and latency bars"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="9" cy="12" r="7" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <circle cx="9" cy="12" r="1.5" fill="currentColor"/>
            <path d="M9 12l5-4" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <path d="M18 18v-3M20.5 18v-6M23 18v-9" stroke="#E0A030" stroke-width="1.8" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def drive_app_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Drive Utility Workshop: two drives with a shared copy mark"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="4" width="15" height="6" rx="1.5" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <rect x="2" y="14" width="15" height="6" rx="1.5" stroke="currentColor" stroke-width="1.8" fill="none"/>
            <circle cx="13.5" cy="7" r="1" fill="currentColor"/>
            <circle cx="13.5" cy="17" r="1" fill="currentColor"/>
            <path d="M20 6v12M18 8l2-2 2 2M18 16l2 2 2-2" stroke="#3CB371" stroke-width="1.8" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def weapon_line_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Weapon Workshop: pistol side view"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M2 6h19v4H10l-1 2H6l-1.5 7.5a1 1 0 0 1-1 .5H2.5a1 1 0 0 1-1-1.2L3 11 2 10z" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round" fill="none"/>
            <path d="M9 12v2.5a1 1 0 0 0 1 1h1.5M18 10v2" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" fill="none"/>
            <path d="M21 6V4.5" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def minimize_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Minimize icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <line x1="5" y1="12" x2="19" y2="12" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def maximize_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Maximize icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="5" y="5" width="14" height="14" stroke="currentColor" stroke-width="2.5" fill="none" rx="2"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def close_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Close icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <line x1="6" y1="6" x2="18" y2="18" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="18" y1="6" x2="6" y2="18" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

# - MEDIA CONTROLS
    
    @staticmethod
    def volume_up_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Volume up icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M14,3.23V5.29C16.89,6.15 19,8.83 19,12C19,15.17 16.89,17.84 14,18.7V20.77C18,19.86 21,16.28 21,12C21,7.72 18,4.14 14,3.23M16.5,12C16.5,10.23 15.5,8.71 14,7.97V16C15.5,15.29 16.5,13.76 16.5,12M3,9V15H7L12,20V4L7,9H3Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def volume_down_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Volume down icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M5,9V15H9L14,20V4L9,9M18.5,12C18.5,10.23 17.5,8.71 16,7.97V16C17.5,15.29 18.5,13.76 18.5,12Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def controller_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Game controller icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M6,9H8V11H10V13H8V15H6V13H4V11H6V9M18.5,9A1.5,1.5 0 0,1 20,10.5A1.5,1.5 0 0,1 18.5,12A1.5,1.5 0 0,1 17,10.5A1.5,1.5 0 0,1 18.5,9M15.5,12A1.5,1.5 0 0,1 17,13.5A1.5,1.5 0 0,1 15.5,15A1.5,1.5 0 0,1 14,13.5A1.5,1.5 0 0,1 15.5,12M17,5A7,7 0 0,1 24,12A7,7 0 0,1 17,19C15.04,19 13.27,18.2 12,16.9C10.73,18.2 8.96,19 7,19A7,7 0 0,1 0,12A7,7 0 0,1 7,5H17Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def chip_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Microchip/BIOS icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M6,4H18V5H21V7H18V9H21V11H18V13H21V15H18V17H21V19H18V20H6V19H3V17H6V15H3V13H6V11H3V9H6V7H3V5H6V4M11,15V18H13V15H11M15,15V18H17V15H15M7,15V18H9V15H7M7,6V9H9V6H7M7,10V13H9V10H7M11,10V13H13V10H11M15,10V13H17V10H15M11,6V9H13V6H11M15,6V9H17V6H15Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

# - ART & MANAGEMENT ICONS

    @staticmethod
    @staticmethod
    def svg_edit_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """SVG editor badge — [SvG] three-colour icon like [RGB].
        S=orange, v=theme colour, G=blue. Uses geometric paths (no <text>)."""
        # S shape (orange)  v shape (theme)  G shape (blue)
        svg = (
            '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">'''
            # Border badge
            '''<rect x="0.5" y="3.5" width="23" height="17" rx="2.5"
                 fill="none" stroke="currentColor" stroke-width="1.2"/>'''
            # S — orange: top bar, mid bar, bottom bar + verticals
            '''<rect x="2.5" y="5.5" width="4"  height="1.5" rx="0.5" fill="#ff6600"/>
               <rect x="2.5" y="10"  width="4"  height="1.5" rx="0.5" fill="#ff6600"/>
               <rect x="2.5" y="14.5" width="4" height="1.5" rx="0.5" fill="#ff6600"/>
               <rect x="2.5" y="5.5" width="1.5" height="4.5" rx="0.5" fill="#ff6600"/>
               <rect x="5"   y="11.5" width="1.5" height="4.5" rx="0.5" fill="#ff6600"/>'''
            # v — theme colour: two diagonal lines meeting at bottom
            '''<path d="M9.5 6.5 L11.5 14 L13.5 6.5"
                 fill="none" stroke="currentColor" stroke-width="2"
                 stroke-linecap="round" stroke-linejoin="round"/>'''
            # G — blue: C shape + horizontal bar
            '''<path d="M22 6.5 Q18 5 17.5 10.5 Q18 16 22 15"
                 fill="none" stroke="#00aaff" stroke-width="2"
                 stroke-linecap="round"/>
               <rect x="19.5" y="10" width="2.5" height="1.5" rx="0.5" fill="#00aaff"/>'''
            '''</svg>'''
        )
        return SVGIconFactory._create_icon(svg, size, color)

    @staticmethod
    def search_icon(size: int = 20, color: str = None) -> QIcon: #vers 8
        """Search/detect/magnifying glass icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M9.5,3A6.5,6.5 0 0,1 16,9.5C16,11.11 15.41,12.59 14.44,13.73L14.71,14H15.5L20.5,19L19,20.5L14,15.5V14.71L13.73,14.44C12.59,15.41 11.11,16 9.5,16A6.5,6.5 0 0,1 3,9.5A6.5,6.5 0 0,1 9.5,3M9.5,5C7,5 5,7 5,9.5C5,12 7,14 9.5,14C12,14 14,12 14,9.5C14,7 12,5 9.5,5Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def rw_scan_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """RW version scan icon — magnifying glass with 'RW' label"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="9" cy="9" r="5.5" stroke="currentColor" stroke-width="2" fill="none"/>
            <line x1="13.5" y1="13.5" x2="20" y2="20" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <text x="5.5" y="11.5" font-family="Arial,sans-serif" font-size="5.5" font-weight="bold"
                  fill="currentColor" text-anchor="middle">RW</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def database_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Database icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M12,3C7.58,3 4,4.79 4,7C4,9.21 7.58,11 12,11C16.42,11 20,9.21 20,7C20,4.79 16.42,3 12,3M4,9V12C4,14.21 7.58,16 12,16C16.42,16 20,14.21 20,12V9C20,11.21 16.42,13 12,13C7.58,13 4,11.21 4,9M4,14V17C4,19.21 7.58,21 12,21C16.42,21 20,19.21 20,17V14C20,16.21 16.42,18 12,18C7.58,18 4,16.21 4,14Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def master_ide_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Master IDE icon - entry list document"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M19,3H5C3.89,3 3,3.89 3,5V19C3,20.11 3.89,21 5,21H19C20.11,21 21,20.11 21,19V5C21,3.89 20.11,3 19,3M19,19H5V5H19V19M14,17H7V15H14V17M17,13H7V11H17V13M17,9H7V7H17V9Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def add_id_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """+ID icon - add a Master IDE model ID. Stacked two-line
        layout (bigger + on top, ID below) so it stays legible at
        small toolbar sizes."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <text x="12" y="13" font-family="Arial,sans-serif" font-size="14" font-weight="bold"
                  fill="currentColor" text-anchor="middle">+</text>
            <text x="12" y="22" font-family="Arial,sans-serif" font-size="10" font-weight="bold"
                  fill="currentColor" text-anchor="middle">ID</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def remove_id_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """-ID icon - remove/delete a Master IDE model ID. Stacked
        two-line layout matching add_id_icon."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <text x="12" y="13" font-family="Arial,sans-serif" font-size="14" font-weight="bold"
                  fill="currentColor" text-anchor="middle">-</text>
            <text x="12" y="22" font-family="Arial,sans-serif" font-size="10" font-weight="bold"
                  fill="currentColor" text-anchor="middle">ID</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def txd_dedup_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """TXD duplicate-check icon - lowercase 'txd' over a green
        checkmark, both enlarged for visibility at toolbar size."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="#2ecc71" opacity="0.55"
                d="M9,16.2L4.8,12l-1.4,1.4L9,19L21,7l-1.4-1.4L9,16.2z"/>
            <text x="12" y="15" font-family="Arial,sans-serif" font-size="10" font-weight="bold"
                  fill="currentColor" text-anchor="middle">txd</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def exclude_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Exclude/hide icon - eye with a slash through it, standard
        Material Design "visibility_off" glyph."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M12,7c2.76,0 5,2.24 5,5c0,0.65 -0.13,1.26 -0.36,1.83l2.92,2.92c1.51,-1.26 2.7,-2.89 3.43,-4.75 -1.73,-4.39 -6,-7.5 -11,-7.5 -1.4,0 -2.74,0.25 -3.98,0.7l2.16,2.16C10.74,7.13 11.35,7 12,7zM2,4.27l2.28,2.28l0.46,0.46C3.08,8.3 1.78,10.02 1,12c1.73,4.39 6,7.5 11,7.5c1.55,0 3.03,-0.3 4.38,-0.84l0.42,0.42L19.73,22L21,20.73L3.27,3L2,4.27zM7.53,9.8l1.55,1.55c-0.05,0.21 -0.08,0.43 -0.08,0.65c0,1.66 1.34,3 3,3c0.22,0 0.44,-0.03 0.65,-0.08l1.55,1.55c-0.67,0.33 -1.41,0.53 -2.2,0.53c-2.76,0 -5,-2.24 -5,-5c0,-0.79 0.2,-1.53 0.53,-2.2zM11.84,9.02l3.15,3.15l0.02,-0.17c0,-1.66 -1.34,-3 -3,-3l-0.17,0.02z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def id_utilities_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """ID Utilities icon - 'ID' text over a larger spanner,
        stacked two-line layout instead of a tiny corner badge."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <text x="12" y="11" font-family="Arial,sans-serif" font-size="12" font-weight="bold"
                  fill="currentColor" text-anchor="middle">ID</text>
            <g transform="translate(6,12) scale(0.5)">
                <path fill="currentColor"
                    d="M22.7,19l-9.1,-9.1c0.9,-2.3 0.4,-5 -1.5,-6.9c-2,-2 -5,-2.4 -7.4,-1.3L9,6l-3,3L1.6,4.7C0.4,7.1 0.9,10.1 2.9,12.1c1.9,1.9 4.6,2.4 6.9,1.5l9.1,9.1C19.1,22.9 19.6,23 20,23s0.9,-0.1 1.2,-0.5l1.2,-1.2C23,20.8 23,19.7 22.7,19z"/>
            </g>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def screenshot_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Screenshot/camera icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M4,4H7L9,2H15L17,4H20A2,2 0 0,1 22,6V18A2,2 0 0,1 20,20H4A2,2 0 0,1 2,18V6A2,2 0 0,1 4,4M12,7A5,5 0 0,0 7,12A5,5 0 0,0 12,17A5,5 0 0,0 17,12A5,5 0 0,0 12,7M12,9A3,3 0 0,1 15,12A3,3 0 0,1 12,15A3,3 0 0,1 9,12A3,3 0 0,1 12,9Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def record_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Record icon - always red, ignores color parameter"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="8" fill="#FF3333"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, None)
    

# - EDIT & TRANSFORM ICONS

    @staticmethod # Added from Img Factory
    def editer_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create edit SVG icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M11 4H4a2 2 0 00-2 2v14a2 2 0 002 2h14a2 2 0 002-2v-7" stroke="currentColor" stroke-width="2.5"/>
            <path d="M18.5 2.5a2.121 2.121 0 013 3L12 15l-4 1 1-4 9.5-9.5z" stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def edit_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Edit/pencil icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M11 4H4a2 2 0 00-2 2v14a2 2 0 002 2h14a2 2 0 002-2v-7M18.5 2.5a2.121 2.121 0 013 3L12 15l-4 1 1-4 9.5-9.5z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def tag_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Name tag with +/- - prefix/suffix rename"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 10.5 L10.5 3 H19 a2 2 0 0 1 2 2 v8.5 L13.5 21 Z"
                stroke="currentColor" stroke-width="2.3" fill="none" stroke-linejoin="round"/>
            <circle cx="15.3" cy="8.7" r="1.6" fill="currentColor"/>
            <path d="M4 16.5h4M6 14.5v4" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def renumber_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Renumber - small struck 4, larger 6"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <text x="4" y="17" font-size="10" font-weight="700" fill="currentColor" font-family="sans-serif">4</text>
            <line x1="5" y1="16" x2="10" y2="9" stroke="#e53935" stroke-width="1.4" stroke-linecap="round"/>
            <text x="10" y="17.5" font-size="16" font-weight="700" fill="currentColor" font-family="sans-serif">6</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def sort_bins_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Sort - 3 bins, colour dots falling in from above"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="2" width="4" height="19" rx="1" stroke="currentColor" stroke-width="1.3" fill="none"/>
            <rect x="10" y="2" width="4" height="19" rx="1" stroke="currentColor" stroke-width="1.3" fill="none"/>
            <rect x="17" y="2" width="4" height="19" rx="1" stroke="currentColor" stroke-width="1.3" fill="none"/>
            <line x1="5" y1="0.5" x2="5" y2="3" stroke="#e53935" stroke-width="1.2" stroke-linecap="round"/>
            <circle cx="5" cy="7" r="2" fill="#e53935"/>
            <line x1="12" y1="0.5" x2="12" y2="6" stroke="#43a047" stroke-width="1.2" stroke-linecap="round"/>
            <circle cx="12" cy="13" r="2" fill="#43a047"/>
            <line x1="19" y1="0.5" x2="19" y2="4" stroke="#1e88e5" stroke-width="1.2" stroke-linecap="round"/>
            <circle cx="19" cy="9" r="2" fill="#1e88e5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def move_xyz_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Move - 8-direction compass with small colour X/Y/Z"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <g stroke="currentColor" stroke-width="1.3" stroke-linecap="round" fill="none">
                <path d="M12 2 V22 M2 12 H22"/>
                <path d="M5 5 L19 19 M19 5 L5 19"/>
                <path d="M12 2 L10.3 4.3 M12 2 L13.7 4.3"/>
                <path d="M12 22 L10.3 19.7 M12 22 L13.7 19.7"/>
                <path d="M2 12 L4.3 10.3 M2 12 L4.3 13.7"/>
                <path d="M22 12 L19.7 10.3 M22 12 L19.7 13.7"/>
            </g>
            <path d="M8.25 10.6 L10.05 12.4 M10.05 10.6 L8.25 12.4" stroke="#e53935" stroke-width="1.4" stroke-linecap="round" fill="none"/>
            <path d="M10.75 10.6 L11.75 12.1 L12.75 10.6 M11.75 12.1 L11.75 13.4" stroke="#43a047" stroke-width="1.1" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <path d="M13.75 10.8 H15.75 L13.75 12.4 H15.75" stroke="#1e88e5" stroke-width="1.1" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def set_column_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Set column - one faded column band over row lines"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="6" y="2" width="5" height="20" fill="#1976d2" opacity="0.3"/>
            <g stroke="currentColor" stroke-width="1.2" stroke-linecap="round">
                <line x1="2" y1="6"  x2="22" y2="6"/>
                <line x1="2" y1="11" x2="22" y2="11"/>
                <line x1="2" y1="16" x2="22" y2="16"/>
                <line x1="2" y1="21" x2="22" y2="21"/>
            </g>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def set_model_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Set model ID/name - overlapping Set/ID text, faded red M behind"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <text x="12" y="18" font-size="20" font-weight="700" fill="#e53935" opacity="0.3" font-family="sans-serif" text-anchor="middle">M</text>
            <text x="-1" y="12" font-size="11" font-weight="700" fill="currentColor" font-family="sans-serif">Set</text>
            <text x="9" y="22.5" font-size="13" font-weight="700" fill="currentColor" font-family="sans-serif">ID</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def check_ide_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Check IDE - faded red checkmark behind IDE text, centred"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M2.5 12.5 L9 20 L22 3" stroke="#e53935" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round" fill="none" opacity="0.3"/>
            <text x="12" y="15" font-size="9.5" font-weight="700" text-anchor="middle" fill="currentColor" font-family="sans-serif">IDE</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def check_ipl_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Check IPL - faded green checkmark behind IPL text, centred"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M2.5 12.5 L9 20 L22 3" stroke="#43a047" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round" fill="none" opacity="0.3"/>
            <text x="12" y="15" font-size="9.5" font-weight="700" text-anchor="middle" fill="currentColor" font-family="sans-serif">IPL</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def merge_ipl_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Merge IPL - two bracketed ipl sources, arrow into one IPL"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <text x="1" y="7" font-size="6" font-weight="700" fill="#e53935" opacity="0.85" font-family="sans-serif">{ipl</text>
            <text x="4.5" y="9.5" font-size="6" font-weight="700" fill="#43a047" opacity="0.85" font-family="sans-serif">ipl}</text>
            <path d="M10.3 11.3 L13.2 14.2 M11.2 14.2 H13.2 V12.2" stroke="currentColor" stroke-width="1" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <text x="12" y="21.5" font-size="9" font-weight="800" fill="#1976d2" font-family="sans-serif" text-anchor="middle">IPL</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def merge_ide_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Merge IDE - two bracketed ide sources, arrow into one IDE"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <text x="0.5" y="7" font-size="6" font-weight="700" fill="#e53935" opacity="0.85" font-family="sans-serif">{ide</text>
            <text x="4" y="9.5" font-size="6" font-weight="700" fill="#43a047" opacity="0.85" font-family="sans-serif">ide}</text>
            <path d="M10.3 11.3 L13.2 14.2 M11.2 14.2 H13.2 V12.2" stroke="currentColor" stroke-width="1" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <text x="12" y="21.5" font-size="9" font-weight="800" fill="#1976d2" font-family="sans-serif" text-anchor="middle">IDE</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def generics_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Generics - Gen with blue arrow underline, objs in red below"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <text x="1.5" y="13" font-size="10" font-weight="800" fill="currentColor" font-family="sans-serif">Gen</text>
            <path d="M5 13.5 H23 M21 12 L23.3 13.5 L21 15" stroke="#1976d2" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" fill="none"/>
            <text x="9.5" y="18" font-size="6" font-weight="700" fill="#e53935" font-family="sans-serif">objs</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def copy_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Copy icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="9" y="9" width="13" height="13" rx="2"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M5 15H4a2 2 0 01-2-2V4a2 2 0 012-2h9a2 2 0 012 2v1"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def paste_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Paste icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M16 4h2a2 2 0 012 2v14a2 2 0 01-2 2H6a2 2 0 01-2-2V6a2 2 0 012-2h2"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <rect x="8" y="2" width="8" height="4" rx="1"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def add_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Add/plus icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor" d="M19,13H13V19H11V13H5V11H11V5H13V11H19V13Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def create_texture_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Create texture: page with red plus on left"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M8,2.5 H16.5 L21,7 V21.5 H8 Z" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linejoin="round"/>
            <path d="M16.5,2.5 V7 H21" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round"/>
            <path d="M11,11 H18 M11,14 H18 M11,17 H16" stroke="currentColor" stroke-width="1.2" stroke-linecap="round"/>
            <path d="M5,10 V18 M1,14 H9" stroke="#e53935" stroke-width="2.6" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def delete_texture_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Delete texture: page, arrow to red bin"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M10,2.5 H17 L21.5,7 V21.5 H10 Z" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linejoin="round"/>
            <path d="M17,2.5 V7 H21.5" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round"/>
            <path d="M13,8.5 H17.5 M13,11 H19" stroke="currentColor" stroke-width="1.2" stroke-linecap="round"/>
            <path d="M19.5,16 H12.5 M14.8,13.6 L12.3,16 L14.8,18.4" fill="none" stroke="#e53935" stroke-width="1.5" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M0.8,10.5 H9.2 M3.4,10.5 V9 H6.6 V10.5" fill="none" stroke="#e53935" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M1.8,11.5 L2.6,21 H7.4 L8.2,11.5 Z" fill="#e53935"/>
            <path d="M4,13.5 V19 M6,13.5 V19" stroke="#2b2b2b" stroke-width="0.8" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def paint_texture_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Paint: colour brush with colour trail"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M1.5,20.5 C4,16 7,22 10,17.5" fill="none" stroke="#e53935" stroke-width="2.2" stroke-linecap="round"/>
            <path d="M1.8,22.6 C4.3,18.1 7.3,24 10.6,19.6" fill="none" stroke="#fdd835" stroke-width="1.6" stroke-linecap="round"/>
            <path d="M1.4,18.4 C3.9,13.9 6.9,19.9 9.6,15.6" fill="none" stroke="#1e88e5" stroke-width="1.6" stroke-linecap="round"/>
            <path d="M9.6,15.8 C9.8,13.4 11.2,12.4 12.8,12.6 L14.6,14.4 C14.8,16 13.8,17.4 11.4,17.6 Z" fill="#43a047"/>
            <path d="M13.2,12.2 L15,14 L16.6,12.4 L14.8,10.6 Z" fill="currentColor"/>
            <path d="M15.4,10 L17.2,11.8 L22.6,3.6 Q23,2.2 21.6,2.6 Z" fill="#8d6e63"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def build_from_dff_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Build from DFF: coloured DFF over TXD letters"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <g font-family="DejaVu Sans, Arial, sans-serif" font-weight="bold" font-size="12.5" text-anchor="middle">
                <text x="4.2" y="11" fill="#e53935">D</text>
                <text x="12" y="11" fill="#fb8c00">F</text>
                <text x="19.6" y="11" fill="#ffb74d">F</text>
                <text x="4.4" y="19.6" fill="#43a047">T</text>
                <text x="12" y="19.6" fill="#1e88e5">X</text>
                <text x="19.8" y="19.6" fill="#8e24aa">D</text>
            </g>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def swap_arrows_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Red and green circling arrows"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3.9,10 A8.3,8.3 0 0,1 18.4,6.1" fill="none" stroke="#e53935" stroke-width="2.4" stroke-linecap="round"/>
            <path d="M21,3.2 L20.6,9 L15.1,7.5 Z" fill="#e53935"/>
            <path d="M20.1,14 A8.3,8.3 0 0,1 5.6,17.9" fill="none" stroke="#43a047" stroke-width="2.4" stroke-linecap="round"/>
            <path d="M3,20.8 L3.4,15 L8.9,16.5 Z" fill="#43a047"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def switch_view_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Switch: red/green circling arrows with S"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3.9,10 A8.3,8.3 0 0,1 18.4,6.1" fill="none" stroke="#e53935" stroke-width="2.4" stroke-linecap="round"/>
            <path d="M21,3.2 L20.6,9 L15.1,7.5 Z" fill="#e53935"/>
            <path d="M20.1,14 A8.3,8.3 0 0,1 5.6,17.9" fill="none" stroke="#43a047" stroke-width="2.4" stroke-linecap="round"/>
            <path d="M3,20.8 L3.4,15 L8.9,16.5 Z" fill="#43a047"/>
            <text x="12" y="16.2" font-family="DejaVu Sans, Arial, sans-serif" font-weight="bold" font-size="11" text-anchor="middle" fill="currentColor">S</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def alpha_circle_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """A inside dotted circle"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10.2" fill="none" stroke="currentColor" stroke-width="1.6" stroke-dasharray="2.2,2"/>
            <text x="12" y="17.6" font-family="DejaVu Sans, Arial, sans-serif" font-weight="bold" font-size="15" text-anchor="middle" fill="currentColor">A</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def invert_alpha_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Invert alpha: A inside dotted box"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="2" width="20" height="20" rx="3" fill="none" stroke="currentColor" stroke-width="1.6" stroke-dasharray="2.2,2"/>
            <text x="12" y="17.6" font-family="DejaVu Sans, Arial, sans-serif" font-weight="bold" font-size="15" text-anchor="middle" fill="currentColor">A</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def generate_alpha_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Generate alpha: A fading into dots"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <defs><linearGradient id="ga" x1="0" y1="0" x2="1" y2="0">
                <stop offset="0" stop-color="currentColor" stop-opacity="1"/>
                <stop offset="1" stop-color="currentColor" stop-opacity="0.55"/>
            </linearGradient></defs>
            <path d="M3,21 L12,3 M7.2,15 H12" fill="none" stroke="url(#ga)" stroke-width="3.2" stroke-linecap="round" stroke-linejoin="round"/>
            <circle cx="13.18" cy="5.37" r="1.43" fill="currentColor" fill-opacity="0.76"/>
            <circle cx="14.37" cy="7.74" r="1.31" fill="currentColor" fill-opacity="0.67"/>
            <circle cx="15.55" cy="10.11" r="1.19" fill="currentColor" fill-opacity="0.58"/>
            <circle cx="16.74" cy="12.47" r="1.07" fill="currentColor" fill-opacity="0.49"/>
            <circle cx="17.92" cy="14.84" r="0.95" fill="currentColor" fill-opacity="0.40"/>
            <circle cx="19.11" cy="17.21" r="0.83" fill="currentColor" fill-opacity="0.31"/>
            <circle cx="20.29" cy="19.58" r="0.71" fill="currentColor" fill-opacity="0.22"/>
            <circle cx="13.6" cy="15" r="1.10" fill="currentColor" fill-opacity="0.70"/>
            <circle cx="15.6" cy="15" r="0.95" fill="currentColor" fill-opacity="0.55"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def bg_black_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Black background: dotted square, black fill"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="5.5" y="5.5" width="13" height="13" rx="1" fill="#000000" stroke="#808080" stroke-width="0.7"/>
            <rect x="2" y="2" width="20" height="20" rx="2.5" fill="none" stroke="currentColor" stroke-width="1.6" stroke-dasharray="2.2,2"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def bg_white_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """White background: dotted square, white fill"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="5.5" y="5.5" width="13" height="13" rx="1" fill="#ffffff" stroke="#808080" stroke-width="0.7"/>
            <rect x="2" y="2" width="20" height="20" rx="2.5" fill="none" stroke="currentColor" stroke-width="1.6" stroke-dasharray="2.2,2"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def generate_mipmaps_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Generate mipmaps: overlapping halving squares"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="10" width="13" height="13" rx="1" fill="currentColor" fill-opacity="0.3" stroke="currentColor" stroke-width="1.3"/>
            <rect x="10.5" y="6.5" width="6.5" height="6.5" rx="0.7" fill="currentColor" fill-opacity="0.55" stroke="currentColor" stroke-width="1.1"/>
            <rect x="15.2" y="4.2" width="3.3" height="3.3" rx="0.4" fill="currentColor" fill-opacity="0.8" stroke="currentColor" stroke-width="0.9"/>
            <rect x="18" y="2.6" width="1.8" height="1.8" fill="currentColor"/>
            <rect x="19.9" y="1.6" width="1" height="1" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def remove_mipmaps_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Remove mipmaps: halving squares, red bin in large"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="10" width="13" height="13" rx="1" fill="currentColor" fill-opacity="0.3" stroke="currentColor" stroke-width="1.3"/>
            <path d="M3.6,13.4 H11.4 M5.9,13.4 V12 H9.1 V13.4" fill="none" stroke="#e53935" stroke-width="1.3" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M4.5,14.5 L5.2,21 H9.8 L10.5,14.5 Z" fill="#e53935"/>
            <rect x="10.5" y="6.5" width="6.5" height="6.5" rx="0.7" fill="currentColor" fill-opacity="0.55" stroke="currentColor" stroke-width="1.1"/>
            <rect x="15.2" y="4.2" width="3.3" height="3.3" rx="0.4" fill="currentColor" fill-opacity="0.8" stroke="currentColor" stroke-width="0.9"/>
            <rect x="18" y="2.6" width="1.8" height="1.8" fill="currentColor"/>
            <rect x="19.9" y="1.6" width="1" height="1" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def bumpmap_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Bumpmap: blue square with raised bump"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="2" width="20" height="20" rx="1.5" fill="#7a7aff"/>
            <path d="M3.5,19 C7.9,19 7.6,5.5 12.0,5.5 C16.4,5.5 16.1,19 20.5,19" fill="#c9c9ff" stroke="#3d3dbf" stroke-width="0.9"/>
            <path d="M3.5,19 H20.5" stroke="#3d3dbf" stroke-width="0.9"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def bumpmap_ext_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Export bumpmap: bump square, up arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="7" width="16" height="16" rx="1.5" fill="#7a7aff"/>
            <path d="M2.5,20 C6.02,20 5.48,10.5 9.0,10.5 C12.52,10.5 11.98,20 15.5,20" fill="#c9c9ff" stroke="#3d3dbf" stroke-width="0.9"/>
            <path d="M2.5,20 H15.5" stroke="#3d3dbf" stroke-width="0.9"/>
            <path d="M19.5,13 V2.5 M16.3,5.7 L19.5,2.5 L22.7,5.7" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def bumpmap_imp_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Import bumpmap: bump square, down arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="7" width="16" height="16" rx="1.5" fill="#7a7aff"/>
            <path d="M2.5,20 C6.02,20 5.48,10.5 9.0,10.5 C12.52,10.5 11.98,20 15.5,20" fill="#c9c9ff" stroke="#3d3dbf" stroke-width="0.9"/>
            <path d="M2.5,20 H15.5" stroke="#3d3dbf" stroke-width="0.9"/>
            <path d="M19.5,2 V12.5 M16.3,9.3 L19.5,12.5 L22.7,9.3" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def manage_bumpmaps_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Manage bumpmaps: bump square with gear"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="7" width="16" height="16" rx="1.5" fill="#7a7aff"/>
            <path d="M2.5,20 C6.02,20 5.48,10.5 9.0,10.5 C12.52,10.5 11.98,20 15.5,20" fill="#c9c9ff" stroke="#3d3dbf" stroke-width="0.9"/>
            <path d="M2.5,20 H15.5" stroke="#3d3dbf" stroke-width="0.9"/>
            <polygon points="23.70,6.00 21.96,7.43 22.18,9.68 19.93,9.46 18.50,11.20 17.07,9.46 14.82,9.68 15.04,7.43 13.30,6.00 15.04,4.57 14.82,2.32 17.07,2.54 18.50,0.80 19.93,2.54 22.18,2.32 21.96,4.57" fill="currentColor"/>
            <circle cx="18.5" cy="6" r="1.56" fill="#2b2b2b"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def texture_properties_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Texture properties: picture with blue ?"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="7" width="16" height="16" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.5"/>
            <circle cx="6" cy="11.8" r="1.8" fill="#fdd835"/>
            <path d="M2.2,21.8 L7.5,15.5 L10.5,18.5 L13,16 L15.8,19 V21.8 Z" fill="#43a047"/>
            <text x="19" y="11" font-family="DejaVu Sans, Arial, sans-serif" font-weight="bold" font-size="12" text-anchor="middle" fill="#1e88e5">?</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def texture_export_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Export texture: picture, up arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="7" width="16" height="16" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.5"/>
            <circle cx="6" cy="11.8" r="1.8" fill="#fdd835"/>
            <path d="M2.2,21.8 L7.5,15.5 L10.5,18.5 L13,16 L15.8,19 V21.8 Z" fill="#43a047"/>
            <path d="M19.5,13 V2.5 M16.3,5.7 L19.5,2.5 L22.7,5.7" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def texture_import_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Import texture: picture, down arrow"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="7" width="16" height="16" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.5"/>
            <circle cx="6" cy="11.8" r="1.8" fill="#fdd835"/>
            <path d="M2.2,21.8 L7.5,15.5 L10.5,18.5 L13,16 L15.8,19 V21.8 Z" fill="#43a047"/>
            <path d="M19.5,2 V12.5 M16.3,9.3 L19.5,12.5 L22.7,9.3" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def new_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """New document icon — blank page with folded corner"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M14 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8z"
                  fill="none" stroke="currentColor" stroke-width="1.8"/>
            <polyline points="14,2 14,8 20,8" fill="none" stroke="currentColor" stroke-width="1.8"/>
        </svg>''', size, color)
    

    @staticmethod
    def _add_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Add - Plus icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <line x1="12" y1="5" x2="12" y2="19"
                stroke="currentColor" stroke-width="2.5"
                stroke-linecap="round"/>
            <line x1="5" y1="12" x2="19" y2="12"
                stroke="currentColor" stroke-width="2.5"
                stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _delete_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Delete - Trash icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <polyline points="3 6 5 6 21 6"
                    stroke="currentColor" stroke-width="2.5"
                    fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M19 6v14a2 2 0 01-2 2H7a2 2 0 01-2-2V6m3 0V4a2 2 0 012-2h4a2 2 0 012 2v2"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def delete_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Delete/minus icon"""
        svg_data =  '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M3 5h14M8 5V3h4v2M6 5v11a1 1 0 001 1h6a1 1 0 001-1V5" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def trash_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Trash/delete icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <polyline points="3 6 5 6 21 6"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M19 6v14a2 2 0 01-2 2H7a2 2 0 01-2-2V6m3 0V4a2 2 0 012-2h4a2 2 0 012 2v2"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _bin_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Delete - Trash icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M3 6h18M19 6v14a2 2 0 01-2 2H7a2 2 0 01-2-2V6M8 6V4a2 2 0 012-2h4a2 2 0 012 2v2" stroke="currentColor" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def undo_icon(size: int = 20, color: str = None) -> QIcon: #vers 8
        """Undo icon - curved arrow pointing left with arrowhead"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M9 10 L9 6 L2 10 L9 14 L9 10 Z"
                fill="currentColor"/>
            <path d="M9 10 H16 C18.2 10 20 11.8 20 14 C20 16.2 18.2 18 16 18 H12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"
                stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

# - ROTATION & FLIP ICONS

    @staticmethod
    def rotate_cw_icon(size: int = 20, color: str = None) -> QIcon: #vers 8
        """Open ring, arrow clockwise at top"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M18.93,8 A8,8 0 1,1 11.5,4.02" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <path d="M15.2,4 L10.6,0.9 L10.6,7.1 Z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def rotate_ccw_icon(size: int = 20, color: str = None) -> QIcon: #vers 8
        """Open ring, arrow anticlockwise at top"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <g transform="translate(24,0) scale(-1,1)"><path d="M18.93,8 A8,8 0 1,1 11.5,4.02" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <path d="M15.2,4 L10.6,0.9 L10.6,7.1 Z" fill="currentColor"/></g>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def flip_horz_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Flip horizontal icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 3v18M7 8l5-4 5 4M7 16l5 4 5-4"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def flip_vert_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Flip vertical icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 12h18M8 7l-4 5 4 5M16 7l4 5-4 5"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

# - IMPORT/EXPORT ICONS
    
    @staticmethod
    def import_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Import/download icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 15v4a2 2 0 01-2 2H5a2 2 0 01-2-2v-4M7 10l5 5 5-5M12 15V3"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def export_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Export/upload icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 15v4a2 2 0 01-2 2H5a2 2 0 01-2-2v-4M17 8l-5-5-5 5M12 3v12"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def multi_export_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Multi-format export icon — stacked arrows suggesting multiple outputs."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M12 3v10M8 7l4-4 4 4"
                stroke="currentColor" stroke-width="2.2"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M12 9v8M9 13l3-3 3 3"
                stroke="currentColor" stroke-width="1.5" opacity="0.55"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="4" y1="20" x2="20" y2="20"
                stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <line x1="4" y1="22" x2="14" y2="22"
                stroke="currentColor" stroke-width="1.5" opacity="0.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def viewport_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """3D viewport / model viewer icon — screen with crosshair axes."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="3" width="20" height="15" rx="2"
                stroke="currentColor" stroke-width="1.8" fill="none"/>
            <line x1="12" y1="3" x2="12" y2="18"
                stroke="currentColor" stroke-width="1" opacity="0.4"/>
            <line x1="2" y1="10.5" x2="22" y2="10.5"
                stroke="currentColor" stroke-width="1" opacity="0.4"/>
            <line x1="12" y1="10.5" x2="18" y2="6"
                stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="12" cy="10.5" r="1.5" fill="currentColor"/>
            <line x1="8" y1="21" x2="16" y2="21"
                stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <line x1="12" y1="18" x2="12" y2="21"
                stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def convert_icon(size: int = 20, color: str = None) -> QIcon: #vers 12
        """Convert - A/B boxes overlap, matching swap arrows"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="3" width="11" height="11" rx="1.5" fill="none" stroke="#43a047" stroke-width="1.6"/>
            <text x="7.5" y="12.5" font-size="8" font-weight="800" text-anchor="middle" fill="#43a047" font-family="sans-serif">A</text>
            <rect x="11" y="10" width="11" height="11" rx="1.5" fill="none" stroke="#ff4433" stroke-width="1.6"/>
            <text x="16.5" y="19.5" font-size="8" font-weight="800" text-anchor="middle" fill="#ff4433" font-family="sans-serif">B</text>
            <path d="M14.5 4.5 Q18 4.5 18 8" stroke="#ff4433" stroke-width="1.0" fill="none" stroke-linecap="round"/>
            <path d="M16.3 6.3 L18 8 L19.3 6.1" stroke="#ff4433" stroke-width="1.0" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M9.5 19.5 Q6 19.5 6 16" stroke="#43a047" stroke-width="1.0" fill="none" stroke-linecap="round"/>
            <path d="M7.7 17.7 L6 16 L4.7 17.9" stroke="#43a047" stroke-width="1.0" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _convertor_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create convert SVG icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M3 12h18M3 12l4-4M3 12l4 4M21 12l-4-4M21 12l-4 4" stroke="currentColor" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"/>
            <circle cx="12" cy="12" r="3" stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


# - VIEW & ZOOM ICONS

    @staticmethod
    def view_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """View/eye icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M12,9A3,3 0 0,0 9,12A3,3 0 0,0 12,15A3,3 0 0,0 15,12A3,3 0 0,0 12,9M12,17A5,5 0 0,1 7,12A5,5 0 0,1 12,7A5,5 0 0,1 17,12A5,5 0 0,1 12,17M12,4.5C7,4.5 2.73,7.61 1,12C2.73,16.39 7,19.5 12,19.5C17,19.5 21.27,16.39 23,12C21.27,7.61 17,4.5 12,4.5Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def _viewer_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create view/eye icon"""
        svg_data = b'''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M12,9A3,3 0 0,0 9,12A3,3 0 0,0 12,15A3,3 0 0,0 15,12A3,3 0 0,0 12,9
                    M12,17A5,5 0 0,1 7,12A5,5 0 0,1 12,7A5,5 0 0,1 17,12A5,5 0 0,1 12,17
                    M12,4.5C7,4.5 2.73,7.61 1,12C2.73,16.39 7,19.5 12,19.5
                    C17,19.5 21.27,16.39 23,12
                    C21.27,7.61 17,4.5 12,4.5Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def filter_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Filter/sliders icon"""
        svg_data = '''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
            <circle cx="6" cy="4" r="2" fill="currentColor"/>
            <rect x="5" y="7" width="2" height="9" fill="currentColor"/>
            <circle cx="14" cy="12" r="2" fill="currentColor"/>
            <rect x="13" y="4" width="2" height="6" fill="currentColor"/>
            <circle cx="10" cy="8" r="2" fill="currentColor"/>
            <rect x="9" y="12" width="2" height="4" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def zoom_in_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Zoom in icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="11" cy="11" r="8"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M11 8v6M8 11h6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <path d="M21 21l-4.35-4.35"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def zoom_out_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Zoom out icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="11" cy="11" r="8"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M8 11h6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <path d="M21 21l-4.35-4.35"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def reset_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Reset/refresh icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M16 10A6 6 0 1 1 4 10M4 10l3-3m-3 3l3 3"
                stroke="currentColor" stroke-width="2.9" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def fit_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Fit to window icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="18" height="18"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M7 7l10 10M17 7L7 17"
                stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def snap_to_center_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Crosshair/target reticle icon - originally made for Snap to
        Centre (Aug 20 2026)"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="6.5" stroke="currentColor" stroke-width="2.2" fill="none"/>
            <circle cx="12" cy="12" r="1.6" fill="currentColor"/>
            <path d="M12 1.5 L12 5.2 M12 18.8 L12 22.5 M1.5 12 L5.2 12 M18.8 12 L22.5 12"
                stroke="currentColor" stroke-width="2.2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def converge_to_center_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Snap to Centre's own real icon now (Aug 20 2026)"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <g stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round" fill="none">
                <path d="M12 2.5 L12 8.5 M9.4 6.3 L12 8.5 L14.6 6.3"/>
                <path d="M12 21.5 L12 15.5 M9.4 17.7 L12 15.5 L14.6 17.7"/>
                <path d="M2.5 12 L8.5 12 M6.3 9.4 L8.5 12 L6.3 14.6"/>
                <path d="M21.5 12 L15.5 12 M17.7 9.4 L15.5 12 L17.7 14.6"/>
            </g>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def snap_vertex_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Vertex snap icon (Aug 20 2026)"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="5" cy="19" r="3" fill="none" stroke="currentColor" stroke-width="1.8" stroke-dasharray="2 2"/>
            <path d="M8.5 16 L16 8.5" stroke="currentColor" stroke-width="2.2" stroke-linecap="round"/>
            <path d="M11 8 L16 8.5 L15.5 13.5" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round"/>
            <circle cx="19" cy="5" r="3" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    


# - VIEW PRESET ICONS

    @staticmethod
    def view_xy_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """XY view icon — overlapping X (red) and Y (yellow), no box"""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- Y behind, yellow, offset right -->
            <text x="9" y="19" font-family="Arial,sans-serif" font-size="17"
                font-weight="bold" fill="#e0c030" opacity="0.95">Y</text>
            <!-- X in front, red, offset left -->
            <text x="1" y="19" font-family="Arial,sans-serif" font-size="17"
                font-weight="bold" fill="#e05050">X</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def view_xz_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """XZ view icon — overlapping X (red) and Z (blue), no box"""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- Z behind, blue, offset right -->
            <text x="9" y="19" font-family="Arial,sans-serif" font-size="17"
                font-weight="bold" fill="#5090e8" opacity="0.95">Z</text>
            <!-- X in front, red, offset left -->
            <text x="1" y="19" font-family="Arial,sans-serif" font-size="17"
                font-weight="bold" fill="#e05050">X</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def view_yz_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """YZ view icon — overlapping Y (yellow) and Z (blue), no box"""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- Z behind, blue, offset right -->
            <text x="9" y="19" font-family="Arial,sans-serif" font-size="17"
                font-weight="bold" fill="#5090e8" opacity="0.95">Z</text>
            <!-- Y in front, yellow, offset left -->
            <text x="1" y="19" font-family="Arial,sans-serif" font-size="17"
                font-weight="bold" fill="#e0c030">Y</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def view_iso_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Isometric view icon — compact 'ISO' text label matching XY/XZ/YZ style.
        Three letters fit by using a smaller font size, all in currentColor."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <text x="1" y="11" font-family="Arial,sans-serif" font-size="10"
                font-weight="bold" fill="currentColor">ISO</text>
            <line x1="1" y1="13" x2="23" y2="13"
                stroke="currentColor" stroke-width="1" opacity="0.4"/>
            <text x="4" y="21" font-family="Arial,sans-serif" font-size="8"
                font-weight="bold" fill="currentColor" opacity="0.7">VIEW</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


# - 3D VIEW ICONS
    
    @staticmethod
    def sphere_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Sphere collision icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5"
                fill="none"/>
            <path d="M2 12h20M12 2a15.3 15.3 0 014 10 15.3 15.3 0 01-4 10 15.3 15.3 0 01-4-10 15.3 15.3 0 014-10z"
                stroke="currentColor" stroke-width="2.5"
                fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def box_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Box collision icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 16V8a2 2 0 00-1-1.73l-7-4a2 2 0 00-2 0l-7 4A2 2 0 003 8v8a2 2 0 001 1.73l7 4a2 2 0 002 0l7-4A2 2 0 0021 16z"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <polyline points="3.27 6.96 12 12.01 20.73 6.96"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="12" y1="22.08" x2="12" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def mesh_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Mesh/wireframe icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="18" height="18"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="3" y1="9" x2="21" y2="9"
                stroke="currentColor" stroke-width="2.5"/>
            <line x1="3" y1="15" x2="21" y2="15"
                stroke="currentColor" stroke-width="2.5"/>
            <line x1="9" y1="3" x2="9" y2="21"
                stroke="currentColor" stroke-width="2.5"/>
            <line x1="15" y1="3" x2="15" y2="21"
                stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def backface_icon(size: int = 20, color: str = None) -> QIcon: #vers 8
        """Backface culling toggle — two overlapping faces showing front/back.
        Front face solid, back face dashed behind it."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- Back face — dashed, offset -->
            <polygon points="6,5 20,5 20,17 6,17"
                stroke="currentColor" stroke-width="1.5" fill="none"
                stroke-dasharray="3,2" opacity="0.5"/>
            <!-- Front face — solid -->
            <polygon points="4,7 18,7 18,19 4,19"
                stroke="currentColor" stroke-width="2" fill="currentColor" opacity="0.25"/>
            <polygon points="4,7 18,7 18,19 4,19"
                stroke="currentColor" stroke-width="2" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def toggle_backface_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Toggle backface visibility in render — eye with arrow suggesting
        flip/reverse, distinct from the culling toggle."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- Triangle face, front -->
            <polygon points="12,3 22,19 2,19"
                stroke="currentColor" stroke-width="2" fill="none"/>
            <!-- Reverse arrow suggesting flip to back -->
            <path d="M8,19 Q12,23 16,19"
                stroke="currentColor" stroke-width="1.8"
                fill="none" stroke-linecap="round"/>
            <polygon points="16,19 13,21 14,17" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def reset_view_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Reset view to home position — house/home shape with a small
        circular reset arrow, distinct from the generic refresh icon."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- House/home shape -->
            <path d="M3,12 L12,3 L21,12"
                stroke="currentColor" stroke-width="2" fill="none"
                stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M5,10 L5,20 L10,20 L10,15 L14,15 L14,20 L19,20 L19,10"
                stroke="currentColor" stroke-width="2" fill="none"
                stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def globe_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Globe/world icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5"
                fill="none"/>
            <path d="M2 12h20M12 2a15.3 15.3 0 014 10 15.3 15.3 0 01-4 10 15.3 15.3 0 01-4-10 15.3 15.3 0 014-10z"
                stroke="currentColor" stroke-width="2.5"
                fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def lock_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Lock icon for pinned entries"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor" 
                d="M18,8H17V6A5,5 0 0,0 12,1A5,5 0 0,0 7,6V8H6A2,2 0 0,0 4,10V20A2,2 0 0,0 6,22H18A2,2 0 0,0 20,20V10A2,2 0 0,0 18,8M12,3A3,3 0 0,1 15,6V8H9V6A3,3 0 0,1 12,3M18,20H6V10H18V20Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

# - ARROW ICONS

    @staticmethod
    def arrow_up_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Arrow up"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 5v14M6 11l6-6 6 6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    
    @staticmethod
    def arrow_down_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Arrow down"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 19V5M18 13l-6 6-6-6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    
    @staticmethod
    def arrow_left_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Arrow left"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M5 12h14M11 6l-6 6 6 6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    
    @staticmethod
    def arrow_right_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Arrow right"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M19 12H5M13 18l6-6-6-6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

# - UTILITY ICONS

    @staticmethod
    def analyze_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Analyze/chart icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <line x1="18" y1="20" x2="18" y2="10"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="12" y1="20" x2="12" y2="4"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="6" y1="20" x2="6" y2="14"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def ai_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """AI Workshop icon - brain with circuit nodes"""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- Outer brain-like circle -->
            <circle cx="12" cy="12" r="9"
                stroke="currentColor" stroke-width="1.5" fill="none" opacity="0.4"/>
            <!-- Inner core -->
            <circle cx="12" cy="12" r="3"
                stroke="currentColor" stroke-width="2" fill="none"/>
            <!-- Neural spokes with end nodes -->
            <line x1="12" y1="9"  x2="12" y2="4"  stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="12" cy="3.5" r="1.2" fill="currentColor"/>
            <line x1="12" y1="15" x2="12" y2="20" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="12" cy="20.5" r="1.2" fill="currentColor"/>
            <line x1="9"  y1="12" x2="4"  y2="12" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="3.5" cy="12" r="1.2" fill="currentColor"/>
            <line x1="15" y1="12" x2="20" y2="12" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="20.5" cy="12" r="1.2" fill="currentColor"/>
            <!-- Diagonal spokes -->
            <line x1="9.9"  y1="9.9"  x2="6.5" y2="6.5"  stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="5.8" cy="5.8" r="1.0" fill="currentColor"/>
            <line x1="14.1" y1="14.1" x2="17.5" y2="17.5" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="18.2" cy="18.2" r="1.0" fill="currentColor"/>
            <line x1="9.9"  y1="14.1" x2="6.5" y2="17.5"  stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="5.8" cy="18.2" r="1.0" fill="currentColor"/>
            <line x1="14.1" y1="9.9"  x2="17.5" y2="6.5"  stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <circle cx="18.2" cy="5.8" r="1.0" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def ai_circle_icon() -> QIcon: #vers 1
        """Generate a full-colour app icon for AI Workshop (window icon, taskbar)."""
        from PyQt6.QtGui import QPainter, QPixmap, QRadialGradient, QColor, QBrush, QPen, QFont
        from PyQt6.QtCore import Qt, QPointF

        size = 256
        pix  = QPixmap(size, size)
        pix.fill(Qt.GlobalColor.transparent)

        p = QPainter(pix)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)

        cx, cy, r = size // 2, size // 2, size // 2 - 4

        # Background circle with gradient
        grad = QRadialGradient(QPointF(cx, cy), r)
        grad.setColorAt(0.0, QColor('#1e3a5f'))
        grad.setColorAt(1.0, QColor('#0d1f33'))
        p.setBrush(QBrush(grad))
        p.setPen(QPen(QColor('#2a5a9f'), 4))
        p.drawEllipse(cx - r, cy - r, r * 2, r * 2)

        # Outer ring
        p.setPen(QPen(QColor('#4a9eff'), 2))
        p.setBrush(Qt.BrushStyle.NoBrush)
        p.drawEllipse(cx - r + 10, cy - r + 10, (r - 10) * 2, (r - 10) * 2)

        # Core circle
        core_r = 28
        grad2 = QRadialGradient(QPointF(cx, cy), core_r)
        grad2.setColorAt(0.0, QColor('#4a9eff'))
        grad2.setColorAt(1.0, QColor('#1976d2'))
        p.setBrush(QBrush(grad2))
        p.setPen(QPen(QColor('#7dc4ff'), 3))
        p.drawEllipse(cx - core_r, cy - core_r, core_r * 2, core_r * 2)

        # Spokes and endpoint nodes
        import math
        spoke_angles = [0, 45, 90, 135, 180, 225, 270, 315]
        inner_r  = core_r + 4
        outer_r1 = r - 30
        outer_r2 = r - 14

        for angle in spoke_angles:
            rad = math.radians(angle)
            x1 = cx + inner_r  * math.cos(rad)
            y1 = cy + inner_r  * math.sin(rad)
            x2 = cx + outer_r1 * math.cos(rad)
            y2 = cy + outer_r1 * math.sin(rad)
            xn = cx + outer_r2 * math.cos(rad)
            yn = cy + outer_r2 * math.sin(rad)

            # Spoke line
            p.setPen(QPen(QColor('#4a9eff'), 3, Qt.PenStyle.SolidLine,
                          Qt.PenCapStyle.RoundCap))
            p.drawLine(int(x1), int(y1), int(x2), int(y2))

            # End node — cardinal directions bigger
            node_r = 10 if angle % 90 == 0 else 7
            p.setBrush(QBrush(QColor('#1976d2')))
            p.setPen(QPen(QColor('#7dc4ff'), 2))
            p.drawEllipse(int(xn - node_r), int(yn - node_r), node_r * 2, node_r * 2)

        # "AI" text in centre
        font = QFont("Arial", 36, QFont.Weight.Bold)
        p.setFont(font)
        p.setPen(QColor('#ffffff'))
        p.drawText(pix.rect(), Qt.AlignmentFlag.AlignCenter, "AI")

        p.end()
        return QIcon(pix)

    @staticmethod
    def color_picker_icon(size: int = 20, color: str = None) -> QIcon: #vers 8
        """Eyedropper / colour picker icon."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M20.71 5.63l-2.34-2.34a1 1 0 0 0-1.41 0l-3.12 3.12-1.41-1.41
                     -1.42 1.41 1.41 1.42-6.6 6.6A2 2 0 0 0 5 16v3h3
                     a2 2 0 0 0 1.42-.59l6.6-6.6 1.41 1.42 1.42-1.42
                     -1.42-1.41 3.12-3.12a1 1 0 0 0 0-1.65z"
                  fill="currentColor"/>
            <circle cx="6.5" cy="17.5" r="1.8" fill="currentColor" opacity="0.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def render_style_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Cycle render style — sphere half solid half wireframe,
        the classic 3D app render mode indicator."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <clipPath id="lhalf"><rect x="0" y="0" width="12" height="24"/></clipPath>
            <clipPath id="rhalf"><rect x="12" y="0" width="12" height="24"/></clipPath>
            <!-- Left half: solid filled -->
            <circle cx="12" cy="12" r="9"
                fill="currentColor" opacity="0.7" clip-path="url(#lhalf)"/>
            <!-- Right half: wireframe lines -->
            <circle cx="12" cy="12" r="9"
                stroke="currentColor" stroke-width="1.5" fill="none"
                clip-path="url(#rhalf)"/>
            <ellipse cx="12" cy="12" rx="4.5" ry="9"
                stroke="currentColor" stroke-width="1" fill="none"
                clip-path="url(#rhalf)"/>
            <line x1="12" y1="3" x2="12" y2="21"
                stroke="currentColor" stroke-width="1.5"/>
            <!-- Outer ring -->
            <circle cx="12" cy="12" r="9"
                stroke="currentColor" stroke-width="1.8" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def render_settings_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Render settings — three horizontal sliders, standard settings metaphor."""
        svg_data = '''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <line x1="3" y1="6"  x2="21" y2="6"
                stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <line x1="3" y1="12" x2="21" y2="12"
                stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <line x1="3" y1="18" x2="21" y2="18"
                stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
            <circle cx="8"  cy="6"  r="2.5" fill="currentColor"/>
            <circle cx="16" cy="12" r="2.5" fill="currentColor"/>
            <circle cx="10" cy="18" r="2.5" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod #added from img Factory
    def _colour_picker_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Colour picker icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M12 4v6M12 14v6M4 12h6M14 12h6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def checkerboard_icon(size: int = 20, color: str = None) -> QIcon: #vers 7
        """Checkerboard pattern icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="0" y="0" width="6" height="6" fill="currentColor"/>
            <rect x="6" y="6" width="6" height="6" fill="currentColor"/>
            <rect x="12" y="0" width="6" height="6" fill="currentColor"/>
            <rect x="18" y="6" width="6" height="6" fill="currentColor"/>
            <rect x="0" y="12" width="6" height="6" fill="currentColor"/>
            <rect x="6" y="18" width="6" height="6" fill="currentColor"/>
            <rect x="12" y="12" width="6" height="6" fill="currentColor"/>
            <rect x="18" y="18" width="6" height="6" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    
    @staticmethod
    def checkerpat_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Checker pattern at 45 degree angle"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <g transform="rotate(45 12 12)">
                <rect x="6" y="6" width="4" height="4" fill="currentColor"/>
                <rect x="14" y="6" width="4" height="4" fill="currentColor"/>
                <rect x="10" y="10" width="4" height="4" fill="currentColor"/>
                <rect x="6" y="14" width="4" height="4" fill="currentColor"/>
                <rect x="14" y="14" width="4" height="4" fill="currentColor"/>
            </g>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    #Paint Icons

    @staticmethod
    def dp_pencil_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Classic pencil - coloured segments (wood body, metal ferrule,
        graphite tip, pink eraser cap) instead of a single flat fill,
        moving toward the lifelike multi-colour icon style."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpPencilWood" x1="0" y1="0" x2="1" y2="1">
                    <stop offset="0" stop-color="#e8c878"/>
                    <stop offset="1" stop-color="#c9a256"/>
                </linearGradient>
            </defs>
            <!-- Wood body -->
            <path d="M5.4 15.6 14.9 6.1l3.0 3.0-9.5 9.5-3.8.8z" fill="url(#dpPencilWood)" stroke="#8a6b2e" stroke-width="0.4"/>
            <!-- Graphite tip -->
            <path d="M5.4 15.6 3 21l5.4-2.4 1.1-1.1z" fill="#4a4a4a"/>
            <path d="M3 21l1.6-3.7 2.1 2.1z" fill="#2a2a2a"/>
            <!-- Metal ferrule -->
            <rect x="16.2" y="4.3" width="3.0" height="3.0" rx="0.4"
                transform="rotate(45 17.7 5.8)" fill="#b9bec6" stroke="#7d828a" stroke-width="0.3"/>
            <!-- Eraser cap -->
            <path d="M20.71 7.04a1 1 0 0 0 0-1.41l-2.34-2.34a1 1 0 0 0-1.41 0l-.62.62 3.75 3.75.62-.62z" fill="#e88fa8"/>
        </svg>''', size, color)

    @staticmethod
    def dp_eraser_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Classic pink block eraser - gradient body for a rounded-rubber
        look instead of a single flat fill."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpEraserGrad" x1="0" y1="0" x2="1" y2="1">
                    <stop offset="0" stop-color="#f0a0b8"/>
                    <stop offset="0.6" stop-color="#e07898"/>
                    <stop offset="1" stop-color="#c85878"/>
                </linearGradient>
            </defs>
            <path d="M15.14 3 21 8.86 12.7 17.16H7.83L3 12.33 10.34 5l4.8-2z"
                fill="url(#dpEraserGrad)" stroke="#a8425f" stroke-width="0.4"/>
            <path d="M10.34 5 3 12.33l2 2 8.1-8.1z" fill="#f8c0d0" opacity="0.55"/>
            <path d="M3 19h18v2H3z" fill="#7a5240"/>
        </svg>''', size, color)

    @staticmethod
    def dp_bucket_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Paint bucket - metallic gradient body with a colourful paint
        drip accent, instead of a single flat fill."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpBucketGrad" x1="0" y1="0" x2="1" y2="1">
                    <stop offset="0" stop-color="#d8dbe2"/>
                    <stop offset="1" stop-color="#9a9ea6"/>
                </linearGradient>
            </defs>
            <path d="M16.56 8.94L7.62 0 6.21 1.41l2.38 2.38-5.15 5.15a1.49 1.49 0 0 0 0 2.12l5.5 5.5c.29.29.68.44 1.06.44s.77-.15 1.06-.44l5.5-5.5c.59-.58.59-1.53 0-2.12zM5.21 10L10 5.21 14.79 10H5.21z"
                fill="url(#dpBucketGrad)" stroke="#6f7278" stroke-width="0.3"/>
            <path d="M5.21 10 10 5.21 14.79 10z" fill="#e05050"/>
            <path d="M19 11.5s-2 2.17-2 3.5c0 1.1.9 2 2 2s2-.9 2-2c0-1.33-2-3.5-2-3.5z" fill="#e05050" stroke="#a83c3c" stroke-width="0.3"/>
        </svg>''', size, color)

    @staticmethod
    def dp_brush_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Airbrush - 45° tilted spray can, gradient metallic body, fixed
        colour label band and trigger cap, light sparse mist. Nozzle
        points straight up (before the 45° rotation) rather than
        sideways from the can body - the previous sideways-nozzle
        silhouette read as an unfortunate shape at small size."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpBrushCanGrad" x1="0" y1="0" x2="1" y2="0">
                    <stop offset="0" stop-color="#8b8f98"/>
                    <stop offset="0.5" stop-color="#d8dbe2"/>
                    <stop offset="1" stop-color="#9a9ea6"/>
                </linearGradient>
            </defs>
            <g transform="rotate(45 12 12)">
                <rect x="8" y="10" width="8" height="11" rx="1.5" fill="url(#dpBrushCanGrad)"/>
                <rect x="8" y="15" width="8" height="3" fill="#3f8fd8" stroke="#2f6fb0" stroke-width="0.3"/>
                <rect x="10.5" y="6" width="3" height="4.5" rx="0.6" fill="url(#dpBrushCanGrad)"/>
                <circle cx="12" cy="5" r="2" fill="#d05050"/>
            </g>
            <circle cx="18" cy="4" r="0.8" fill="#9fd4ee"/>
            <circle cx="16" cy="2" r="0.6" fill="#9fd4ee"/>
            <circle cx="20" cy="6" r="0.6" fill="#9fd4ee"/>
            <circle cx="22" cy="3" r="0.5" fill="#9fd4ee"/>
            <circle cx="19" cy="7.5" r="0.5" fill="#9fd4ee"/>
        </svg>''', size, color)

    @staticmethod
    def dp_magnify_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Magnifying glass with + inside lens - glass-tinted lens and a
        gold/brass rim, instead of a single flat fill."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <radialGradient id="dpMagnifyLens" cx="0.35" cy="0.35" r="0.75">
                    <stop offset="0" stop-color="#dceefc" stop-opacity="0.55"/>
                    <stop offset="1" stop-color="#9fd4ee" stop-opacity="0.25"/>
                </radialGradient>
            </defs>
            <circle cx="10" cy="10" r="6.3" fill="url(#dpMagnifyLens)"/>
            <path fill-rule="evenodd" clip-rule="evenodd"
                d="M10 3a7 7 0 1 0 4.39 12.476l4.567 4.567 1.414-1.414-4.567-4.567A7 7 0 0 0 10 3zm-5 7a5 5 0 1 1 10 0 5 5 0 0 1-10 0z"
                fill="#d0a030"/>
            <rect x="9" y="7" width="2" height="6" rx="1" fill="currentColor"/>
            <rect x="7" y="9" width="6" height="2" rx="1" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def dp_line_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Diagonal line with round endpoints - fixed accent colour
        (green) for the line/endpoints, distinguishing it visually from
        the blue used for shape-drawing tools."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="5" cy="19" r="2.5" fill="#50b070"/>
            <circle cx="19" cy="5" r="2.5" fill="#50b070"/>
            <rect x="4" y="11" width="16" height="2.5" rx="1.25"
                transform="rotate(-45 12 12)" fill="#50b070"/>
        </svg>''', size, color)

    @staticmethod
    def dp_color_picker_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Eyedropper / colour picker - metal tip and coloured liquid
        accent inside the shaft, instead of a single flat fill."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpPickerMetal" x1="0" y1="0" x2="1" y2="1">
                    <stop offset="0" stop-color="#d8dbe2"/>
                    <stop offset="1" stop-color="#9a9ea6"/>
                </linearGradient>
            </defs>
            <path d="M20.71 5.63l-2.34-2.34a1 1 0 0 0-1.41 0l-3.12 3.12-1.41-1.41-1.42 1.41 1.41 1.42-6.6 6.6A2 2 0 0 0 5 16v3h3a2 2 0 0 0 1.42-.59l6.6-6.6 1.41 1.42 1.42-1.42-1.42-1.41 3.12-3.12a1 1 0 0 0 0-1.65z"
                fill="url(#dpPickerMetal)" stroke="#6f7278" stroke-width="0.3"/>
            <path d="M9.6 11.98l-4.18 4.18A1 1 0 0 0 5 16.7V19h2.3a1 1 0 0 0 .54-.42l4.18-4.18-2.42-2.42z" fill="#e05050"/>
        </svg>''', size, color)

    @staticmethod
    def dp_curve_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Bezier curve - green curve stroke matching the line tool,
        orange control handles/points for visual distinction from the
        curve itself."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M4 20 C4 8 20 16 20 4" fill="none" stroke="#50b070" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="4" y1="20" x2="4" y2="10" stroke="#e8a840" stroke-width="1.5" stroke-dasharray="2 1.5" stroke-linecap="round"/>
            <line x1="20" y1="4" x2="20" y2="14" stroke="#e8a840" stroke-width="1.5" stroke-dasharray="2 1.5" stroke-linecap="round"/>
            <rect x="2" y="8" width="4" height="4" fill="#e8a840"/>
            <rect x="18" y="12" width="4" height="4" fill="#e8a840"/>
            <circle cx="4" cy="20" r="2" fill="#50b070"/>
            <circle cx="20" cy="4" r="2" fill="#50b070"/>
        </svg>''', size, color)

    @staticmethod
    def dp_rect_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Rectangle outline - blue stroke with a subtle tinted fill,
        instead of a plain currentColor stroke, so outline vs filled
        mode reads clearly via colour, not just via fill-or-not."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2.5" y="2.5" width="19" height="19" fill="#5090e8" fill-opacity="0.15" stroke="#5090e8" stroke-width="3"/>
        </svg>''', size, color)

    @staticmethod
    def dp_filled_rect_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Filled rectangle - gradient fill for a glossy/dimensional chip
        look, instead of one flat currentColor fill."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpRectFillGrad" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#7ab0f0"/>
                    <stop offset="1" stop-color="#3060b0"/>
                </linearGradient>
            </defs>
            <rect x="2" y="2" width="20" height="20" fill="url(#dpRectFillGrad)"/>
        </svg>''', size, color)

    @staticmethod
    def dp_circle_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Ellipse outline - blue stroke with a subtle tinted fill,
        matching the rectangle outline treatment."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="9.5" fill="#5090e8" fill-opacity="0.15" stroke="#5090e8" stroke-width="3"/>
        </svg>''', size, color)

    @staticmethod
    def dp_filled_circle_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Filled ellipse - radial gradient for a glossy sphere look,
        instead of one flat currentColor fill."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <radialGradient id="dpCircleFillGrad" cx="0.35" cy="0.3" r="0.75">
                    <stop offset="0" stop-color="#9ac4f4"/>
                    <stop offset="1" stop-color="#3060b0"/>
                </radialGradient>
            </defs>
            <circle cx="12" cy="12" r="10" fill="url(#dpCircleFillGrad)"/>
        </svg>''', size, color)

    @staticmethod
    def dp_triangle_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Triangle outline - matches the Rect/Circle blue-stroke +
        tinted-fill treatment."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,2 22,22 2,22" fill="#5090e8" fill-opacity="0.15" stroke="#5090e8" stroke-width="3" stroke-linejoin="round"/>
        </svg>''', size, color)

    @staticmethod
    def dp_filled_triangle_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Filled triangle - gradient fill matching Filled Rect/Circle."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpTriFillGrad" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#7ab0f0"/>
                    <stop offset="1" stop-color="#3060b0"/>
                </linearGradient>
            </defs>
            <polygon points="12,2 22,22 2,22" fill="url(#dpTriFillGrad)"/>
        </svg>''', size, color)

    @staticmethod
    def dp_polygon_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Hexagon outline - matches Rect/Circle/Triangle treatment."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,2 22,7 22,17 12,22 2,17 2,7"
                fill="#5090e8" fill-opacity="0.15" stroke="#5090e8" stroke-width="3" stroke-linejoin="round"/>
        </svg>''', size, color)

    @staticmethod
    def dp_filled_polygon_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Filled hexagon - gradient fill matching the other filled shapes."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpPolyFillGrad" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#7ab0f0"/>
                    <stop offset="1" stop-color="#3060b0"/>
                </linearGradient>
            </defs>
            <polygon points="12,2 22,7 22,17 12,22 2,17 2,7" fill="url(#dpPolyFillGrad)"/>
        </svg>''', size, color)

    @staticmethod
    def dp_star_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Star outline - matches the other outline shapes' treatment."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,1 15.09,8.26 23,9.27 17.5,14.14 18.18,22.02 12,18.77 5.82,22.02 6.5,14.14 1,9.27 8.91,8.26"
                fill="#5090e8" fill-opacity="0.15" stroke="#5090e8" stroke-width="2" stroke-linejoin="round"/>
        </svg>''', size, color)

    @staticmethod
    def dp_filled_star_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Filled star - gold gradient, distinguishing it from the blue
        used for rect/circle/triangle/polygon (a filled star reads more
        naturally as gold than blue)."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpStarFillGrad" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#f4d060"/>
                    <stop offset="1" stop-color="#c8941f"/>
                </linearGradient>
            </defs>
            <polygon points="12,1 15.09,8.26 23,9.27 17.5,14.14 18.18,22.02 12,18.77 5.82,22.02 6.5,14.14 1,9.27 8.91,8.26"
                fill="url(#dpStarFillGrad)"/>
        </svg>''', size, color)

    @staticmethod
    def dp_select_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Marquee select - cyan dashed rectangle with solid corner
        handles, matching the marching-ants selection colour family
        rather than currentColor, so selection tools read as their own
        visual group distinct from shape-drawing tools."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="2" width="20" height="20"
                fill="none" stroke="#40c8d8" stroke-width="2" stroke-dasharray="4 3"/>
            <rect x="0.5" y="0.5" width="4" height="4" fill="#40c8d8"/>
            <rect x="19.5" y="0.5" width="4" height="4" fill="#40c8d8"/>
            <rect x="0.5" y="19.5" width="4" height="4" fill="#40c8d8"/>
            <rect x="19.5" y="19.5" width="4" height="4" fill="#40c8d8"/>
        </svg>''', size, color)

    @staticmethod
    def dp_select_ellipse_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Ellipse select - cyan dashed ellipse with solid handles, same selection family as select."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <ellipse cx="12" cy="12" rx="10" ry="10" fill="none" stroke="#40c8d8" stroke-width="2" stroke-dasharray="4 3"/>
            <rect x="9.8" y="0.3" width="4.4" height="4.4" fill="#40c8d8"/>
            <rect x="9.8" y="19.3" width="4.4" height="4.4" fill="#40c8d8"/>
            <rect x="0.3" y="9.8" width="4.4" height="4.4" fill="#40c8d8"/>
            <rect x="19.3" y="9.8" width="4.4" height="4.4" fill="#40c8d8"/>
        </svg>''', size, color)

    @staticmethod
    def dp_drape_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Drape - blue cloth with a round hole to work in."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path fill-rule="evenodd" fill="#2f4fb8" fill-opacity="0.85" d="M2 2h20v20H2z M12 6a6 6 0 1 0 0.01 0z"/>
            <circle cx="12" cy="12" r="6" fill="none" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
        </svg>''', size, color)

    @staticmethod
    def dp_drape_invert_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Invert drape - holes become cloth patches, cloth becomes open."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="2" width="20" height="20" fill="none" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
            <circle cx="12" cy="12" r="6" fill="#2f4fb8" fill-opacity="0.85"/>
            <path d="M4 9a8 8 0 0 1 8-6" fill="none" stroke="#ffffff" stroke-width="1.8" stroke-linecap="round"/>
            <path d="M20 15a8 8 0 0 1-8 6" fill="none" stroke="#ffffff" stroke-width="1.8" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def dp_drape_lock_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Lock editing - cloth with padlock over the closed area."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="2" width="20" height="20" rx="2" fill="#2f4fb8" fill-opacity="0.85"/>
            <rect x="7" y="11" width="10" height="8" rx="1.5" fill="#ffffff"/>
            <path d="M9 11V8.5a3 3 0 0 1 6 0V11" fill="none" stroke="#ffffff" stroke-width="2"/>
        </svg>''', size, color)

    @staticmethod
    def dp_recolour_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Recolour selection - three tinted discs inside a dashed hole."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="10" fill="none" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
            <circle cx="9.5" cy="10" r="4.2" fill="#e8403a" fill-opacity="0.85"/>
            <circle cx="14.5" cy="10" r="4.2" fill="#3acb55" fill-opacity="0.85"/>
            <circle cx="12" cy="14.5" r="4.2" fill="#3a6be8" fill-opacity="0.85"/>
        </svg>''', size, color)

    @staticmethod
    def dp_hole_fill_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Fill hole - solid colour in a round hole."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="9" fill="#e8a23a" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
        </svg>''', size, color)

    @staticmethod
    def dp_hole_clear_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Clear hole to transparent - checkerboard disc."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <clipPath id="hc"><circle cx="12" cy="12" r="9"/></clipPath>
            <g clip-path="url(#hc)"><rect x="2" y="2" width="20" height="20" fill="#ffffff"/>
            <rect x="2" y="2" width="5" height="5" fill="#9aa0aa"/><rect x="12" y="2" width="5" height="5" fill="#9aa0aa"/>
            <rect x="7" y="7" width="5" height="5" fill="#9aa0aa"/><rect x="17" y="7" width="5" height="5" fill="#9aa0aa"/>
            <rect x="2" y="12" width="5" height="5" fill="#9aa0aa"/><rect x="12" y="12" width="5" height="5" fill="#9aa0aa"/>
            <rect x="7" y="17" width="5" height="5" fill="#9aa0aa"/><rect x="17" y="17" width="5" height="5" fill="#9aa0aa"/></g>
            <circle cx="12" cy="12" r="9" fill="none" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
        </svg>''', size, color)

    @staticmethod
    def dp_hole_alpha_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Set alpha in hole - disc fading to transparent."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs><linearGradient id="ha" x1="0" x2="1"><stop offset="0" stop-color="#e8a23a" stop-opacity="1"/><stop offset="1" stop-color="#e8a23a" stop-opacity="0.1"/></linearGradient></defs>
            <circle cx="12" cy="12" r="9" fill="url(#ha)" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
        </svg>''', size, color)

    @staticmethod
    def dp_hole_invert_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Invert colours in hole - disc half light, half dark."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M12 3a9 9 0 0 0 0 18z" fill="#f2f2f2"/>
            <path d="M12 3a9 9 0 0 1 0 18z" fill="#1c1c1c"/>
            <circle cx="12" cy="12" r="9" fill="none" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
        </svg>''', size, color)

    @staticmethod
    def dp_hole_toalpha_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Colour to alpha - picked colour in the hole becomes transparent."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs><clipPath id="ta"><circle cx="12" cy="12" r="9"/></clipPath></defs>
            <g clip-path="url(#ta)"><rect x="2" y="2" width="10" height="20" fill="#e8a23a"/>
            <rect x="12" y="2" width="10" height="20" fill="#ffffff"/>
            <rect x="12" y="2" width="5" height="5" fill="#9aa0aa"/><rect x="17" y="7" width="5" height="5" fill="#9aa0aa"/>
            <rect x="12" y="12" width="5" height="5" fill="#9aa0aa"/><rect x="17" y="17" width="5" height="5" fill="#9aa0aa"/></g>
            <circle cx="12" cy="12" r="9" fill="none" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
        </svg>''', size, color)

    @staticmethod
    def dp_pick_alpha_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Pick colour to alpha - pipette over a checkered transparent patch."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="9" width="13" height="13" fill="#ffffff"/>
            <rect x="2" y="9" width="4" height="4" fill="#9aa0aa"/><rect x="10" y="9" width="4" height="4" fill="#9aa0aa"/>
            <rect x="6" y="13" width="4" height="4" fill="#9aa0aa"/><rect x="14" y="13" width="1" height="4" fill="#9aa0aa"/>
            <rect x="2" y="17" width="4" height="4" fill="#9aa0aa"/><rect x="10" y="17" width="4" height="4" fill="#9aa0aa"/>
            <rect x="2" y="9" width="13" height="13" fill="none" stroke="#40c8d8" stroke-width="1.4" stroke-dasharray="3 2"/>
            <path d="M20.5 3.5a2.1 2.1 0 0 0-3 0l-3.2 3.2-1-1-1.4 1.4 1 1-5 5 .7 2.2 2.2.7 5-5 1 1 1.4-1.4-1-1 3.3-3.2a2.1 2.1 0 0 0 0-3z" fill="#e8a23a" stroke="#1c1c1c" stroke-width="0.8"/>
        </svg>''', size, color)

    @staticmethod
    def dp_hole_fillalpha_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Add colour to alpha - transparent pixels in the hole take the colour."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs><clipPath id="fa"><circle cx="12" cy="12" r="9"/></clipPath></defs>
            <g clip-path="url(#fa)"><rect x="2" y="2" width="20" height="20" fill="#9aa0aa"/>
            <rect x="7" y="7" width="10" height="10" fill="#3a6be8"/>
            <rect x="2" y="2" width="5" height="5" fill="#ffffff"/><rect x="12" y="2" width="5" height="5" fill="#ffffff"/>
            <rect x="2" y="12" width="5" height="5" fill="#ffffff"/><rect x="17" y="17" width="5" height="5" fill="#ffffff"/></g>
            <circle cx="12" cy="12" r="9" fill="none" stroke="#40c8d8" stroke-width="1.6" stroke-dasharray="3 2"/>
        </svg>''', size, color)

    @staticmethod
    def dp_drape_colour_add_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Pick colour, add it to the open area - pipette with plus."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M4 20l1-4 9-9 3 3-9 9z" fill="#40c8d8" stroke="#40c8d8" stroke-width="1" stroke-linejoin="round"/>
            <path d="M13 6l2-2a2.2 2.2 0 0 1 3 0l2 2a2.2 2.2 0 0 1 0 3l-2 2z" fill="#40c8d8"/>
            <circle cx="18" cy="18" r="5" fill="#2f4fb8"/><path d="M18 15.5v5M15.5 18h5" stroke="#ffffff" stroke-width="1.8" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def dp_drape_colour_sub_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Pick colour, cut it out of the open area - pipette with minus."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M4 20l1-4 9-9 3 3-9 9z" fill="#40c8d8" stroke="#40c8d8" stroke-width="1" stroke-linejoin="round"/>
            <path d="M13 6l2-2a2.2 2.2 0 0 1 3 0l2 2a2.2 2.2 0 0 1 0 3l-2 2z" fill="#40c8d8"/>
            <circle cx="18" cy="18" r="5" fill="#2f4fb8"/><path d="M15.5 18h5" stroke="#ffffff" stroke-width="1.8" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def dp_lasso_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Freehand lasso with tail - matches the select tool's cyan
        selection-family colour."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M12 3C6 3 3 7 3 11s3 6 6 6c2 0 3-1 3-2s-1-2-3-2c-1.7 0-3-1.3-3-3s1.3-4 6-4 6 2.3 6 4-1.3 3-3 3"
                fill="none" stroke="#40c8d8" stroke-width="2.2" stroke-linecap="round" stroke-dasharray="3.5 2"/>
            <line x1="15" y1="16" x2="21" y2="22" stroke="#40c8d8" stroke-width="2.5" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def dp_filled_lasso_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Filled lasso - solid closed shape, gradient fill in the same
        cyan selection family as the outline lasso/select tools."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpLassoFillGrad" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#70dce8"/>
                    <stop offset="1" stop-color="#1898a8"/>
                </linearGradient>
            </defs>
            <path d="M12 3C6 3 3 7 3 11s3 6 6 6c2 0 3-1 3-2s-1-2-3-2c-1.7 0-3-1.3-3-3s1.3-4 6-4 6 2.3 6 4-1.3 3-3 3 Z"
                fill="url(#dpLassoFillGrad)"/>
        </svg>''', size, color)

    @staticmethod
    def dp_text_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Bold T with I-beam cursor - coloured gradient T for visual
        identity, cursor stays theme-tinted since it's a UI element,
        not part of the 'object' the tool represents."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpTextGrad" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#5090e8"/>
                    <stop offset="1" stop-color="#3060b0"/>
                </linearGradient>
            </defs>
            <text x="2" y="20" font-family="serif" font-size="22" font-weight="bold" fill="url(#dpTextGrad)">T</text>
            <line x1="18" y1="8" x2="18" y2="20" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <line x1="16" y1="8" x2="20" y2="8" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <line x1="16" y1="20" x2="20" y2="20" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def dp_stamp_icon(size: int = 20, color: str = None) -> QIcon: #vers 4
        """Rubber stamp - dark handle, grey body, red ink line, instead
        of a single flat currentColor fill throughout."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpStampHandle" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#5a5a5a"/>
                    <stop offset="1" stop-color="#2a2a2a"/>
                </linearGradient>
                <linearGradient id="dpStampBody" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#d8dbe2"/>
                    <stop offset="1" stop-color="#9a9ea6"/>
                </linearGradient>
            </defs>
            <rect x="8" y="2" width="8" height="7" rx="2" fill="url(#dpStampHandle)"/>
            <rect x="10" y="9" width="4" height="4" fill="#7d828a"/>
            <rect x="2" y="13" width="20" height="6" rx="2" fill="url(#dpStampBody)" stroke="#6f7278" stroke-width="0.3"/>
            <rect x="2" y="21" width="20" height="2" rx="1" fill="#d05050"/>
        </svg>''', size, color)

    @staticmethod
    def dp_crop_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Crop - two L-shaped corner brackets in a fixed accent colour
        with a subtle tinted guide frame between them, instead of a
        single flat currentColor fill."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="6" y="6" width="12" height="12" fill="#e8c840" fill-opacity="0.12" stroke="#e8c840" stroke-width="0.75" stroke-dasharray="2 1.5"/>
            <path d="M2 6h4v2H4v10h10v-2h2v4H2z" fill="#e8c840"/>
            <path d="M22 18h-4v-2h2V6H10v2H8V2h14z" fill="#e8c840"/>
        </svg>''', size, color)

    @staticmethod
    def dp_resize_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Resize - orange corner arrows expanding outward, distinct
        accent colour from the shape-drawing/selection tool families."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M2 2h7v2H4v5H2z" fill="#e8a840"/>
            <path d="M22 2v7h-2V4h-5V2z" fill="#e8a840"/>
            <path d="M2 22v-7h2v5h5v2z" fill="#e8a840"/>
            <path d="M22 22h-7v-2h5v-5h2z" fill="#e8a840"/>
            <line x1="2" y1="2" x2="9" y2="9" stroke="#e8a840" stroke-width="1.5"/>
            <line x1="22" y1="2" x2="15" y2="9" stroke="#e8a840" stroke-width="1.5"/>
            <line x1="2" y1="22" x2="9" y2="15" stroke="#e8a840" stroke-width="1.5"/>
            <line x1="22" y1="22" x2="15" y2="15" stroke="#e8a840" stroke-width="1.5"/>
        </svg>''', size, color)

    @staticmethod
    def dp_dither_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Dither - true two-colour checkerboard (black/white) instead of
        one colour at varying opacity, more clearly showing the concept
        of dithering between two distinct colours."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2"  y="2"  width="5" height="5" fill="#1a1a1a"/>
            <rect x="9"  y="2"  width="5" height="5" fill="#f0f0f0"/>
            <rect x="16" y="2"  width="6" height="5" fill="#1a1a1a"/>
            <rect x="2"  y="9"  width="5" height="5" fill="#f0f0f0"/>
            <rect x="9"  y="9"  width="5" height="5" fill="#1a1a1a"/>
            <rect x="16" y="9"  width="6" height="5" fill="#f0f0f0"/>
            <rect x="2"  y="16" width="5" height="6" fill="#1a1a1a"/>
            <rect x="9"  y="16" width="5" height="6" fill="#f0f0f0"/>
            <rect x="16" y="16" width="6" height="6" fill="#1a1a1a"/>
        </svg>''', size, color)

    @staticmethod
    def dp_symmetry_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Symmetry - red dashed mirror axis, blue mirrored strokes on
        each side to visually show the mirroring concept."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <line x1="12" y1="2" x2="12" y2="22" stroke="#d05050" stroke-width="1.5" stroke-dasharray="2,2"/>
            <path d="M3 6 Q6 4 8 10 Q9 14 7 18" stroke="#5090e8" stroke-width="2" fill="none"/>
            <path d="M21 6 Q18 4 16 10 Q15 14 17 18" stroke="#5090e8" stroke-width="2" fill="none"/>
        </svg>''', size, color)
    @staticmethod
    def dropper_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Eyedropper / colour picker tool"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M20.71 5.63l-2.34-2.34a1 1 0 0 0-1.41 0l-3.12 3.12-1.41-1.42-1.42 1.42
                     1.41 1.41-6.6 6.6A2 2 0 0 0 5 16v3h3a2 2 0 0 0 1.42-.59l6.6-6.6
                     1.41 1.42 1.42-1.42-1.42-1.41 3.12-3.12a1 1 0 0 0 0-1.65z"
                  stroke="currentColor" stroke-width="1.2" fill="none"/>
            <circle cx="7.5" cy="17.5" r="1" fill="currentColor" opacity="0.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def fill_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Bucket fill / flood fill tool"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M16.56 8.94L7.62 0 6.21 1.41l2.38 2.38-5.15 5.15a1.49 1.49 0 0 0 0
                     2.12l5.5 5.5c.29.29.68.44 1.06.44s.77-.15 1.06-.44l5.5-5.5c.59-.58
                     .59-1.53 0-2.12zM5.21 10L10 5.21 14.79 10H5.21z"
                  fill="currentColor" opacity="0.9"/>
            <path d="M19 11.5s-2 2.17-2 3.5a2 2 0 1 0 4 0c0-1.33-2-3.5-2-3.5z"
                  fill="currentColor" opacity="0.7"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def undo_paint_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Undo arrow"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M12.5 8c-2.65 0-5.05.99-6.9 2.6L2 7v9h9l-3.62-3.62c1.39-1.16
                     3.16-1.88 5.12-1.88 3.54 0 6.55 2.31 7.6 5.5l2.37-.78C21.08
                     11.03 17.15 8 12.5 8z"
                  fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surfaceedit_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Grid mesh with edit point"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M3 3h18v18H3z" stroke="currentColor" stroke-width="1" fill="none"/>
            <line x1="3" y1="9" x2="21" y2="9" stroke="currentColor" stroke-width="0.5"/>
            <line x1="3" y1="15" x2="21" y2="15" stroke="currentColor" stroke-width="0.5"/>
            <line x1="9" y1="3" x2="9" y2="21" stroke="currentColor" stroke-width="0.5"/>
            <line x1="15" y1="3" x2="15" y2="21" stroke="currentColor" stroke-width="0.5"/>
            <circle cx="12" cy="12" r="2" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def edit_model_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Edit Model: 'Ed' in a rounded box"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="1.5" y="3.5" width="21" height="17" rx="3" stroke="currentColor" stroke-width="1.6" fill="none"/>
            <text x="12" y="16.5" font-family="Arial,sans-serif" font-size="11" font-weight="bold"
                  text-anchor="middle" fill="currentColor">Ed</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surfaceedit_icon_b(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Checkerboard with highlighted square"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="3" y="3" width="6" height="6" fill="currentColor" opacity="0.3"/>
            <rect x="15" y="3" width="6" height="6" fill="currentColor" opacity="0.3"/>
            <rect x="9" y="9" width="6" height="6" fill="currentColor"/>
            <rect x="3" y="15" width="6" height="6" fill="currentColor" opacity="0.3"/>
            <rect x="15" y="15" width="6" height="6" fill="currentColor" opacity="0.3"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surfaceedit_icon_c(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Wireframe surface with nodes"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M4 8 Q12 4, 20 8" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M4 12 Q12 10, 20 12" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M4 16 Q12 14, 20 16" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <circle cx="4" cy="8" r="1.5" fill="currentColor"/>
            <circle cx="12" cy="6" r="1.5" fill="currentColor"/>
            <circle cx="20" cy="8" r="1.5" fill="currentColor"/>
            <circle cx="12" cy="12" r="1.5" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surfaceedit_icon_d(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Layered surfaces"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="4" y="4" width="16" height="4" fill="currentColor" opacity="0.3"/>
            <rect x="6" y="10" width="16" height="4" fill="currentColor" opacity="0.6"/>
            <rect x="4" y="16" width="16" height="4" fill="currentColor"/>
            <path d="M20 12 L22 12 L20 14 L18 12 L20 12" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    #surface types
    @staticmethod
    def surface_grass_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Grass/vegetation surface"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M4 20 L4 14 Q4 10, 8 10" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M8 20 L8 12 Q8 8, 12 8" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M12 20 L12 10 Q12 6, 16 6" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M16 20 L16 14 Q16 10, 20 10" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <line x1="2" y1="20" x2="22" y2="20" stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_concrete_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Concrete/stone surface"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="3" y="8" width="18" height="10" fill="currentColor" opacity="0.3"/>
            <circle cx="7" cy="11" r="1" fill="currentColor"/>
            <circle cx="13" cy="13" r="0.8" fill="currentColor"/>
            <circle cx="17" cy="10" r="0.6" fill="currentColor"/>
            <circle cx="10" cy="15" r="0.7" fill="currentColor"/>
            <circle cx="19" cy="15" r="0.5" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_metal_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Metal surface"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="3" y="8" width="18" height="8" fill="currentColor" opacity="0.5"/>
            <line x1="3" y1="10" x2="21" y2="10" stroke="currentColor" stroke-width="0.5" opacity="0.8"/>
            <line x1="3" y1="12" x2="21" y2="12" stroke="currentColor" stroke-width="1" opacity="1"/>
            <line x1="3" y1="14" x2="21" y2="14" stroke="currentColor" stroke-width="0.5" opacity="0.8"/>
            <circle cx="6" cy="12" r="0.8" fill="currentColor"/>
            <circle cx="18" cy="12" r="0.8" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_wood_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Wood surface"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="3" y="8" width="18" height="8" fill="currentColor" opacity="0.3"/>
            <path d="M5 8 Q8 10, 5 12 Q8 14, 5 16" stroke="currentColor" stroke-width="0.8" fill="none"/>
            <path d="M10 8 Q13 10, 10 12 Q13 14, 10 16" stroke="currentColor" stroke-width="0.8" fill="none"/>
            <path d="M15 8 Q18 10, 15 12 Q18 14, 15 16" stroke="currentColor" stroke-width="0.8" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_water_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Water surface"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M2 12 Q5 9, 8 12 T14 12 T20 12 T26 12" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M2 15 Q5 13, 8 15 T14 15 T20 15 T26 15" stroke="currentColor" stroke-width="1.5" fill="none" opacity="0.6"/>
            <path d="M2 18 Q5 17, 8 18 T14 18 T20 18 T26 18" stroke="currentColor" stroke-width="1" fill="none" opacity="0.3"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_sand_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Sand/dirt surface"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="3" y="10" width="18" height="8" fill="currentColor" opacity="0.2"/>
            <circle cx="5" cy="12" r="0.5" fill="currentColor"/>
            <circle cx="8" cy="14" r="0.6" fill="currentColor"/>
            <circle cx="11" cy="11" r="0.4" fill="currentColor"/>
            <circle cx="14" cy="15" r="0.5" fill="currentColor"/>
            <circle cx="17" cy="13" r="0.6" fill="currentColor"/>
            <circle cx="20" cy="16" r="0.4" fill="currentColor"/>
            <circle cx="7" cy="16" r="0.5" fill="currentColor"/>
            <circle cx="13" cy="13" r="0.4" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_glass_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Glass surface"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="4" y="6" width="16" height="12" fill="currentColor" opacity="0.1" stroke="currentColor" stroke-width="1.5"/>
            <line x1="8" y1="8" x2="10" y2="10" stroke="currentColor" stroke-width="1" opacity="0.6"/>
            <line x1="14" y1="12" x2="16" y2="14" stroke="currentColor" stroke-width="0.8" opacity="0.4"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_rubber_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Rubber/tire surface"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="3" y="9" width="18" height="7" fill="currentColor" opacity="0.4" rx="1"/>
            <line x1="6" y1="11" x2="6" y2="14" stroke="currentColor" stroke-width="1.5"/>
            <line x1="10" y1="11" x2="10" y2="14" stroke="currentColor" stroke-width="1.5"/>
            <line x1="14" y1="11" x2="14" y2="14" stroke="currentColor" stroke-width="1.5"/>
            <line x1="18" y1="11" x2="18" y2="14" stroke="currentColor" stroke-width="1.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_hex_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Hexagon/honeycomb pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M12 4 L15 6 L15 10 L12 12 L9 10 L9 6 Z" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M6 8 L9 10 L9 14 L6 16 L3 14 L3 10 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <path d="M18 8 L21 10 L21 14 L18 16 L15 14 L15 10 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <path d="M12 12 L15 14 L15 18 L12 20 L9 18 L9 14 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_triangle_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Triangle pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M12 4 L18 14 L6 14 Z" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M6 14 L12 20 L3 20 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <path d="M12 14 L18 20 L12 20 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <path d="M18 14 L21 20 L18 20 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_diamond_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Diamond pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M12 4 L18 10 L12 16 L6 10 Z" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M12 16 L16 20 L12 20 L8 20 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <path d="M4 10 L6 10 L4 12 L2 10 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <path d="M18 10 L20 10 L18 12 L18 10 Z" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_circle_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Circle pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <circle cx="12" cy="12" r="5" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <circle cx="6" cy="6" r="2" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <circle cx="18" cy="6" r="2" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <circle cx="6" cy="18" r="2" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <circle cx="18" cy="18" r="2" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_square_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Square grid pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="7" y="7" width="10" height="10" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <rect x="3" y="3" width="6" height="6" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <rect x="15" y="3" width="6" height="6" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <rect x="3" y="15" width="6" height="6" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
            <rect x="15" y="15" width="6" height="6" stroke="currentColor" stroke-width="1" fill="none" opacity="0.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_brick_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Brick pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="3" y="6" width="8" height="4" stroke="currentColor" stroke-width="1" fill="none"/>
            <rect x="13" y="6" width="8" height="4" stroke="currentColor" stroke-width="1" fill="none"/>
            <rect x="3" y="11" width="5" height="4" stroke="currentColor" stroke-width="1" fill="none"/>
            <rect x="9" y="11" width="6" height="4" stroke="currentColor" stroke-width="1" fill="none"/>
            <rect x="16" y="11" width="5" height="4" stroke="currentColor" stroke-width="1" fill="none"/>
            <rect x="3" y="16" width="8" height="4" stroke="currentColor" stroke-width="1" fill="none"/>
            <rect x="13" y="16" width="8" height="4" stroke="currentColor" stroke-width="1" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_wave_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Wave pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M2 8 Q4 6, 6 8 T10 8 T14 8 T18 8 T22 8" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M2 12 Q4 10, 6 12 T10 12 T14 12 T18 12 T22 12" stroke="currentColor" stroke-width="1.5" fill="none"/>
            <path d="M2 16 Q4 14, 6 16 T10 16 T14 16 T18 16 T22 16" stroke="currentColor" stroke-width="1.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_dot_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Dot pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <circle cx="6" cy="6" r="1.5" fill="currentColor"/>
            <circle cx="12" cy="6" r="1.5" fill="currentColor"/>
            <circle cx="18" cy="6" r="1.5" fill="currentColor"/>
            <circle cx="6" cy="12" r="1.5" fill="currentColor"/>
            <circle cx="12" cy="12" r="1.5" fill="currentColor"/>
            <circle cx="18" cy="12" r="1.5" fill="currentColor"/>
            <circle cx="6" cy="18" r="1.5" fill="currentColor"/>
            <circle cx="12" cy="18" r="1.5" fill="currentColor"/>
            <circle cx="18" cy="18" r="1.5" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_stripe_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Stripe pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <line x1="2" y1="6" x2="22" y2="6" stroke="currentColor" stroke-width="2.5"/>
            <line x1="2" y1="10" x2="22" y2="10" stroke="currentColor" stroke-width="2.5"/>
            <line x1="2" y1="14" x2="22" y2="14" stroke="currentColor" stroke-width="2.5"/>
            <line x1="2" y1="18" x2="22" y2="18" stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def surface_cross_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Cross/plus pattern"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <line x1="12" y1="4" x2="12" y2="20" stroke="currentColor" stroke-width="1.5"/>
            <line x1="4" y1="12" x2="20" y2="12" stroke="currentColor" stroke-width="1.5"/>
            <line x1="6" y1="4" x2="6" y2="8" stroke="currentColor" stroke-width="1" opacity="0.6"/>
            <line x1="18" y1="4" x2="18" y2="8" stroke="currentColor" stroke-width="1" opacity="0.6"/>
            <line x1="6" y1="16" x2="6" y2="20" stroke="currentColor" stroke-width="1" opacity="0.6"/>
            <line x1="18" y1="16" x2="18" y2="20" stroke="currentColor" stroke-width="1" opacity="0.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    #Missing Icons

    @staticmethod
    def _place_icon(size: int = 24, color: str = None) -> QIcon: #vers 7
        """Create/new icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M10 4v12M4 10h12" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def duplicate_icon(size: int = 24, color: str = None) -> QIcon: #vers 3
        """Duplicate: solid square over dotted copy"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M9,8 V3.5 Q9,2 10.5,2 H20.5 Q22,2 22,3.5 V13.5 Q22,15 20.5,15 H16" fill="none" stroke="currentColor" stroke-width="1.6" stroke-dasharray="2.2,1.8"/>
            <rect x="2" y="9" width="13" height="13" rx="1.5" fill="currentColor" fill-opacity="0.25" stroke="currentColor" stroke-width="1.8"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def check_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create check/verify icon - document with checkmark"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M14 2H6a2 2 0 00-2 2v16a2 2 0 002 2h12a2 2 0 002-2V8l-6-6z"
                fill="none" stroke="currentColor" stroke-width="2.5"/>
            <path d="M14 2v6h6"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M9 13l2 2 4-4"
                stroke="currentColor" stroke-width="2.5" fill="none"
                stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _bitdepth_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create bit depth icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M3,5H9V11H3V5M5,7V9H7V7H5M11,7H21V9H11V7M11,15H21V17H11V15M5,20L1.5,16.5L2.91,15.09L5,17.17L9.59,12.59L11,14L5,20Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _resize_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create resize icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path fill="currentColor"
                d="M10,21V19H6.41L10.91,14.5L9.5,13.09L5,17.59V14H3V21H10M14.5,10.91L19,6.41V10H21V3H14V5H17.59L13.09,9.5L14.5,10.91Z"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _warning_icon_svg(size: int = 24, color: str = None) -> QIcon: #vers 3
        """Create SVG warning icon for table display"""
        svg_data = """
        <svg width="16" height="16" viewBox="0 0 16 16">
            <path fill="#FFA500" d="M8 1l7 13H1z"/>
            <text x="8" y="12" font-size="10" fill="black" text-anchor="middle">!</text>
        </svg>
        """
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _resize_icon2(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Resize grip icon - diagonal arrows"""
        svg_data = '''<svg viewBox="0 0 20 20" fill="none">
            <path d="M14 6l-8 8M10 6h4v4M6 14v-4h4" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _upscale_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create AI upscale icon - brain/intelligence style"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <!-- Brain outline -->
            <path d="M12 3 C8 3 5 6 5 9 C5 10 5.5 11 6 12 C5.5 13 5 14 5 15 C5 18 8 21 12 21 C16 21 19 18 19 15 C19 14 18.5 13 18 12 C18.5 11 19 10 19 9 C19 6 16 3 12 3 Z"
                fill="none" stroke="currentColor" stroke-width="1.5"/>

            <!-- Neural pathways inside -->
            <path d="M9 8 L10 10 M14 8 L13 10 M10 12 L14 12 M9 14 L12 16 M15 14 L12 16"
                stroke="currentColor" stroke-width="1" fill="none"/>

            <!-- Upward indicator -->
            <path d="M19 8 L19 4 M17 6 L19 4 L21 6"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _upscaleb_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create AI upscale icon - sparkle/magic AI style"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <!-- Large sparkle -->
            <path d="M12 2 L13 8 L12 14 L11 8 Z M8 12 L2 11 L8 10 L14 11 Z"
                fill="currentColor"/>

            <!-- Small sparkles -->
            <circle cx="18" cy="6" r="1.5" fill="currentColor"/>
            <circle cx="6" cy="18" r="1.5" fill="currentColor"/>
            <circle cx="19" cy="16" r="1" fill="currentColor"/>

            <!-- Upward arrow -->
            <path d="M16 20 L20 20 M18 18 L18 22"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _upscalec_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create AI upscale icon - neural network style"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <!-- Neural network nodes -->
            <circle cx="6" cy="6" r="2" fill="currentColor"/>
            <circle cx="18" cy="6" r="2" fill="currentColor"/>
            <circle cx="6" cy="18" r="2" fill="currentColor"/>
            <circle cx="18" cy="18" r="2" fill="currentColor"/>
            <circle cx="12" cy="12" r="2.5" fill="currentColor"/>

            <!-- Connecting lines -->
            <path d="M7.5 7.5 L10.5 10.5 M13.5 10.5 L16.5 7.5 M7.5 16.5 L10.5 13.5 M13.5 13.5 L16.5 16.5"
                stroke="currentColor" stroke-width="1.5" fill="none"/>

            <!-- Upward arrow overlay -->
            <path d="M12 3 L12 9 M9 6 L12 3 L15 6"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def view_reset_icon(size: int = 20, color: str = None) -> QIcon: #vers 2
        """Reset view: eye inside two circling arrows"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M4.2,9.4 A8.3,8.3 0 0,1 18.6,6.3" fill="none" stroke="currentColor" stroke-width="1.7" stroke-linecap="round"/>
            <path d="M20.6,3.6 L20.3,8.4 L15.7,7.2 Z" fill="currentColor"/>
            <path d="M19.8,14.6 A8.3,8.3 0 0,1 5.4,17.7" fill="none" stroke="currentColor" stroke-width="1.7" stroke-linecap="round"/>
            <path d="M3.4,20.4 L3.7,15.6 L8.3,16.8 Z" fill="currentColor"/>
            <path d="M6.6,12 Q12,6.4 17.4,12 Q12,17.6 6.6,12 Z" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"/>
            <circle cx="12" cy="12" r="2" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def format_convert_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Convert format: red circle to green triangle"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="5.5" cy="12" r="4.3" fill="#e53935"/>
            <path d="M10.5,12 H14.5 M12.8,9.8 L15,12 L12.8,14.2" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M16.2,16.5 L19.6,7.5 L23,16.5 Z" fill="#43a047"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def uncompress_icon(size: int = 20, color: str = None) -> QIcon: #vers 8
        """G-clamp open, pad raised"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="1" width="22" height="20.6" rx="2" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <path d="M17,4.5 H5.5 V18 H17" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round"/>
            <path d="M12,4.5 L10,6.71 L14,7.43 L10,8.14 L14,8.86 L10,9.57 L14,10.29 L10,11.00 L12,11.00" fill="none" stroke="currentColor" stroke-width="1.2"/>
            <rect x="8" y="10.90" width="8" height="2" rx="0.5" fill="currentColor"/>
            <rect x="10" y="20.6" width="4" height="3" rx="0.4" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def solid_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Solid shaded sphere"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs><radialGradient id="sg" cx="35%" cy="35%">
              <stop offset="0%" stop-color="white" stop-opacity="0.6"/>
              <stop offset="100%" stop-color="currentColor" stop-opacity="1"/>
            </radialGradient></defs>
            <circle cx="12" cy="12" r="9" fill="url(#sg)" stroke="currentColor" stroke-width="1.2"/>
        </svg>''', size, color)

    @staticmethod
    def texture_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Textured sphere — grid lines on sphere"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="9" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <ellipse cx="12" cy="12" rx="5" ry="9" fill="none" stroke="currentColor" stroke-width="0.9"/>
            <line x1="3" y1="12" x2="21" y2="12" stroke="currentColor" stroke-width="0.9"/>
            <line x1="3.5" y1="7"  x2="20.5" y2="7"  stroke="currentColor" stroke-width="0.7"/>
            <line x1="3.5" y1="17" x2="20.5" y2="17" stroke="currentColor" stroke-width="0.7"/>
        </svg>''', size, color)

    @staticmethod
    def semi_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Semi-transparent — sphere with dashed edge"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="9" fill="currentColor" fill-opacity="0.25"
                    stroke="currentColor" stroke-width="1.4" stroke-dasharray="3 2"/>
        </svg>''', size, color)


    @staticmethod
    def wireframe_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Wireframe display mode — grid/mesh outline."""
        svg = (
            '<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">'
            '<path d="M3 3h7v7H3zM14 3h7v7h-7zM3 14h7v7H3zM14 14h7v7h-7z'
            'M10 6h4M6 10v4M18 10v4M10 18h4" '
            'stroke="currentColor" stroke-width="1.8" fill="none" '
            'stroke-linecap="round" stroke-linejoin="round"/>'
            '</svg>'
        )
        return SVGIconFactory._create_icon(svg, size, color)

    @staticmethod
    def bounds_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Bounding box display — dashed outer box."""
        svg = (
            '<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">'
            '<rect x="3" y="3" width="18" height="18" rx="1" '
            'stroke="currentColor" stroke-width="1.8" fill="none" '
            'stroke-dasharray="4 2"/>'
            '<circle cx="3" cy="3" r="1.5" fill="currentColor"/>'
            '<circle cx="21" cy="3" r="1.5" fill="currentColor"/>'
            '<circle cx="3" cy="21" r="1.5" fill="currentColor"/>'
            '<circle cx="21" cy="21" r="1.5" fill="currentColor"/>'
            '</svg>'
        )
        return SVGIconFactory._create_icon(svg, size, color)

    @staticmethod
    def reset_view_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Reset view / home — house or target crosshair."""
        svg = (
            '<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">'
            '<circle cx="12" cy="12" r="3" stroke="currentColor" '
            'stroke-width="1.8" fill="none"/>'
            '<path d="M12 2v4M12 18v4M2 12h4M18 12h4" '
            'stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>'
            '<path d="M12 7v2M12 15v2M7 12h2M15 12h2" '
            'stroke="currentColor" stroke-width="1.5" stroke-linecap="round" '
            'opacity="0.6"/>'
            '</svg>'
        )
        return SVGIconFactory._create_icon(svg, size, color)

    @staticmethod
    def compress_icon(size: int = 24, color: str = None) -> QIcon: #vers 3
        """G-clamp closed, pad down on base"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="1" y="1" width="22" height="20.6" rx="2" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <path d="M17,4.5 H5.5 V18 H17" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round"/>
            <path d="M12,4.5 L10,7.37 L14,8.74 L10,10.11 L14,11.49 L10,12.86 L14,14.23 L10,15.60 L12,15.60" fill="none" stroke="currentColor" stroke-width="1.2"/>
            <rect x="8" y="15.50" width="8" height="2" rx="0.5" fill="currentColor"/>
            <rect x="10" y="20.6" width="4" height="3" rx="0.4" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def build_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create build/construct icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M22,9 L12,2 L2,9 L12,16 L22,9 Z M12,18 L4,13 L4,19 L12,24 L20,19 L20,13 L12,18 Z"
                fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _sphere_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Sphere - Circle icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5"
                fill="none"/>
            <path d="M2 12h20M12 2a15.3 15.3 0 014 10 15.3 15.3 0 01-4 10 15.3 15.3 0 01-4-10 15.3 15.3 0 014-10z"
                stroke="currentColor" stroke-width="2.5"
                fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _box_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Box - Cube icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 16V8a2 2 0 00-1-1.73l-7-4a2 2 0 00-2 0l-7 4A2 2 0 003 8v8a2 2 0 001 1.73l7 4a2 2 0 002 0l7-4A2 2 0 0021 16z"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <polyline points="3.27 6.96 12 12.01 20.73 6.96"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="12" y1="22.08" x2="12" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _mesh_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Mesh - Grid/wireframe icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="18" height="18"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="3" y1="9" x2="21" y2="9"
                stroke="currentColor" stroke-width="2.5"/>
            <line x1="3" y1="15" x2="21" y2="15"
                stroke="currentColor" stroke-width="2.5"/>
            <line x1="9" y1="3" x2="9" y2="21"
                stroke="currentColor" stroke-width="2.5"/>
            <line x1="15" y1="3" x2="15" y2="21"
                stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _wireframe_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Wireframe mode icon"""
        svg_data = '''<svg viewBox="0 0 20 20" fill="none">
            <path d="M5 5 L15 5 L15 15 L5 15 Z" stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M5 10 L15 10 M10 5 L10 15" stroke="currentColor" stroke-width="1.5"/>
            <circle cx="5" cy="5" r="1.5" fill="currentColor"/>
            <circle cx="15" cy="5" r="1.5" fill="currentColor"/>
            <circle cx="15" cy="15" r="1.5" fill="currentColor"/>
            <circle cx="5" cy="15" r="1.5" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _bounds_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Bounding box icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <rect x="3" y="3" width="14" height="14" stroke="currentColor" stroke-width="2.5" fill="none" stroke-dasharray="3,2"/>
            <path d="M3 3 L7 3 M17 3 L13 3 M3 17 L7 17 M17 17 L13 17 M3 3 L3 7 M3 17 L3 13 M17 3 L17 7 M17 17 L17 13" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _reset_view_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Reset camera view icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M16 10A6 6 0 1 1 4 10M4 10l3-3m-3 3l3 3" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


# - CONTEXT MENU ICONS

    @staticmethod
    def _create_plus_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create New Entry - Plus icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <circle cx="12" cy="12" r="10" stroke="currentColor" stroke-width="2.5"/>
            <path d="M12 8v8M8 12h8" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _document_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Create New col - Document icon"""
        svg_data ='''<svg viewBox="0 0 24 24" fill="none">
            <path d="M14 2H6a2 2 0 00-2 2v16a2 2 0 002 2h12a2 2 0 002-2V8l-6-6z" stroke="currentColor" stroke-width="2.5"/>
            <path d="M14 2v6h6M16 13H8M16 17H8M10 9H8" stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _filter_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Filter/sliders icon"""
        svg_data = '''<svg viewBox="0 0 20 20" fill="none">
            <circle cx="6" cy="4" r="2" fill="currentColor"/>
            <rect x="5" y="8" width="2" height="8" fill="currentColor"/>
            <circle cx="14" cy="12" r="2" fill="currentColor"/>
            <rect x="13" y="4" width="2" height="6" fill="currentColor"/>
            <circle cx="10" cy="8" r="2" fill="currentColor"/>
            <rect x="9" y="12" width="2" height="4" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _pencil_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Edit - Pencil icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M17 3a2.83 2.83 0 114 4L7.5 20.5 2 22l1.5-5.5L17 3z" stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _create_eye_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """View - Eye icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M1 12s4-8 11-8 11 8 11 8-4 8-11 8-11-8-11-8z" stroke="currentColor" stroke-width="2.5"/>
            <circle cx="12" cy="12" r="3" stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _list_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Properties List - List icon"""
        svg_data = '''<svg viewBox="0 0 24 24" fill="none">
            <path d="M8 6h13M8 12h13M8 18h13M3 6h.01M3 12h.01M3 18h.01" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _import_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Import - Download arrow icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 15v4a2 2 0 01-2 2H5a2 2 0 01-2-2v-4"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <polyline points="7 10 12 15 17 10"
                    stroke="currentColor" stroke-width="2.5"
                    fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="12" y1="15" x2="12" y2="3"
                stroke="currentColor" stroke-width="2.5"
                stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def _export_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Export - Upload arrow icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 15v4a2 2 0 01-2 2H5a2 2 0 01-2-2v-4"
                stroke="currentColor" stroke-width="2.5"
                fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <polyline points="17 8 12 3 7 8"
                    stroke="currentColor" stroke-width="2.5"
                    fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="12" y1="3" x2="12" y2="15"
                stroke="currentColor" stroke-width="2.5"
                stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


# - FILE TYPE ICONS (Replace emojis in tabs)

    @staticmethod
    def get_img_file_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """IMG archive icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 16V8a2 2 0 00-1-1.73l-7-4a2 2 0 00-2 0l-7 4A2 2 0 003 8v8a2 2 0 001 1.73l7 4a2 2 0 002 0l7-4A2 2 0 0021 16z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M3.27 6.96L12 12.01l8.73-5.05M12 22.08V12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"/>
            <text x="12" y="15" font-size="6" fill="currentColor" text-anchor="middle" font-weight="bold">IMG</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_col_file_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """COL collision icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 2L4 6v6c0 5.5 3.8 10.7 8 12 4.2-1.3 8-6.5 8-12V6l-8-4z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M8 12l2 2 6-6"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_txd_file_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """TXD texture icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="18" height="18" rx="2"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <circle cx="8.5" cy="8.5" r="1.5" fill="currentColor"/>
            <path d="M21 15l-5-5L5 21"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <text x="12" y="20" font-size="5" fill="currentColor" text-anchor="middle" font-weight="bold">TXD</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_folder_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Folder icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 7v10a2 2 0 002 2h14a2 2 0 002-2V9a2 2 0 00-2-2h-7l-2-2H5a2 2 0 00-2 2z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_file_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Generic file icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M14 2H6a2 2 0 00-2 2v16a2 2 0 002 2h12a2 2 0 002-2V8l-6-6z"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M14 2v6h6"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


# - ACTION ICONS

    @staticmethod
    def get_trash_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Delete/trash icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <polyline points="3 6 5 6 21 6"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M19 6v14a2 2 0 01-2 2H7a2 2 0 01-2-2V6m3 0V4a2 2 0 012-2h4a2 2 0 012 2v2"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_refresh_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Refresh icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21.5 2v6h-6M2.5 22v-6h6M2 11.5a10 10 0 0117-7l2.5 2.5M22 12.5a10 10 0 01-17 7l-2.5-2.5"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_tearoff_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Tearoff/detach icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M18 13v6a2 2 0 01-2 2H5a2 2 0 01-2-2V8a2 2 0 012-2h6M15 3h6v6M10 14L21 3"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_checkmark_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Checkmark icon - Replaces ✓ emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <polyline points="20 6 9 17 4 12"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_palette_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Theme/palette icon - Replaces emoji"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 2a10 10 0 00-9.95 11.1C2.5 17.7 6.3 21 10.9 21h1.2a2 2 0 002-2v-.3c0-.5.2-1 .6-1.3.4-.4.6-.9.6-1.4 0-1.1-.9-2-2-2h-1.4a8 8 0 110-10.3"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <circle cx="7.5" cy="10.5" r="1.5" fill="currentColor"/>
            <circle cx="12" cy="7.5" r="1.5" fill="currentColor"/>
            <circle cx="16.5" cy="10.5" r="1.5" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_import_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Import/download icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 15v4a2 2 0 01-2 2H5a2 2 0 01-2-2v-4M7 10l5 5 5-5M12 15V3"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_export_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Export/upload icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 15v4a2 2 0 01-2 2H5a2 2 0 01-2-2v-4M17 8l-5-5-5 5M12 3v12"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_save_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Save icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M19 21H5a2 2 0 01-2-2V5a2 2 0 012-2h11l5 5v11a2 2 0 01-2 2z"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M17 21v-8H7v8M7 3v5h8"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_open_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Open file icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M14 2H6a2 2 0 00-2 2v16a2 2 0 002 2h12a2 2 0 002-2V8l-6-6z"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M14 2v6h6M12 11v6M9 14l3 3 3-3"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_close_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Close/X icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <line x1="18" y1="6" x2="6" y2="18"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="6" y1="6" x2="18" y2="18"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_add_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Add/plus icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <line x1="12" y1="5" x2="12" y2="19"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="5" y1="12" x2="19" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_remove_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Remove/minus icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <line x1="5" y1="12" x2="19" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_edit_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Edit/pencil icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M11 4H4a2 2 0 00-2 2v14a2 2 0 002 2h14a2 2 0 002-2v-7M18.5 2.5a2.121 2.121 0 013 3L12 15l-4 1 1-4 9.5-9.5z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_view_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """View/eye icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M1 12s4-8 11-8 11 8 11 8-4 8-11 8-11-8-11-8z"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <circle cx="12" cy="12" r="3"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_search_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Search/magnifying glass icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="11" cy="11" r="8"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <line x1="21" y1="21" x2="16.65" y2="16.65"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_settings_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Settings/gear icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="3"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M12 1v6m0 6v6M5.6 5.6l4.2 4.2m4.4 4.4l4.2 4.2M1 12h6m6 0h6M5.6 18.4l4.2-4.2m4.4-4.4l4.2-4.2"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_info_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Info/information icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <line x1="12" y1="16" x2="12" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="12" y1="8" x2="12.01" y2="8"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_warning_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Warning/alert triangle icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M10.29 3.86L1.82 18a2 2 0 001.71 3h16.94a2 2 0 001.71-3L13.71 3.86a2 2 0 00-3.42 0z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="12" y1="9" x2="12" y2="13"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="12" y1="17" x2="12.01" y2="17"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_error_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Error/X circle icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <line x1="15" y1="9" x2="9" y2="15"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="9" y1="9" x2="15" y2="15"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_success_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Success/checkmark circle icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <polyline points="9 12 11 14 15 10"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_package_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Package/box icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 16V8a2 2 0 00-1-1.73l-7-4a2 2 0 00-2 0l-7 4A2 2 0 003 8v8a2 2 0 001 1.73l7 4a2 2 0 002 0l7-4A2 2 0 0021 16z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <polyline points="3.27 6.96 12 12.01 20.73 6.96"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="12" y1="22.08" x2="12" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_shield_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Shield/protection icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_image_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Image/picture icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="18" height="18" rx="2" ry="2"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <circle cx="8.5" cy="8.5" r="1.5" fill="currentColor"/>
            <polyline points="21 15 16 10 5 21"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_rebuild_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Rebuild/refresh icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M17 10V7a5 5 0 00-10 0v3"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <line x1="12" y1="17" x2="12" y2="21"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="8" y1="21" x2="16" y2="21"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <path d="M8 14v-4a4 4 0 018 0v4"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


# - WORKSHOP APPLICATION ICONS

    @staticmethod
    def mel_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 7
        """MEL application icon"""
        svg_data = '''<svg viewBox="0 0 64 64">
            <defs>
                <linearGradient id="bgGradient" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#3a3a3a;stop-opacity:1" />
                    <stop offset="100%" style="stop-color:#2d2d2d;stop-opacity:1" />
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#bgGradient)"/>
            <text x="32" y="42" font-size="28" fill="#ffffff" text-anchor="middle" font-weight="bold" font-family="Arial, sans-serif">MEL</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    


    @staticmethod
    def water_workshop_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Water Workshop application icon — anchor"""
        svg_data = '''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="wGrad" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%"   style="stop-color:#0a4a8a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#063060;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#wGrad)"/>
            <!-- Water waves -->
            <path d="M4 50 Q12 46 20 50 Q28 54 36 50 Q44 46 52 50 Q58 53 62 50 L62 58 Q56 62 52 58 Q44 54 36 58 Q28 62 20 58 Q12 54 4 58 Z"
                  fill="#1e78dc" opacity="0.7"/>
            <!-- Anchor ring -->
            <circle cx="32" cy="16" r="5" fill="none" stroke="#e0e0e0" stroke-width="2.5"/>
            <!-- Anchor shaft -->
            <line x1="32" y1="20" x2="32" y2="48" stroke="#e0e0e0" stroke-width="2.5" stroke-linecap="round"/>
            <!-- Anchor crossbar -->
            <line x1="18" y1="26" x2="46" y2="26" stroke="#e0e0e0" stroke-width="2.5" stroke-linecap="round"/>
            <!-- Anchor flukes -->
            <path d="M32 48 Q20 44 18 52" fill="none" stroke="#e0e0e0" stroke-width="2.5" stroke-linecap="round"/>
            <path d="M32 48 Q44 44 46 52" fill="none" stroke="#e0e0e0" stroke-width="2.5" stroke-linecap="round"/>
            <!-- Anchor chain top -->
            <line x1="28" y1="12" x2="36" y2="12" stroke="#e0e0e0" stroke-width="2" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def capture_workshop_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Capture Workshop application icon - monitor with record dot"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="capGrad" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#4a2a7a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#2a1648;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#capGrad)"/>
            <rect x="9" y="13" width="46" height="30" rx="3" fill="#120c1b" stroke="#e0e0e0" stroke-width="2.5"/>
            <line x1="32" y1="43" x2="32" y2="51" stroke="#e0e0e0" stroke-width="2.5"/>
            <line x1="22" y1="52" x2="42" y2="52" stroke="#e0e0e0" stroke-width="2.5" stroke-linecap="round"/>
            <path d="M15 19 h6 M15 19 v6 M49 37 h-6 M49 37 v-6" stroke="#a279ff" stroke-width="2" stroke-linecap="round"/>
            <circle cx="32" cy="28" r="6" fill="#ff4d4d"/>
        </svg>''', size, color)

    @staticmethod
    def desktop_capture_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Whole screen capture - monitor with corner marks"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="3" width="20" height="14" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <line x1="12" y1="17" x2="12" y2="20.5" stroke="currentColor" stroke-width="1.8"/>
            <line x1="7.5" y1="21" x2="16.5" y2="21" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <path d="M5 8V6h2M19 8V6h-2M5 12v2h2M19 12v2h-2" fill="none" stroke="currentColor" stroke-width="1.4"/>
        </svg>''', size, color)

    @staticmethod
    def window_capture_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Single window capture - window frame with title bar"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="3" y="4" width="18" height="16" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <line x1="3" y1="8.5" x2="21" y2="8.5" stroke="currentColor" stroke-width="1.8"/>
            <circle cx="6" cy="6.3" r="0.9" fill="currentColor"/>
            <circle cx="8.8" cy="6.3" r="0.9" fill="currentColor"/>
            <rect x="7" y="11.5" width="10" height="5.5" fill="none" stroke="currentColor" stroke-width="1.2" stroke-dasharray="1.6 1.2"/>
        </svg>''', size, color)

    @staticmethod
    def video_device_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """HDMI / USB capture device - video camera"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="6.5" width="13.5" height="11" rx="1.8" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <path d="M15.5 10.5 L21.5 7 V17 L15.5 13.5 Z" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round"/>
            <circle cx="6" cy="10" r="1.2" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def sound_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Audio / sound indicator - speaker with waves"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M11 5 L6 9 H2 V15 H6 L11 19 Z" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round"/>
            <path d="M15.5 8.5 C16.5 10 16.5 14 15.5 15.5" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <path d="M18.5 5.5 C20.5 8 20.5 16 18.5 18.5" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def delay_timer_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Capture delay - stopwatch"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="13.5" r="7.5" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <line x1="12" y1="13.5" x2="12" y2="9" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <line x1="12" y1="13.5" x2="15" y2="15" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <line x1="9.5" y1="3" x2="14.5" y2="3" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
            <line x1="12" y1="3" x2="12" y2="6" stroke="currentColor" stroke-width="1.8"/>
        </svg>''', size, color)

    @staticmethod
    def bug_report_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Bug report - beetle"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <ellipse cx="12" cy="14" rx="5" ry="6.5" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <circle cx="12" cy="6.5" r="2.6" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <line x1="12" y1="9" x2="12" y2="20" stroke="currentColor" stroke-width="1.4"/>
            <path d="M7 11 L3.5 9 M7 14.5 H3 M7.5 18 L4 20.5 M17 11 L20.5 9 M17 14.5 H21 M16.5 18 L20 20.5"
                  stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <path d="M10.3 4.3 L9 2.5 M13.7 4.3 L15 2.5" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def asset_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Asset Checker application icon - checklist"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="assetappicG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#4a3a6a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#2a2040;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#assetappicG)"/>
            <rect x="18" y="8" width="28" height="34" rx="3" fill="none" stroke="#ffffff" stroke-width="2.5"/>
            <path d="M23 18 l3 3 l5 -6 M23 29 l3 3 l5 -6" fill="none" stroke="#7ee07e" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="34" y1="19" x2="41" y2="19" stroke="#ffffff" stroke-width="2"/>
            <line x1="34" y1="30" x2="41" y2="30" stroke="#ffffff" stroke-width="2"/>
            <text x="32" y="57" font-size="14" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">CHK</text>
        </svg>''', size, color)

    @staticmethod
    def breakable_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Breakable Objects application icon - cracked crate"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="breakableaG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#6a4a2a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#3e2a16;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#breakableaG)"/>
            <rect x="15" y="9" width="34" height="32" rx="2" fill="#8a6a40" stroke="#ffffff" stroke-width="2.5"/>
            <path d="M33 9 L28 20 L36 25 L30 41" fill="none" stroke="#ffffff" stroke-width="2.5" stroke-linejoin="round"/>
            <path d="M15 22 L24 24 M49 30 L40 27" stroke="#ffffff" stroke-width="1.8"/>
            <text x="32" y="57" font-size="14" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">OBJ</text>
        </svg>''', size, color)

    @staticmethod
    def handling_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Handling Editor application icon - steering wheel"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="handlingapG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#1a6a6a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#0e4444;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#handlingapG)"/>
            <circle cx="32" cy="25" r="15" fill="none" stroke="#ffffff" stroke-width="3"/>
            <circle cx="32" cy="25" r="4" fill="#ffffff"/>
            <path d="M18 23 Q32 18 46 23 M32 29 L32 40" stroke="#ffffff" stroke-width="3" fill="none"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">HAND</text>
        </svg>''', size, color)

    @staticmethod
    def hex_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Hex Workshop application icon - hex bytes"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="hexappiconG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#3a4a5a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#222c36;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#hexappiconG)"/>
            <text x="32" y="28" font-size="17" fill="#7ec8ff" text-anchor="middle"
                font-weight="bold" font-family="Courier New, monospace">0x1F</text>
            <line x1="12" y1="35" x2="52" y2="35" stroke="#ffffff" stroke-width="1.5" opacity="0.6"/>
            <text x="32" y="57" font-size="14" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">HEX</text>
        </svg>''', size, color)

    @staticmethod
    def map_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Map Workshop application icon - folded map with marker"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="mapappiconG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#2a6a3a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#174a24;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#mapappiconG)"/>
            <path d="M12 14 L24 9 L40 14 L52 9 V37 L40 42 L24 37 L12 42 Z" fill="#3e8a50" stroke="#ffffff" stroke-width="2.5" stroke-linejoin="round"/>
            <line x1="24" y1="9" x2="24" y2="37" stroke="#ffffff" stroke-width="1.6"/>
            <line x1="40" y1="14" x2="40" y2="42" stroke="#ffffff" stroke-width="1.6"/>
            <circle cx="32" cy="22" r="4" fill="#ff5050" stroke="#ffffff" stroke-width="1.5"/>
            <text x="32" y="57" font-size="14" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">MAP</text>
        </svg>''', size, color)

    @staticmethod
    def path_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Path Workshop application icon - linked path nodes"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="pathappicoG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#6a6a1a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#40400e;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#pathappicoG)"/>
            <path d="M14 36 L24 18 L38 30 L50 12" fill="none" stroke="#ffffff" stroke-width="2.5" stroke-dasharray="4 2"/>
            <circle cx="14" cy="36" r="4" fill="#ffd040"/>
            <circle cx="24" cy="18" r="4" fill="#ffd040"/>
            <circle cx="38" cy="30" r="4" fill="#ffd040"/>
            <circle cx="50" cy="12" r="4" fill="#ffd040"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">PATH</text>
        </svg>''', size, color)

    @staticmethod
    def scm_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """SCM Workshop application icon - script braces"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="scmappiconG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#3a3a8a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#22225a;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#scmappiconG)"/>
            <text x="32" y="36" font-size="30" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Courier New, monospace">{ }</text>
            <text x="32" y="57" font-size="14" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">SCM</text>
        </svg>''', size, color)

    @staticmethod
    def timecyc_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Timecyc Workshop application icon - sun over horizon"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="timecycappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#8a4a1a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#5a2a10;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#timecycappG)"/>
            <circle cx="32" cy="30" r="9" fill="#ffc040"/>
            <path d="M32 11 V16 M18 17 L21.5 20.5 M46 17 L42.5 20.5 M12 30 H17 M47 30 H52" stroke="#ffffff" stroke-width="2.5" stroke-linecap="round"/>
            <rect x="8" y="34" width="48" height="8" fill="#5a2a10"/>
            <line x1="10" y1="34" x2="54" y2="34" stroke="#ffffff" stroke-width="2.5"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">TCYC</text>
        </svg>''', size, color)

    @staticmethod
    def vehicle_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Vehicle Workshop application icon - car"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="vehicleappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#7a2a2a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#4a1616;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#vehicleappG)"/>
            <path d="M10 32 L14 22 Q16 17 21 17 H43 Q48 17 50 22 L54 32 V38 H10 Z" fill="#b04040" stroke="#ffffff" stroke-width="2.5" stroke-linejoin="round"/>
            <path d="M18 23 L21 19 H43 L46 23 Z" fill="#9ad0ff" opacity="0.8"/>
            <circle cx="20" cy="38" r="5" fill="#202020" stroke="#ffffff" stroke-width="2"/>
            <circle cx="44" cy="38" r="5" fill="#202020" stroke="#ffffff" stroke-width="2"/>
            <text x="32" y="57" font-size="14" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">VEH</text>
        </svg>''', size, color)

    @staticmethod
    def ped_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Ped Workshop application icon - posed figure with joints"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="pedappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#2a6a4a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#16402c;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#pedappG)"/>
            <circle cx="32" cy="10" r="5" fill="#f0c090" stroke="#ffffff" stroke-width="2"/>
            <path d="M32 15 L32 30 M32 19 L22 26 L18 33 M32 19 L42 24 L48 20 M32 30 L25 38 L24 45 M32 30 L39 37 L44 43"
                fill="none" stroke="#ffc84a" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>
            <g fill="#4ac8ff" stroke="#ffffff" stroke-width="1">
                <circle cx="32" cy="19" r="2.2"/><circle cx="22" cy="26" r="2.2"/><circle cx="42" cy="24" r="2.2"/>
                <circle cx="32" cy="30" r="2.2"/><circle cx="25" cy="38" r="2.2"/><circle cx="39" cy="37" r="2.2"/>
            </g>
            <text x="32" y="58" font-size="13" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">PED</text>
        </svg>''', size, color)

    @staticmethod
    def terrain_image_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Terrain from image / radar - picture over a ground grid"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="3" y="3" width="13" height="10" rx="1" stroke="currentColor" stroke-width="1.6" fill="none"/>
            <path d="M4.5 11.5 L8 7.5 L10.5 10 L12.5 8 L15 11.5" stroke="currentColor" stroke-width="1.4" fill="none"/>
            <circle cx="12.5" cy="5.8" r="1.1" fill="currentColor"/>
            <path d="M3 20 L8 15.5 L21 15.5 L16 20 Z" stroke="currentColor" stroke-width="1.4" fill="currentColor" fill-opacity="0.2"/>
            <path d="M11.5 15.5 L7.5 20 M16 15.5 L12 20" stroke="currentColor" stroke-width="1"/>
            <path d="M18 6 L21 9 L18 12" stroke="currentColor" stroke-width="1.6" fill="none"/>
        </svg>''', size, color)

    @staticmethod
    def gizmo_axes_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Show / hide the axis gizmo - three arrows from one corner"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M6 18 L20 18 M6 18 L6 4 M6 18 L15 9" stroke="currentColor" stroke-width="1.8" fill="none" stroke-linecap="round"/>
            <path d="M17 15.5 L20 18 L17 20.5 M3.5 7 L6 4 L8.5 7 M12 8.5 L15 9 L14.5 12" stroke="currentColor" stroke-width="1.5" fill="none" stroke-linejoin="round"/>
            <circle cx="6" cy="18" r="1.8" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def guide_layer_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Show / hide the guide picture layer - eye over a sheet"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M3 17 L9 13 L21 13 L15 17 Z" stroke="currentColor" stroke-width="1.4" fill="currentColor" fill-opacity="0.25"/>
            <path d="M3 21 L9 17 L21 17 L15 21 Z" stroke="currentColor" stroke-width="1.2" fill="none" opacity="0.6"/>
            <path d="M4 7 Q12 0 20 7 Q12 14 4 7 Z" stroke="currentColor" stroke-width="1.6" fill="none"/>
            <circle cx="12" cy="7" r="2.3" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def model_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Model Workshop application icon - mesh cube"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="mdlappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#2a5fd0;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#16327a;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#mdlappG)"/>
            <path d="M32 7 L50 17 V35 L32 45 L14 35 V17 Z" fill="#16327a" stroke="#ffffff" stroke-width="2.5" stroke-linejoin="round"/>
            <path d="M14 17 L32 27 L50 17 M32 27 V45" fill="none" stroke="#ffffff" stroke-width="2.5" stroke-linejoin="round"/>
            <path d="M32 7 L32 27" stroke="#8ab4ff" stroke-width="2" opacity="0.7"/>
            <circle cx="32" cy="27" r="2.6" fill="#ffc84a"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">MDL</text>
        </svg>''', size, color)

    @staticmethod
    def dp5_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """DP5 Paint application icon - palette"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dp5appG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#d08a10;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#7a4a06;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#dp5appG)"/>
            <path d="M32 8 C17 8 8 17 8 28 C8 38 16 42 22 40 C27 38 26 44 31 45 C42 47 56 40 56 27 C56 15 46 8 32 8 Z" fill="#f3e2b8" stroke="#ffffff" stroke-width="2"/>
            <circle cx="22" cy="21" r="4" fill="#e03a3a"/><circle cx="33" cy="16" r="4" fill="#3ac0e0"/>
            <circle cx="44" cy="22" r="4" fill="#4ac850"/><circle cx="46" cy="33" r="3.6" fill="#8a4ae0"/>
            <ellipse cx="25" cy="33" rx="4.4" ry="3.6" fill="#7a4a06"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">DP5</text>
        </svg>''', size, color)

    @staticmethod
    def radar_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Radar Workshop application icon - radar sweep"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="rdrappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#0f6a5a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#07403a;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#rdrappG)"/>
            <circle cx="32" cy="27" r="19" fill="#07403a" stroke="#ffffff" stroke-width="2.5"/>
            <circle cx="32" cy="27" r="11" fill="none" stroke="#9ff0d8" stroke-width="1.6" opacity="0.7"/>
            <path d="M32 8 V46 M13 27 H51" stroke="#9ff0d8" stroke-width="1.2" opacity="0.5"/>
            <path d="M32 27 L45 14" stroke="#ffc84a" stroke-width="3" stroke-linecap="round"/>
            <circle cx="40" cy="35" r="2.8" fill="#ff5a4a"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">RDR</text>
        </svg>''', size, color)

    @staticmethod
    def data_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Data Workshop application icon - hexagon with code brackets"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="datappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#4a5a88;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#262e50;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#datappG)"/>
            <path d="M32 7 L50 17 V37 L32 47 L14 37 V17 Z" fill="none" stroke="#ffffff" stroke-width="2.8" stroke-linejoin="round"/>
            <path d="M26 20 L19 27 L26 34 M38 20 L45 27 L38 34" fill="none" stroke="#7ad8ff" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>
            <circle cx="32" cy="27" r="2.6" fill="#ffc84a"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">DATA</text>
        </svg>''', size, color)

    @staticmethod
    def cutscene_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Cutscene Workshop application icon - clapperboard"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="cutappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#6a3ab0;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#3a1f70;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#cutappG)"/>
            <rect x="9" y="21" width="46" height="26" rx="3" fill="#3a1f70" stroke="#ffffff" stroke-width="2.5"/>
            <path d="M9 21 L14 8 L55 14 L55 21 Z" fill="#ffffff" stroke="#ffffff" stroke-width="2" stroke-linejoin="round"/>
            <path d="M20 21 L25 10 M33 21 L38 11 M46 21 L50 12" stroke="#3a1f70" stroke-width="4"/>
            <path d="M27 28 L40 34 L27 40 Z" fill="#ffc84a"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">CUT</text>
        </svg>''', size, color)

    @staticmethod
    def weapon_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Weapon Workshop application icon - pistol"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="wpnappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#5a6470;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#2c333c;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#wpnappG)"/>
            <path d="M7 20 H44 V25 H34 V32 L29 40 H22 L25 32 H20 V27 H7 Z" fill="#e8edf2" stroke="#ffffff" stroke-width="1.5" stroke-linejoin="round"/>
            <rect x="44" y="20" width="12" height="5" fill="#ffc84a"/>
            <circle cx="30" cy="29" r="1.8" fill="#2c333c"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">WPN</text>
        </svg>''', size, color)

    @staticmethod
    def viewer_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Model Viewer application icon - eye over mesh"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="viewappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#1a8aa8;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#0c4a62;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#viewappG)"/>
            <path d="M5 28 Q32 6 59 28 Q32 50 5 28 Z" fill="#0c4a62" stroke="#ffffff" stroke-width="2.5" stroke-linejoin="round"/>
            <path d="M32 14 L44 34 H20 Z" fill="none" stroke="#7ad8ff" stroke-width="2" stroke-linejoin="round"/>
            <circle cx="32" cy="28" r="5.5" fill="#ffc84a" stroke="#ffffff" stroke-width="1.5"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">VIEW</text>
        </svg>''', size, color)

    @staticmethod
    def browser_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """IMG Browser application icon - folder with magnifier"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="brwappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#7a7a20;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#46460f;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#brwappG)"/>
            <path d="M7 14 H25 L29 20 H57 V46 H7 Z" fill="#46460f" stroke="#ffffff" stroke-width="2.5" stroke-linejoin="round"/>
            <circle cx="28" cy="31" r="7" fill="none" stroke="#ffc84a" stroke-width="3"/>
            <path d="M33 36 L42 44" stroke="#ffc84a" stroke-width="3.5" stroke-linecap="round"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">IMG</text>
        </svg>''', size, color)

    @staticmethod
    def ai_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """AI Workshop application icon - chat bubble with spark"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="aiappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#b0307a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#6a1848;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#aiappG)"/>
            <path d="M10 10 H54 Q58 10 58 14 V34 Q58 38 54 38 H28 L18 47 V38 H10 Q6 38 6 34 V14 Q6 10 10 10 Z" fill="#6a1848" stroke="#ffffff" stroke-width="2.5" stroke-linejoin="round"/>
            <path d="M32 15 L34.5 22 L42 24.5 L34.5 27 L32 34 L29.5 27 L22 24.5 L29.5 22 Z" fill="#ffc84a"/>
            <circle cx="46" cy="18" r="2" fill="#ffffff"/><circle cx="18" cy="30" r="1.6" fill="#ffffff"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">AI</text>
        </svg>''', size, color)

    @staticmethod
    def ifp_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """IFP animation editor application icon - running figure"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="ifpappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#d0601a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#7a3208;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#ifpappG)"/>
            <circle cx="31" cy="12" r="4.5" fill="#f0c090" stroke="#ffffff" stroke-width="2"/>
            <path d="M30 17 L28 30 M29 21 L20 25 M29 21 L38 18 M28 30 L21 40 M28 30 L36 38 L41 45" fill="none" stroke="#ffffff" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M7 22 H14 M5 30 H13 M8 38 H15" stroke="#ffc84a" stroke-width="2.5" stroke-linecap="round"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">IFP</text>
        </svg>''', size, color)

    @staticmethod
    def dat_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """DAT file editor application icon - text sheet"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="datappG2" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#3a4ab8;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#1c2468;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#datappG2)"/>
            <path d="M17 7 H38 L48 17 V46 H17 Z" fill="none" stroke="#ffffff" stroke-width="2.6" stroke-linejoin="round"/>
            <path d="M38 7 V17 H48" fill="none" stroke="#ffffff" stroke-width="2.6" stroke-linejoin="round"/>
            <path d="M23 26 H42 M23 32 H42 M23 38 H34" stroke="#7ad8ff" stroke-width="2.6" stroke-linecap="round"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">DAT</text>
        </svg>''', size, color)

    @staticmethod
    def ide_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """IDE editor application icon - code window"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="ideappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#3a6a88;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#1c3a50;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#ideappG)"/>
            <rect x="8" y="9" width="48" height="36" rx="3" fill="none" stroke="#ffffff" stroke-width="2.6"/>
            <path d="M8 18 H56" stroke="#ffffff" stroke-width="2.6"/>
            <path d="M14 26 H30 M14 32 H38 M14 38 H26" stroke="#7ad8ff" stroke-width="2.6" stroke-linecap="round"/>
            <rect x="40" y="35" width="5" height="7" fill="#ffc84a"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">IDE</text>
        </svg>''', size, color)

    @staticmethod
    def tree_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Directory tree application icon - folder hierarchy"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="treeappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#3a8a2a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#1c4a12;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#treeappG)"/>
            <rect x="24" y="8" width="16" height="9" rx="2" fill="none" stroke="#ffffff" stroke-width="2.4"/>
            <path d="M32 17 V27 M16 27 H48 M16 27 V32 M32 27 V32 M48 27 V32" fill="none" stroke="#ffffff" stroke-width="2.4" stroke-linejoin="round"/>
            <rect x="8" y="32" width="16" height="9" rx="2" fill="#ffc84a" stroke="#ffffff" stroke-width="2"/>
            <rect x="24" y="32" width="16" height="9" rx="2" fill="none" stroke="#ffffff" stroke-width="2.4"/>
            <rect x="40" y="32" width="16" height="9" rx="2" fill="none" stroke="#ffffff" stroke-width="2.4"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">TREE</text>
        </svg>''', size, color)

    @staticmethod
    def tc_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Total Commander style icon - two file panes and [TC]"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="tcappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#2a5aa8;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#12306a;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#tcappG)"/>
            <rect x="6" y="7" width="23" height="30" rx="2" fill="none" stroke="#ffffff" stroke-width="2.4"/>
            <rect x="35" y="7" width="23" height="30" rx="2" fill="none" stroke="#ffffff" stroke-width="2.4"/>
            <path d="M10 14 H25 M10 20 H25 M10 26 H25 M39 14 H54 M39 20 H54 M39 26 H54" stroke="#ffffff" stroke-width="2" stroke-linecap="round"/>
            <rect x="9" y="17.5" width="17" height="5" fill="#ffc84a"/>
            <path d="M10 20 H25" stroke="#12306a" stroke-width="2" stroke-linecap="round"/>
            <text x="32" y="57" font-size="15" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">[TC]</text>
        </svg>''', size, color)

    @staticmethod
    def cull_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Cull zones application icon - dashed zone box"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="cullappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#8a3a8a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#4a1a4a;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#cullappG)"/>
            <rect x="9" y="11" width="46" height="32" rx="2" fill="none" stroke="#ffffff" stroke-width="2.6" stroke-dasharray="5 3"/>
            <rect x="20" y="20" width="24" height="14" fill="#ffc84a" fill-opacity="0.6" stroke="#ffffff" stroke-width="2"/>
            <path d="M32 8 V14 M32 40 V46" stroke="#ffffff" stroke-width="2.4" stroke-linecap="round"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">CULL</text>
        </svg>''', size, color)

    @staticmethod
    def carcols_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Carcols application icon - colour swatches"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="carcappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#444a58;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#22262e;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#carcappG)"/>
            <rect x="9" y="10" width="14" height="14" rx="2" fill="#e03a3a" stroke="#ffffff" stroke-width="1.6"/>
            <rect x="25" y="10" width="14" height="14" rx="2" fill="#3a8ae0" stroke="#ffffff" stroke-width="1.6"/>
            <rect x="41" y="10" width="14" height="14" rx="2" fill="#4ac850" stroke="#ffffff" stroke-width="1.6"/>
            <rect x="9" y="26" width="14" height="14" rx="2" fill="#ffc84a" stroke="#ffffff" stroke-width="1.6"/>
            <rect x="25" y="26" width="14" height="14" rx="2" fill="#e8edf2" stroke="#ffffff" stroke-width="1.6"/>
            <rect x="41" y="26" width="14" height="14" rx="2" fill="#8a4ae0" stroke="#ffffff" stroke-width="1.6"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">CARC</text>
        </svg>''', size, color)

    @staticmethod
    def weather_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Weather application icon - sun and cloud"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="wthrappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#3a8ad8;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#1a4a8a;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#wthrappG)"/>
            <circle cx="22" cy="19" r="7.5" fill="#ffc84a"/>
            <path d="M20 43 Q11 43 11 36 Q11 30 18 30 Q20 21 31 22 Q40 23 40 31 Q51 31 51 37 Q51 43 44 43 Z" fill="#ffffff"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">WTHR</text>
        </svg>''', size, color)

    @staticmethod
    def gxt_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """GXT font and text application icon - letters"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="gxtappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#b89a10;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#6a5806;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#gxtappG)"/>
            <text x="32" y="38" font-size="30" fill="#ffffff" text-anchor="middle" font-weight="bold" font-family="Arial, sans-serif">Aa</text>
            <path d="M12 44 H52" stroke="#ffffff" stroke-width="2.4" stroke-linecap="round"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">GXT</text>
        </svg>''', size, color)

    @staticmethod
    def menu_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Menu editor application icon - list of items"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="menuappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#d05a4a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#782a20;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#menuappG)"/>
            <rect x="10" y="9" width="44" height="9" rx="2" fill="#ffc84a"/>
            <rect x="10" y="22" width="44" height="9" rx="2" fill="none" stroke="#ffffff" stroke-width="2.2"/>
            <rect x="10" y="35" width="44" height="9" rx="2" fill="none" stroke="#ffffff" stroke-width="2.2"/>
            <path d="M16 13.5 H38 M16 26.5 H34 M16 39.5 H40" stroke="#782a20" stroke-width="2" stroke-linecap="round"/>
            <text x="32" y="57" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">MENU</text>
        </svg>''', size, color)

    @staticmethod
    def compact_list_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
        """Compact list view - five tight lines"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <line x1="3" y1="4"  x2="21" y2="4"  stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <line x1="3" y1="8"  x2="17" y2="8"  stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <line x1="3" y1="12" x2="21" y2="12" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <line x1="3" y1="16" x2="15" y2="16" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <line x1="3" y1="20" x2="19" y2="20" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        </svg>''', size, color)

    _EXT_COLOURS = {
        'model':   ('#3a6ab8', ('dff', 'wdr', 'mdl', 'obj', 'nif', 'ide')),
        'texture': ('#2f9a5a', ('txd', 'png', 'jpg', 'jpeg', 'bmp', 'tga', 'dds', 'gif', 'xtx', 'wtd')),
        'collide': ('#d0701a', ('col', 'cst', 'zon')),
        'archive': ('#8a3a8a', ('img', 'dir', 'rpf', 'zip', '7z', 'rar', 'gz')),
        'data':    ('#c0a020', ('dat', 'ipl', 'cfg', 'ini', 'xml', 'json', 'txt', 'cut', 'ide', 'gxt')),
        'audio':   ('#b03a6a', ('wav', 'mp3', 'ogg', 'adf', 'vb', 'at3', 'sfx', 'raw', 'flac')),
        'code':    ('#4a8a9a', ('scm', 'py', 'cs', 'lua', 'sh', 'bat', 'exe', 'dll', 'asi', 'cleo')),
        'anim':    ('#5a8a2a', ('ifp', 'anim', 'ped')),
    }

    @staticmethod
    def ext_file_icon(ext: str, size: int = 48, color: str = None) -> QIcon: #vers 1
        """File page icon with the extension letters, coloured by file kind."""
        e = (ext or '').lstrip('.').lower()
        shown = (e or 'file').upper()[:4]
        base = '#6a7482'
        for col, exts in SVGIconFactory._EXT_COLOURS.values():
            if e in exts:
                base = col
                break
        fs = 15 if len(shown) <= 3 else 12
        svg = f'''<svg viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
            <path d="M10 3 H29 L39 13 V43 a2 2 0 0 1 -2 2 H10 a2 2 0 0 1 -2 -2 V5 a2 2 0 0 1 2 -2 Z"
                  fill="{base}" stroke="#ffffff" stroke-width="1.6" stroke-linejoin="round"/>
            <path d="M29 3 V13 H39" fill="#ffffff" fill-opacity="0.35" stroke="#ffffff" stroke-width="1.6" stroke-linejoin="round"/>
            <text x="23.5" y="33" font-size="{fs}" fill="#ffffff" text-anchor="middle" font-weight="bold"
                  font-family="Arial, sans-serif">{shown}</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg, size, color)

    @staticmethod
    def disc_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Disc Workshop application icon - CD with a file sheet"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="#2a2a34"/>
            <circle cx="28" cy="30" r="20" fill="#b8c0d0" stroke="#ffffff" stroke-width="1.5"/>
            <circle cx="28" cy="30" r="13" fill="none" stroke="#8ea0c0" stroke-width="3"/>
            <circle cx="28" cy="30" r="5" fill="#2a2a34" stroke="#ffffff" stroke-width="1"/>
            <rect x="40" y="30" width="18" height="22" rx="2" fill="#f0f0f0" stroke="#2a2a34" stroke-width="1"/>
            <path d="M43 36 H55 M43 41 H55 M43 46 H51" stroke="#5a7a9a" stroke-width="1.5"/>
            <text x="22" y="60" font-size="10" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">DISC</text>
        </svg>''', size, color)

    @staticmethod
    def retro_gta_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Retro GTA Workshop application icon - top-down city blocks and car"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="#2a2a34"/>
            <rect x="6" y="6" width="20" height="18" fill="#8a6a4a" stroke="#ffffff" stroke-width="1"/>
            <rect x="38" y="6" width="20" height="18" fill="#5a7a9a" stroke="#ffffff" stroke-width="1"/>
            <rect x="6" y="30" width="52" height="12" fill="#404048"/>
            <path d="M8 36 L56 36" stroke="#ffd84a" stroke-width="1.2" stroke-dasharray="4 3"/>
            <rect x="30" y="6" width="4" height="24" fill="#404048"/>
            <rect x="40" y="32" width="10" height="7" rx="2" fill="#e04040"/>
            <text x="32" y="58" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">GTA2</text>
        </svg>''', size, color)

    @staticmethod
    def terrain_app_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """Terrain Workshop application icon - hills, road and grid"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="terrappG" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#3a6a2a;stop-opacity:1"/>
                    <stop offset="100%" style="stop-color:#1e3a16;stop-opacity:1"/>
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#terrappG)"/>
            <path d="M4 40 L18 20 L28 32 L40 14 L60 40 Z" fill="#8a7a5a" stroke="#ffffff" stroke-width="1.5" stroke-linejoin="round"/>
            <path d="M4 40 L60 40 L60 46 L4 46 Z" fill="#5aa040"/>
            <path d="M22 46 L30 40 L36 40 L32 46 Z" fill="#505050"/>
            <path d="M28 44 L31 41" stroke="#ffd84a" stroke-width="1.2"/>
            <path d="M40 14 L46 22 L34 22 Z" fill="#e8e0d0"/>
            <text x="32" y="58" font-size="12" fill="#ffffff" text-anchor="middle"
                font-weight="bold" font-family="Arial, sans-serif">TERR</text>
        </svg>''', size, color)

    @staticmethod
    def col_workshop_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """COL Workshop application icon"""
        svg_data = '''<svg viewBox="0 0 64 64">
            <defs>
                <linearGradient id="colGradient" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#2a4a7a;stop-opacity:1" />
                    <stop offset="100%" style="stop-color:#1a3a5a;stop-opacity:1" />
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#colGradient)"/>
            <path d="M32 12 L50 20 L46 36 L28 36 L14 20 Z"
                fill="#4a7ab0" opacity="0.8"/>
            <path d="M14 20 L32 12 L50 20 L46 36 L28 36 Z"
                stroke="#ffffff" stroke-width="2.5" fill="none"/>
            <line x1="32" y1="12" x2="28" y2="36"
                stroke="#ffffff" stroke-width="1.5" opacity="0.6"/>
            <line x1="32" y1="12" x2="46" y2="36"
                stroke="#ffffff" stroke-width="1.5" opacity="0.6"/>
            <text x="32" y="56" font-size="14" fill="#ffffff" text-anchor="middle" 
                font-weight="bold" font-family="Arial, sans-serif">COL</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)
    

    @staticmethod
    def txd_workshop_icon(size: int = 64, color: str = None) -> QIcon: #vers 1
        """TXD Workshop application icon"""
        svg_data = '''<svg viewBox="0 0 64 64">
            <defs>
                <linearGradient id="txdGradient" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#7a2a4a;stop-opacity:1" />
                    <stop offset="100%" style="stop-color:#5a1a3a;stop-opacity:1" />
                </linearGradient>
            </defs>
            <rect x="0" y="0" width="64" height="64" rx="12" ry="12" fill="url(#txdGradient)"/>
            <rect x="10" y="10" width="44" height="34" rx="2"
                stroke="#ffffff" stroke-width="2.5" fill="none"/>
            <rect x="14" y="14" width="8" height="8" fill="#b04a7a"/>
            <rect x="22" y="22" width="8" height="8" fill="#b04a7a"/>
            <rect x="30" y="14" width="8" height="8" fill="#b04a7a"/>
            <rect x="38" y="22" width="8" height="8" fill="#b04a7a"/>
            <rect x="46" y="14" width="4" height="8" fill="#b04a7a"/>
            <rect x="14" y="30" width="8" height="8" fill="#b04a7a"/>
            <rect x="22" y="38" width="8" height="4" fill="#b04a7a"/>
            <rect x="30" y="30" width="8" height="8" fill="#b04a7a"/>
            <rect x="38" y="38" width="8" height="4" fill="#b04a7a"/>
            <rect x="46" y="30" width="4" height="8" fill="#b04a7a"/>
            <circle cx="20" cy="20" r="2.5" fill="#ffffff"/>
            <polyline points="50 40 42 28 34 36"
                stroke="#ffffff" stroke-width="2.5" fill="none" 
                stroke-linecap="round" stroke-linejoin="round"/>
            <text x="32" y="56" font-size="14" fill="#ffffff" text-anchor="middle" 
                font-weight="bold" font-family="Arial, sans-serif">TXD</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def menu_m_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Menu icon with letter M"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <text x="12" y="17"
                font-size="14"
                fill="currentColor"
                text-anchor="middle"
                font-weight="bold"
                font-family="Arial">M</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def hamburger_menu_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Standard 3-line hamburger menu icon - menu_m_icon above is a
        circled 'M' branding mark, not a generic menu icon."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M4 6h16M4 12h16M4 18h16" stroke="currentColor"
                stroke-width="2.2" fill="none" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def app_icon_cube(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Application icon - 3D cube with I, M, G letters on visible faces"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <!-- Cube structure -->
            <path d="M21 16V8a2 2 0 00-1-1.73l-7-4a2 2 0 00-2 0l-7 4A2 2 0 003 8v8a2 2 0 001 1.73l7 4a2 2 0 002 0l7-4A2 2 0 0021 16z"
                stroke="currentColor" stroke-width="1.5"
                fill="none"
                stroke-linecap="round"
                stroke-linejoin="round"/>

            <!-- Top edge -->
            <polyline points="3.27 6.96 12 12.01 20.73 6.96"
                stroke="currentColor" stroke-width="1.5"
                fill="none"
                stroke-linecap="round"
                stroke-linejoin="round"/>

            <!-- Center vertical line -->
            <line x1="12" y1="22.08" x2="12" y2="12"
                stroke="currentColor" stroke-width="1.5"
                stroke-linecap="round"/>

            <!-- Letter I on top face -->
            <text x="12" y="8"
                font-size="5"
                fill="currentColor"
                text-anchor="middle"
                font-weight="bold"
                font-family="Arial">I</text>

            <!-- Letter M on left face -->
            <text x="7" y="14"
                font-size="5"
                fill="currentColor"
                text-anchor="middle"
                font-weight="bold"
                font-family="Arial">M</text>

            <!-- Letter G on right face -->
            <text x="17" y="14"
                font-size="5"
                fill="currentColor"
                text-anchor="middle"
                font-weight="bold"
                font-family="Arial">G</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_app_icon(size: int = 32, color: str = None) -> QIcon: #vers 2
        """Get application icon - IMG cube with letters"""
        return SVGIconFactory.app_icon_cube(size, color)

    @staticmethod
    def get_app_icon(size: int = 64) -> QIcon: #vers 1
        """IMG Factory application icon - Archive/Package themed"""
        svg_data = f'''<svg width="{size}" height="{size}" viewBox="0 0 64 64">
            <defs>
                <linearGradient id="grad" x1="0%" y1="0%" x2="100%" y2="100%">
                    <stop offset="0%" style="stop-color:#4A90E2;stop-opacity:1" />
                    <stop offset="100%" style="stop-color:color;stop-opacity:1" />
                </linearGradient>
            </defs>
            <rect width="64" height="64" rx="8" fill="url(#grad)"/>
            <!-- Archive box -->
            <path d="M 32 12 L 52 22 L 52 42 L 32 52 L 12 42 L 12 22 Z" fill="_cached_color" opacity="0.9"/>
            <path d="M 32 12 L 52 22 L 32 32 L 12 22 Z" fill="#ffffff" opacity="0.7"/>
            <path d="M 12 22 L 12 42 L 32 52 L 32 32 Z" fill="#ffffff" opacity="0.5"/>
            <!-- IMG text -->
            <text x="32" y="40" font-family="Arial" font-size="12" font-weight="bold" fill="#357ABD" text-anchor="middle">IMG</text>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, None)

#Add ons for File Editor

    @staticmethod
    def get_back_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Back/left arrow navigation icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M19 12H5M12 19l-7-7 7-7"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_forward_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Forward/right arrow navigation icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M5 12h14M12 5l7 7-7 7"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_up_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Up/parent directory icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 19V5M5 12l7-7 7 7"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_home_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Home directory icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 9l9-7 9 7v11a2 2 0 01-2 2H5a2 2 0 01-2-2V9z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M9 22V12h6v10"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_copy_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Copy/clipboard icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="9" y="9" width="13" height="13" rx="2" ry="2"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M5 15H4a2 2 0 01-2-2V4a2 2 0 012-2h9a2 2 0 012 2v1"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_paste_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Paste icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M16 4h2a2 2 0 012 2v14a2 2 0 01-2 2H6a2 2 0 01-2-2V6a2 2 0 012-2h2"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <rect x="8" y="2" width="8" height="4" rx="1" ry="1"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_cut_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Cut/scissors icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="6" cy="6" r="3"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <circle cx="6" cy="18" r="3"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <line x1="20" y1="4" x2="8.12" y2="15.88"
                stroke="currentColor" stroke-width="2.5"/>
            <line x1="14.47" y1="14.48" x2="20" y2="20"
                stroke="currentColor" stroke-width="2.5"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_rename_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Rename/edit text icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M12 20h9M16.5 3.5a2.121 2.121 0 013 3L7 19l-4 1 1-4L16.5 3.5z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_undo_icon(size: int = 24, color: str = None) -> QIcon:
        """Undo curved arrow icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M9 10 L9 6 L2 10 L9 14 L9 10 Z"
                fill="currentColor"/>
            <path d="M9 10 H16 C18.2 10 20 11.8 20 14 C20 16.2 18.2 18 16 18 H12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"
                stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_undone_icon(size: int = 24, color: str = None) -> QIcon:  #vers 1
        """Undo arrow icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 12a9 9 0 1 1 9 9c0-.5-.1-1-.2-1.5L15 16l-3-3-3 3 1.8 3.5c-.1.5-.2 1-.2 1.5a7 7 0 0 0 14 0H3z"
                fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_redo_icon(size: int = 24, color: str = None) -> QIcon:
        """Redo curved arrow icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M15 10 L15 6 L22 10 L15 14 L15 10 Z"
                fill="currentColor"/>
            <path d="M15 10 H8 C5.8 10 4 11.8 4 14 C4 16.2 5.8 18 8 18 H12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"
                stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_undobar_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Undo bar icon - curved arrow with arrowhead"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M9 10 L9 6 L2 10 L9 14 L9 10 Z"
                fill="currentColor"/>
            <path d="M9 10 H16 C18.2 10 20 11.8 20 14 C20 16.2 18.2 18 16 18 H12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"
                stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_redone_icon(size: int = 24, color: str = None) -> QIcon:  #vers 1
        """Redo arrow icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M21 12a9 9 0 1 1 -9 -9c0 .5 .1 1 .2 1.5L9 8l3 3 3-3-1.8-3.5C13.1 5 13 5.5 13 6a7 7 0 0 0 -14 0h18z"
                fill="currentColor"/>

        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_terminal_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Terminal/console icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="3" width="20" height="18" rx="2"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M7 8l4 4-4 4M13 16h4"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_tools_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Tools/wrench icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M14.7 6.3a1 1 0 000 1.4l1.6 1.6a1 1 0 001.4 0l3.77-3.77a6 6 0 01-7.94 7.94l-6.91 6.91a2.12 2.12 0 01-3-3l6.91-6.91a6 6 0 017.94-7.94l-3.76 3.76z"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_link_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Link/chain icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M10 13a5 5 0 007.54.54l3-3a5 5 0 00-7.07-7.07l-1.72 1.71"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
            <path d="M14 11a5 5 0 00-7.54-.54l-3 3a5 5 0 007.07 7.07l1.71-1.71"
                stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_calculator_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Calculator/compute icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="4" y="2" width="16" height="20" rx="2"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <line x1="8" y1="6" x2="16" y2="6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="16" y1="10" x2="16" y2="14"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="8" y1="10" x2="8" y2="10.01"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="12" y1="10" x2="12" y2="10.01"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="8" y1="14" x2="8" y2="14.01"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="12" y1="14" x2="12" y2="14.01"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="8" y1="18" x2="8" y2="18.01"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="12" y1="18" x2="12" y2="18.01"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="16" y1="18" x2="16" y2="18.01"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_tree_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Tree/hierarchy icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <line x1="8" y1="6" x2="21" y2="6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="8" y1="12" x2="21" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="8" y1="18" x2="21" y2="18"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="3" y1="6" x2="3.01" y2="6"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="3" y1="12" x2="3.01" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="3" y1="18" x2="3.01" y2="18"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_properties_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Properties/details icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="10"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <line x1="12" y1="16" x2="12" y2="12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="12" y1="8" x2="12.01" y2="8"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_new_folder_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """New folder icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M3 7v10a2 2 0 002 2h14a2 2 0 002-2V9a2 2 0 00-2-2h-7l-2-2H5a2 2 0 00-2 2z"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <line x1="12" y1="11" x2="12" y2="17"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="9" y1="14" x2="15" y2="14"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def get_new_file_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """New file icon"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <path d="M14 2H6a2 2 0 00-2 2v16a2 2 0 002 2h12a2 2 0 002-2V8l-6-6z"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <path d="M14 2v6h6"
                stroke="currentColor" stroke-width="2.5" fill="none"/>
            <line x1="12" y1="11" x2="12" y2="17"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <line x1="9" y1="14" x2="15" y2="14"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)


    @staticmethod
    def get_extract_icon(size: int = 24, color: str = None) -> QIcon: #vers 2
        """Extract icon - dotted border box with arrow pulling content out"""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="3" y="3" width="18" height="18" rx="2"
                stroke="currentColor" stroke-width="2" fill="none"
                stroke-dasharray="3 2"/>
            <line x1="12" y1="8" x2="12" y2="16"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
            <polyline points="8,12 12,16 16,12"
                stroke="currentColor" stroke-width="2.5" stroke-linecap="round"
                stroke-linejoin="round" fill="none"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

#Shortform

    #    Texture tool icons                                                     

    @staticmethod
    def knob_icon(size: int = 20, color: str = None) -> 'QIcon':
        """Rotary knob — Colour Adjustments."""
        c = color or '#cccccc'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<circle cx="10" cy="10" r="8" fill="none" stroke="{c}" stroke-width="1.5"/>'
            f'<circle cx="10" cy="10" r="4" fill="{c}" opacity="0.25"/>'
            f'<circle cx="10" cy="10" r="1.5" fill="{c}"/>'
            f'<line x1="10" y1="3.5" x2="10" y2="7" stroke="{c}" stroke-width="2" stroke-linecap="round"/>'
            f'</svg>', size, color)

    @staticmethod
    def seamless_icon(size: int = 20, color: str = None) -> 'QIcon':
        """4-square tiled wave — Seamless texture."""
        c = color or '#cccccc'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<rect x="1" y="1" width="8" height="8" fill="none" stroke="{c}" stroke-width="1.2" rx="1"/>'
            f'<rect x="11" y="1" width="8" height="8" fill="none" stroke="{c}" stroke-width="1.2" rx="1"/>'
            f'<rect x="1" y="11" width="8" height="8" fill="none" stroke="{c}" stroke-width="1.2" rx="1"/>'
            f'<rect x="11" y="11" width="8" height="8" fill="none" stroke="{c}" stroke-width="1.2" rx="1"/>'
            f'<path d="M2 10 Q5 6 10 10 Q15 14 18 10" fill="none" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>'
            f'</svg>', size, color)

    @staticmethod
    def snow_icon(size: int = 20, color: str = None) -> 'QIcon':
        """Snowflake - Snow effect. Fixed ice-blue colour instead of
        defaulting to the theme's monochrome icon colour, since a
        snowflake reads naturally as icy blue/white regardless of theme."""
        c = '#bce4f5'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<line x1="10" y1="1" x2="10" y2="19" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="1" y1="10" x2="19" y2="10" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="3.5" y1="3.5" x2="16.5" y2="16.5" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="16.5" y1="3.5" x2="3.5" y2="16.5" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<circle cx="10" cy="3.5" r="1.4" fill="{c}"/>'
            f'<circle cx="10" cy="16.5" r="1.4" fill="{c}"/>'
            f'<circle cx="3.5" cy="10" r="1.4" fill="{c}"/>'
            f'<circle cx="16.5" cy="10" r="1.4" fill="{c}"/>'
            f'<circle cx="10" cy="10" r="2" fill="{c}"/>'
            f'</svg>', size, color)

    @staticmethod
    def alpha_coverage_icon(size: int = 20, color: str = None) -> 'QIcon':
        """Shield + alpha — Alpha Coverage."""
        c = color or '#cccccc'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<path d="M10 2 L17 5 L17 11 Q17 16 10 19 Q3 16 3 11 L3 5 Z"'
            f' fill="none" stroke="{c}" stroke-width="1.5" stroke-linejoin="round"/>'
            f'<text x="10" y="14" text-anchor="middle" font-size="9"'
            f' font-family="serif" fill="{c}" font-style="italic">a</text>'
            f'</svg>', size, color)


    @staticmethod
    def vertex_select_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Vertex select mode — dot at centre with radiating points"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="3" fill="currentColor"/>
            <circle cx="4"  cy="4"  r="2" fill="currentColor" opacity="0.6"/>
            <circle cx="20" cy="4"  r="2" fill="currentColor" opacity="0.6"/>
            <circle cx="4"  cy="20" r="2" fill="currentColor" opacity="0.6"/>
            <circle cx="20" cy="20" r="2" fill="currentColor" opacity="0.6"/>
            <circle cx="12" cy="4"  r="1.5" fill="currentColor" opacity="0.4"/>
            <circle cx="12" cy="20" r="1.5" fill="currentColor" opacity="0.4"/>
            <circle cx="4"  cy="12" r="1.5" fill="currentColor" opacity="0.4"/>
            <circle cx="20" cy="12" r="1.5" fill="currentColor" opacity="0.4"/>
        </svg>''', size, color)

    @staticmethod
    def edge_select_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Edge select mode — highlighted edge on a triangle mesh"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,3 21,19 3,19"
                     stroke="currentColor" stroke-width="1.4" fill="none" opacity="0.5"/>
            <polygon points="12,3 21,19 16,19"
                     stroke="currentColor" stroke-width="1.2" fill="none" opacity="0.3"/>
            <line x1="12" y1="3" x2="21" y2="19"
                  stroke="currentColor" stroke-width="2.8" stroke-linecap="round"/>
            <circle cx="12" cy="3"  r="2" fill="currentColor"/>
            <circle cx="21" cy="19" r="2" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def create_shadow_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 2
        """Create shadow mesh - red S with a 3D drop shadow"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M16.5,6.5 C15,3.5 7.5,3.5 7.5,8 C7.5,12 16.5,11 16.5,15.5 C16.5,20.5 8.5,20.5 7,17.5" transform="translate(2.2,2)" fill="none" stroke="currentColor"
                  stroke-width="3.4" stroke-linecap="round" opacity="0.6"/>
            <path d="M16.5,6.5 C15,3.5 7.5,3.5 7.5,8 C7.5,12 16.5,11 16.5,15.5 C16.5,20.5 8.5,20.5 7,17.5" fill="none" stroke="#e03030" stroke-width="3.4" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def create_face_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Create face - three red vertices joined by a dotted line"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,4 20,19 4,19" fill="none" stroke="currentColor"
                     stroke-width="1.5" stroke-dasharray="2 2" stroke-linecap="round"/>
            <circle cx="12" cy="4" r="2.6" fill="#e03030"/>
            <circle cx="20" cy="19" r="2.6" fill="#e03030"/>
            <circle cx="4" cy="19" r="2.6" fill="#e03030"/>
        </svg>''', size, color)

    @staticmethod
    def remove_shadow_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 2
        """Remove shadow mesh - shadowed S under a null sign"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M16.5,6.5 C15,3.5 7.5,3.5 7.5,8 C7.5,12 16.5,11 16.5,15.5 C16.5,20.5 8.5,20.5 7,17.5" transform="translate(2.2,2)" fill="none" stroke="currentColor"
                  stroke-width="3.4" stroke-linecap="round" opacity="0.6"/>
            <path d="M16.5,6.5 C15,3.5 7.5,3.5 7.5,8 C7.5,12 16.5,11 16.5,15.5 C16.5,20.5 8.5,20.5 7,17.5" fill="none" stroke="#e03030" stroke-width="3.4" stroke-linecap="round"/>
            <circle cx="12" cy="12" r="10" fill="none" stroke="currentColor" stroke-width="2"/>
            <line x1="4.9" y1="19.1" x2="19.1" y2="4.9" stroke="currentColor" stroke-width="2"/>
        </svg>''', size, color)

    @staticmethod
    def delete_face_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 2
        """Delete face - two solid triangles, the third hollow"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="1,19 6.2,6.2 10.6,19" fill="currentColor" opacity="0.85"/>
            <polygon points="8,5 17,5 12.5,16.5" fill="currentColor" opacity="0.85"/>
            <line x1="17.8" y1="5" x2="12.9" y2="18.5" stroke="#e03030" stroke-width="1.2"/>
            <polygon points="13.5,19 18.2,7.5 23,19" fill="none" stroke="currentColor"
                     stroke-width="1.5" stroke-linejoin="round"/>
        </svg>''', size, color)

    @staticmethod
    def delete_surface_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Delete surface - eraser over a dotted green stroke"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="21" height="21" rx="1.5" fill="none" stroke="currentColor"
                  stroke-width="1.2" stroke-dasharray="2.2 1.8" opacity="0.8"/>
            <line x1="2" y1="19" x2="22" y2="19" stroke="#30b040" stroke-width="3" stroke-dasharray="2 1.6"/>
            <g transform="rotate(40 12 17)">
                <rect x="9" y="3" width="6" height="9" rx="1" fill="#e03030"/>
                <rect x="9" y="11.5" width="6" height="5.5" rx="1" fill="currentColor" opacity="0.9"/>
            </g>
        </svg>''', size, color)

    @staticmethod
    def delete_vertex_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Delete vertex - three vertices, top one hollow and crossed out"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,6.5 20,19 4,19" fill="none" stroke="currentColor"
                     stroke-width="1.5" stroke-dasharray="2 2" stroke-linecap="round"/>
            <circle cx="12" cy="6.5" r="3.2" fill="none" stroke="#e03030" stroke-width="1.5"/>
            <line x1="8" y1="2.5" x2="16" y2="10.5" stroke="#e03030" stroke-width="1.8" stroke-linecap="round"/>
            <line x1="16" y1="2.5" x2="8" y2="10.5" stroke="#e03030" stroke-width="1.8" stroke-linecap="round"/>
            <circle cx="20" cy="19" r="2.6" fill="#e03030"/>
            <circle cx="4" cy="19" r="2.6" fill="#e03030"/>
        </svg>''', size, color)

    @staticmethod
    def vertex_position_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Vertex position - three vertices, one with X/Y/Z move arrows"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="10,11 20,20 4,20" fill="none" stroke="currentColor"
                     stroke-width="1.5" stroke-dasharray="2 2" stroke-linecap="round"/>
            <line x1="10" y1="11" x2="10" y2="1.5" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
            <polygon points="10,1.5 11.2,3.8 8.8,3.8" fill="currentColor"/>
            <line x1="10" y1="11" x2="19.5" y2="11" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
            <polygon points="19.5,11 17.2,12.2 17.2,9.8" fill="currentColor"/>
            <line x1="10" y1="11" x2="3" y2="4" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
            <polygon points="3,4 5.5,4.7 3.7,6.5" fill="currentColor"/>
            <circle cx="10" cy="11" r="2.6" fill="#e03030"/>
            <circle cx="20" cy="20" r="2.6" fill="#e03030"/>
            <circle cx="4" cy="20" r="2.6" fill="#e03030"/>
        </svg>''', size, color)

    @staticmethod
    def split_faces_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 2
        """Split faces - four triangles, top one pulled apart"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <g transform="rotate(90 12 12)">
            <polygon points="12.0,2.4 15.8,9.5 8.2,9.5" fill="#e03030"/>
            <polygon points="7.5,13.4 11.3,20.5 3.7,20.5" fill="currentColor" opacity="0.85"/>
            <polygon points="16.5,13.4 20.3,20.5 12.7,20.5" fill="currentColor" opacity="0.85"/>
            <polygon points="8.2,13.0 15.8,13.0 12.0,20.1" fill="currentColor" opacity="0.6"/>
            </g>
        </svg>''', size, color)

    @staticmethod
    def faces_connected_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Faces connected - two triangles sharing an edge, arrow up"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="2,20 11,8 11,20" fill="currentColor" opacity="0.6"/>
            <polygon points="11,8 20,20 11,20" fill="#e03030" opacity="0.9"/>
            <line x1="11" y1="8" x2="11" y2="20" stroke="currentColor" stroke-width="1.6"/>
            <line x1="18" y1="9" x2="18" y2="3" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <polygon points="18,1 15.9,4.2 20.1,4.2" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def faces_extrude_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Faces extrude - red face raised on side walls"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="2,20 8,16 22,16 16,20" fill="currentColor" opacity="0.5"/>
            <polygon points="2,11 8,7 22,7 16,11" fill="#e03030" opacity="0.9"/>
            <path d="M2 11v9M16 11v9M22 7v9" stroke="currentColor" stroke-width="1.6" fill="none"/>
            <line x1="12" y1="6" x2="12" y2="2" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def detach_faces_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Detach faces - red triangle sliding off another, arrow right"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="8,4 15,18 1,18" fill="currentColor" opacity="0.8"/>
            <polygon points="13,7 19,18.5 7,18.5" fill="#e03030" opacity="0.9"/>
            <line x1="15" y1="4.5" x2="21" y2="4.5" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
            <polygon points="23,4.5 19.8,2.4 19.8,6.6" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def mirror_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Mirror - half bull head reflected in red across a centre line"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M11.4,6.5 L8.5,6.5 C6,6 3,5 1.5,2 C2,5.5 4,8 6.5,8.8 L2.5,10.2 L6.2,11.5 C7,14 7.5,16 7.8,18.5 C8,20.8 10,21.8 11.4,21.8 Z" fill="currentColor" opacity="0.85"/>
            <path d="M11.4,6.5 L8.5,6.5 C6,6 3,5 1.5,2 C2,5.5 4,8 6.5,8.8 L2.5,10.2 L6.2,11.5 C7,14 7.5,16 7.8,18.5 C8,20.8 10,21.8 11.4,21.8 Z" transform="matrix(-1,0,0,1,24,0)" fill="#e03030"/>
            <line x1="12" y1="1" x2="12" y2="23" stroke="currentColor" stroke-width="0.8"
                  stroke-dasharray="1.5 1.2"/>
        </svg>''', size, color)

    @staticmethod
    def select_inside_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 3
        """Select faces inside - triangles in a dotted box, one red"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="21" height="21" rx="1.5" fill="none" stroke="currentColor"
                  stroke-width="1.4" stroke-dasharray="2.2 1.8"/>
            <polygon points="3.5,17 7.5,7 11.5,17" fill="currentColor" opacity="0.8"/>
            <polygon points="8.6,5.75 15.4,5.75 12,14.35" fill="#e03030"/>
            <polygon points="12.5,17 16.5,7 20.5,17" fill="currentColor" opacity="0.8"/>
        </svg>''', size, color)

    @staticmethod
    def triad_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Triad - three triangles in a dotted box, one red (spare)"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="21" height="21" rx="1.5" fill="none" stroke="currentColor"
                  stroke-width="1.4" stroke-dasharray="2.2 1.8"/>
            <polygon points="7,5 11,12 3,12" fill="currentColor" opacity="0.8"/>
            <polygon points="17,5 21,12 13,12" fill="currentColor" opacity="0.8"/>
            <polygon points="12,12.5 16.5,20 7.5,20" fill="#e03030"/>
        </svg>''', size, color)

    @staticmethod
    def brush_freehand_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Brush freehand - red brush painting a wavy green stroke"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="21" height="21" rx="1.5" fill="none" stroke="currentColor"
                  stroke-width="1.2" stroke-dasharray="2.2 1.8" opacity="0.8"/>
            <path d="M4.5,18.5 C7,14.5 9,19 11.5,15.5 C12.5,14 13,13.5 13.8,13" fill="none"
                  stroke="#30b040" stroke-width="2.4" stroke-linecap="round"/>
            <g transform="rotate(45 16.5 10)">
                <rect x="15.2" y="1.5" width="2.6" height="8" rx="1.2" fill="#e03030"/>
                <rect x="14.8" y="9.3" width="3.4" height="1.8" fill="#e03030" opacity="0.7"/>
                <path d="M14.8,11.1 L18.2,11.1 L17.6,14.5 C17.2,15.6 15.8,15.6 15.4,14.5 Z" fill="#e03030"/>
            </g>
        </svg>''', size, color)

    @staticmethod
    def add_surface_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 3
        """Add surface - red brush painting a straight green stroke"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="21" height="21" rx="1.5" fill="none" stroke="currentColor"
                  stroke-width="1.2" stroke-dasharray="2.2 1.8" opacity="0.8"/>
            <rect x="2" y="17.5" width="20" height="3" fill="#30b040"/>
            <g transform="translate(12,17) scale(0.8) translate(-13.4,-13.3) rotate(45 16.5 10)">
                <rect x="15.2" y="1.5" width="2.6" height="8" rx="1.2" fill="#e03030"/>
                <rect x="14.8" y="9.3" width="3.4" height="1.8" fill="#e03030" opacity="0.7"/>
                <path d="M14.8,11.1 L18.2,11.1 L17.6,14.5 C17.2,15.6 15.8,15.6 15.4,14.5 Z" fill="#e03030"/>
            </g>
        </svg>''', size, color)

    @staticmethod
    def duplicate_surface_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Duplicate surface - green stroke copied to an offset red dotted one"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="21" height="21" rx="1.5" fill="none" stroke="currentColor"
                  stroke-width="1.2" stroke-dasharray="2.2 1.8" opacity="0.8"/>
            <rect x="2.5" y="17.5" width="15" height="3" fill="#30b040"/>
            <rect x="6.5" y="5" width="15" height="3" fill="none" stroke="#e03030"
                  stroke-width="1.2" stroke-dasharray="1.6 1.2"/>
            <line x1="9" y1="16" x2="12.2" y2="10.6" stroke="#e03030" stroke-width="1.5" stroke-linecap="round"/>
            <polygon points="13.2,8.9 13.6,12.2 10.6,10.4" fill="#e03030"/>
        </svg>''', size, color)

    @staticmethod
    def prim_select_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Sphere / box select - sphere and box outlines, red pointer"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="7" cy="8" r="5" stroke="currentColor" stroke-width="1.6" fill="none"/>
            <rect x="11" y="11" width="9" height="9" stroke="currentColor" stroke-width="1.6" fill="none"/>
            <polygon points="3,14 3,23 6,20 9,23 10.5,21.5 7.5,18.5 11,18" fill="#e03030"/>
        </svg>''', size, color)

    @staticmethod
    def box_to_mesh_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Box to mesh - box with triangulated faces"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="3,8 12,4 21,8 21,17 12,21 3,17" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round"/>
            <polyline points="3,8 12,12 21,8" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <line x1="12" y1="12" x2="12" y2="21" stroke="currentColor" stroke-width="1.4"/>
            <polygon points="12,12 21,8 21,17" fill="#e03030" opacity="0.85"/>
            <line x1="3" y1="8" x2="12" y2="21" stroke="currentColor" stroke-width="0.9"/>
            <line x1="12" y1="4" x2="21" y2="8" stroke="currentColor" stroke-width="0.9"/>
            <line x1="3" y1="8" x2="21" y2="8" stroke="currentColor" stroke-width="0.9"/>
            <line x1="12" y1="12" x2="21" y2="17" stroke="currentColor" stroke-width="0.9"/>
        </svg>''', size, color)

    @staticmethod
    def sphere_to_mesh_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Sphere to mesh - faceted sphere, one red facet"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,2.5 19.5,6.5 21.5,14 16.5,20.5 7.5,20.5 2.5,14 4.5,6.5" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round"/>
            <polygon points="12,2.5 16,10 8,10" fill="none" stroke="currentColor" stroke-width="0.9"/>
            <polygon points="8,10 16,10 12,16" fill="#e03030" opacity="0.85"/>
            <polyline points="4.5,6.5 8,10 2.5,14 12,16 7.5,20.5" fill="none" stroke="currentColor" stroke-width="0.9"/>
            <polyline points="19.5,6.5 16,10 21.5,14 12,16 16.5,20.5" fill="none" stroke="currentColor" stroke-width="0.9"/>
        </svg>''', size, color)

    @staticmethod
    def faces_to_box_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Faces to box - red faces wrapped by a dotted box"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2.5" y="2.5" width="19" height="19" fill="none" stroke="currentColor" stroke-width="1.4" stroke-dasharray="2 1.6"/>
            <polygon points="6,17.5 10,7 13,17.5" fill="#e03030" opacity="0.9"/>
            <polygon points="11,7 18,7 14.5,17.5" fill="#e03030" opacity="0.6"/>
        </svg>''', size, color)

    @staticmethod
    def render_mode_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Render mode - wire, semi and solid cubes"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="8" width="6" height="8" fill="none" stroke="currentColor" stroke-width="1.3"/>
            <rect x="9" y="8" width="6" height="8" fill="currentColor" opacity="0.4" stroke="currentColor" stroke-width="1.3"/>
            <rect x="16.5" y="8" width="6" height="8" fill="currentColor" stroke="currentColor" stroke-width="1.3"/>
            <path d="M4.5,19.5 C9,22.5 15,22.5 19.5,19.5" fill="none" stroke="#e03030" stroke-width="1.4"/>
            <polygon points="21,18.5 19.8,21.6 18,19" fill="#e03030"/>
        </svg>''', size, color)

    @staticmethod
    def save_selection_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Save selection - red faces dropping into a disk"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M3,11 L3,21 L21,21 L21,11" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linejoin="round"/>
            <rect x="7" y="16" width="10" height="5" fill="currentColor" opacity="0.5"/>
            <polygon points="8,2 13,2 10.5,7" fill="#e03030"/>
            <polygon points="13.5,2 17,8 10,8" fill="#e03030" opacity="0.7"/>
            <line x1="12" y1="9" x2="12" y2="14" stroke="currentColor" stroke-width="1.6"/>
            <polygon points="12,15.5 9.5,12.5 14.5,12.5" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def merge_files_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Merge files - two files joining into one"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="2" width="7" height="9" rx="1" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <rect x="15" y="2" width="7" height="9" rx="1" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <rect x="8.5" y="14" width="7" height="8" rx="1" fill="#e03030" opacity="0.9"/>
            <path d="M5.5,11.5 L5.5,13 C5.5,15 7,16.5 8.2,17" fill="none" stroke="currentColor" stroke-width="1.4"/>
        </svg>''', size, color)

    @staticmethod
    def select_none_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Select none - empty dotted selection with red slash"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="3" y="3" width="18" height="18" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.5" stroke-dasharray="2.4 1.8"/>
            <line x1="6" y1="18" x2="18" y2="6" stroke="#e03030" stroke-width="2" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def hide_faces_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Hide faces - triangle with a closed eye"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,2.5 21,17 3,17" fill="currentColor" opacity="0.35"/>
            <path d="M5,18 C8,21.5 16,21.5 19,18" fill="none" stroke="#e03030" stroke-width="1.8" stroke-linecap="round"/>
            <line x1="8" y1="20.2" x2="7" y2="22.5" stroke="#e03030" stroke-width="1.4"/>
            <line x1="12" y1="21" x2="12" y2="23.2" stroke="#e03030" stroke-width="1.4"/>
            <line x1="16" y1="20.2" x2="17" y2="22.5" stroke="#e03030" stroke-width="1.4"/>
        </svg>''', size, color)

    @staticmethod
    def unhide_faces_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Unhide faces - triangle with an open eye"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="12,2.5 21,15 3,15" fill="currentColor" opacity="0.8"/>
            <path d="M3.5,19.5 C7,15.5 17,15.5 20.5,19.5 C17,23.5 7,23.5 3.5,19.5 Z" fill="none" stroke="#30b040" stroke-width="1.6"/>
            <circle cx="12" cy="19.5" r="2" fill="#30b040"/>
        </svg>''', size, color)

    @staticmethod
    def selection_lock_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Selection lock - padlock over a dotted selection"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="21" height="21" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.2" stroke-dasharray="2.2 1.8" opacity="0.7"/>
            <path d="M8.5,11 L8.5,8 C8.5,4.5 15.5,4.5 15.5,8 L15.5,11" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <rect x="6.5" y="11" width="11" height="8.5" rx="1.2" fill="#e03030"/>
            <circle cx="12" cy="15" r="1.3" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def select_material_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Select by material - swatch picking matching faces"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="2,21 7,11 12,21" fill="#30b040"/>
            <polygon points="12.5,21 17.5,11 22.5,21" fill="#30b040"/>
            <polygon points="7.5,10.5 17,10.5 12.2,20" fill="currentColor" opacity="0.35"/>
            <rect x="8" y="1.5" width="8" height="6" rx="1" fill="#30b040" stroke="currentColor" stroke-width="1"/>
            <line x1="12" y1="7.5" x2="12" y2="10" stroke="currentColor" stroke-width="1.2"/>
        </svg>''', size, color)

    @staticmethod
    def copy_lod_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Copy as LOD - detailed mesh and coarse copy"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="6.5,3 11.5,12 1.5,12" fill="currentColor" opacity="0.85"/>
            <polygon points="16,11 22.5,22 9.5,22" fill="#e03030"/>
            <path d="M11.5,5 C15,5 16,6.5 16,9" fill="none" stroke="currentColor" stroke-width="1.3"/>
            <polygon points="16,10.8 14.3,8.3 17.7,8.3" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def mesh_from_shadow_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Mesh from shadow - shadow S copied up to mesh"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M16.5,6.5 C15,3.5 7.5,3.5 7.5,8 C7.5,12 16.5,11 16.5,15.5 C16.5,20.5 8.5,20.5 7,17.5" transform="translate(2.2,2)" fill="none" stroke="currentColor" stroke-width="3.2" stroke-linecap="round" opacity="0.6"/>
            <polygon points="3,9 7.5,1.5 12,9" fill="#30b040"/>
            <line x1="20" y1="9" x2="20" y2="3" stroke="#30b040" stroke-width="1.6"/>
            <polygon points="20,1 17.8,4.2 22.2,4.2" fill="#30b040"/>
        </svg>''', size, color)

    @staticmethod
    def clear_parts_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Clear parts - box, sphere and mesh swept away"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="3" width="7" height="7" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <circle cx="16.5" cy="6.5" r="3.8" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <polygon points="7,13 12,21 2,21" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <line x1="13" y1="21.5" x2="22" y2="12.5" stroke="#e03030" stroke-width="2.2" stroke-linecap="round"/>
            <line x1="13" y1="12.5" x2="22" y2="21.5" stroke="#e03030" stroke-width="2.2" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def isolated_verts_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Delete isolated vertices - stray dots off a triangle"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="4,20 10,8 16,20" fill="currentColor" opacity="0.8"/>
            <circle cx="19" cy="5" r="2.2" fill="none" stroke="#e03030" stroke-width="1.4"/>
            <circle cx="20.5" cy="12.5" r="2.2" fill="none" stroke="#e03030" stroke-width="1.4"/>
            <line x1="16.5" y1="2.5" x2="22.5" y2="15" stroke="#e03030" stroke-width="1.4"/>
        </svg>''', size, color)

    @staticmethod
    def optimum_bounds_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Optimum bounds - tight sphere and box around mesh"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="10.3" fill="none" stroke="currentColor" stroke-width="1.2" stroke-dasharray="2 1.5"/>
            <rect x="5" y="6.5" width="14" height="11" fill="none" stroke="#30b040" stroke-width="1.4"/>
            <polygon points="12,7 18.5,17 5.5,17" fill="currentColor" opacity="0.75"/>
            <polyline points="2,5 5,6.5 3.5,3.5" fill="none" stroke="#e03030" stroke-width="1.2"/>
            <polyline points="22,19 19,17.5 20.5,20.5" fill="none" stroke="#e03030" stroke-width="1.2"/>
        </svg>''', size, color)

    @staticmethod
    def face_groups_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Generate face groups - mesh split into boxed groups"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="2,20 7,10 12,20" fill="currentColor" opacity="0.8"/>
            <polygon points="12.5,20 17.5,10 22.5,20" fill="currentColor" opacity="0.8"/>
            <rect x="1" y="8.5" width="11.8" height="13" fill="none" stroke="#3aa0e0" stroke-width="1.3" stroke-dasharray="2 1.2"/>
            <rect x="11.6" y="8.5" width="11.8" height="13" fill="none" stroke="#3aa0e0" stroke-width="1.3" stroke-dasharray="2 1.2"/>
            <line x1="12" y1="1.5" x2="12" y2="6.5" stroke="#30b040" stroke-width="1.8"/>
            <line x1="9.5" y1="4" x2="14.5" y2="4" stroke="#30b040" stroke-width="1.8"/>
        </svg>''', size, color)

    @staticmethod
    def clear_face_groups_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Clear face groups - group boxes crossed out"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="2,20 7,10 12,20" fill="currentColor" opacity="0.8"/>
            <polygon points="12.5,20 17.5,10 22.5,20" fill="currentColor" opacity="0.8"/>
            <rect x="1" y="8.5" width="11.8" height="13" fill="none" stroke="#3aa0e0" stroke-width="1.3" stroke-dasharray="2 1.2"/>
            <rect x="11.6" y="8.5" width="11.8" height="13" fill="none" stroke="#3aa0e0" stroke-width="1.3" stroke-dasharray="2 1.2"/>
            <line x1="9.5" y1="4" x2="14.5" y2="4" stroke="#e03030" stroke-width="1.8"/>
        </svg>''', size, color)

    @staticmethod
    def show_face_groups_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Show face groups - eye over group boxes"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1" y="11" width="10.5" height="11" fill="none" stroke="#3aa0e0" stroke-width="1.3" stroke-dasharray="2 1.2"/>
            <rect x="12.5" y="11" width="10.5" height="11" fill="none" stroke="#3aa0e0" stroke-width="1.3" stroke-dasharray="2 1.2"/>
            <path d="M3.5,6 C7,1.5 17,1.5 20.5,6 C17,10.5 7,10.5 3.5,6 Z" fill="none" stroke="currentColor" stroke-width="1.5"/>
            <circle cx="12" cy="6" r="2" fill="currentColor"/>
        </svg>''', size, color)

    @staticmethod
    def lighting_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Generate lighting - sun shading a triangle"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="6" cy="6" r="3" fill="#f0c030"/>
            <g stroke="#f0c030" stroke-width="1.3" stroke-linecap="round">
              <line x1="6" y1="0.8" x2="6" y2="1.8"/><line x1="0.8" y1="6" x2="1.8" y2="6"/>
              <line x1="10.2" y1="6" x2="11.2" y2="6"/><line x1="6" y1="10.2" x2="6" y2="11.2"/>
              <line x1="2.3" y1="2.3" x2="3" y2="3"/><line x1="9" y1="9" x2="9.7" y2="9.7"/>
              <line x1="9.7" y1="2.3" x2="9" y2="3"/><line x1="2.3" y1="9.7" x2="3" y2="9"/></g>
            <polygon points="16,8 22.5,21.5 9.5,21.5" fill="currentColor" opacity="0.35"/>
            <polygon points="16,8 16,21.5 9.5,21.5" fill="#f0c030" opacity="0.85"/>
        </svg>''', size, color)

    @staticmethod
    def light_view_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Light view - faces in light-to-dark greys"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="2,20 7,9 12,20" fill="currentColor"/>
            <polygon points="7.5,9 16.5,9 12,20" fill="currentColor" opacity="0.55"/>
            <polygon points="12.5,20 17,9 22,20" fill="currentColor" opacity="0.25"/>
            <circle cx="12" cy="4" r="2.5" fill="#f0c030"/>
        </svg>''', size, color)

    @staticmethod
    def vc_to_sa_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """VC to SA - material swap between games"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="3" width="8.5" height="7" rx="1" fill="#e070c0"/>
            <rect x="14" y="14" width="8.5" height="7" rx="1" fill="#30b040"/>
            <path d="M10.5,6.5 C16,6.5 18,8 18,12" fill="none" stroke="currentColor" stroke-width="1.5"/>
            <polygon points="18,14 15.8,10.8 20.2,10.8" fill="currentColor"/>
            <path d="M13.5,17.5 C8,17.5 6,16 6,12" fill="none" stroke="currentColor" stroke-width="1.5" opacity="0.5"/>
        </svg>''', size, color)

    @staticmethod
    def region_circle_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Region circle - circular dotted selection"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="9.5" fill="none" stroke="currentColor" stroke-width="1.5" stroke-dasharray="2.2 1.8"/>
            <circle cx="12" cy="12" r="1.8" fill="#e03030"/>
            <line x1="12" y1="12" x2="18.7" y2="5.3" stroke="#e03030" stroke-width="1.2"/>
        </svg>''', size, color)

    @staticmethod
    def region_window_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Region window - sphere fully inside dotted box"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="2" y="2" width="20" height="20" fill="none" stroke="currentColor" stroke-width="1.4" stroke-dasharray="2.2 1.8"/>
            <circle cx="12" cy="12" r="5.5" fill="#30b040"/>
            <circle cx="10.3" cy="10.3" r="1.6" fill="currentColor" opacity="0.5"/>
        </svg>''', size, color)

    @staticmethod
    def duplicate_check_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Duplicate check - two matching models, one flagged"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="7,3 12.5,13 1.5,13" fill="currentColor" opacity="0.85"/>
            <polygon points="17,3 22.5,13 11.5,13" fill="currentColor" opacity="0.4" stroke="#e03030" stroke-width="1.2"/>
            <text x="12" y="23" font-size="9" font-weight="bold" text-anchor="middle" fill="#e03030" font-family="sans-serif">=</text>
        </svg>''', size, color)

    @staticmethod
    def batch_convert_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Batch conversion - stack of files with a gear"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="6" y="1.5" width="11" height="13" rx="1" fill="none" stroke="currentColor" stroke-width="1.2" opacity="0.5"/>
            <rect x="3.5" y="4" width="11" height="13" rx="1" fill="none" stroke="currentColor" stroke-width="1.2" opacity="0.75"/>
            <rect x="1" y="6.5" width="11" height="13" rx="1" fill="currentColor" opacity="0.9"/>
            <circle cx="17.5" cy="17.5" r="3.2" fill="none" stroke="#30b040" stroke-width="2.4" stroke-dasharray="1.6 1"/>
            <circle cx="17.5" cy="17.5" r="1.4" fill="#30b040"/>
        </svg>''', size, color)

    @staticmethod
    def import_exchange_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Import CST/3DS/X/DFF - script page into a mesh"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="10" height="13" rx="1" fill="none" stroke="currentColor" stroke-width="1.3"/>
            <line x1="3.5" y1="5" x2="9.5" y2="5" stroke="currentColor" stroke-width="1"/>
            <line x1="3.5" y1="8" x2="9.5" y2="8" stroke="currentColor" stroke-width="1"/>
            <line x1="3.5" y1="11" x2="7.5" y2="11" stroke="currentColor" stroke-width="1"/>
            <path d="M11.5,8 C15,8 17,9.5 17,12.5" fill="none" stroke="#30b040" stroke-width="1.6"/>
            <polygon points="17,14.5 14.8,11.5 19.2,11.5" fill="#30b040"/>
            <polygon points="17,15 22.5,22.5 11.5,22.5" fill="currentColor" opacity="0.85"/>
        </svg>''', size, color)

    @staticmethod
    def export_cst_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Export CST - mesh written out to a script page"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="7,1.5 12.5,9 1.5,9" fill="currentColor" opacity="0.85"/>
            <path d="M7,10 C7,14 8.5,16 11.5,16" fill="none" stroke="#e03030" stroke-width="1.6"/>
            <polygon points="13.5,16 10.5,13.8 10.5,18.2" fill="#e03030"/>
            <rect x="13" y="9.5" width="9.5" height="13" rx="1" fill="none" stroke="currentColor" stroke-width="1.3"/>
            <line x1="15" y1="13" x2="20.5" y2="13" stroke="currentColor" stroke-width="1"/>
            <line x1="15" y1="16" x2="20.5" y2="16" stroke="currentColor" stroke-width="1"/>
            <line x1="15" y1="19" x2="18.5" y2="19" stroke="currentColor" stroke-width="1"/>
        </svg>''', size, color)

    @staticmethod
    def attach_dff_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Attach to DFF - collision clipped onto a model"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <path d="M4,21 L4,11 L9,6 L15,6 L20,11 L20,21 Z" fill="currentColor" opacity="0.8"/>
            <rect x="7" y="12" width="10" height="7" fill="none" stroke="#30b040" stroke-width="1.5" stroke-dasharray="1.8 1.2"/>
            <path d="M12,1.5 L12,5.5 M10,3.5 L14,3.5" stroke="#30b040" stroke-width="1.8"/>
        </svg>''', size, color)

    @staticmethod
    def surfaces_from_dff_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Surfaces from DFF - texture squares painting faces"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="1.5" y="1.5" width="5" height="5" fill="#30b040"/>
            <rect x="7" y="1.5" width="5" height="5" fill="#d8c070"/>
            <rect x="1.5" y="7" width="5" height="5" fill="#8a6a40"/>
            <rect x="7" y="7" width="5" height="5" fill="#9aa0a8"/>
            <path d="M12.5,9.5 C16,9.5 17.5,11 17.5,13" fill="none" stroke="currentColor" stroke-width="1.4"/>
            <polygon points="17.5,15 15.4,12.2 19.6,12.2" fill="currentColor"/>
            <polygon points="7,22.5 12,15 17,22.5" fill="#30b040"/>
            <polygon points="12.5,15 22.5,15 17.5,22.5" fill="#d8c070"/>
        </svg>''', size, color)

    @staticmethod
    def show_vertices_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Show vertices - mesh with red vertex dots"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="3,20 12,4 21,20" fill="currentColor" opacity="0.35" stroke="currentColor" stroke-width="1"/>
            <line x1="12" y1="4" x2="12" y2="20" stroke="currentColor" stroke-width="1" opacity="0.7"/>
            <circle cx="12" cy="4" r="2.4" fill="#e03030"/>
            <circle cx="3" cy="20" r="2.4" fill="#e03030"/>
            <circle cx="21" cy="20" r="2.4" fill="#e03030"/>
            <circle cx="12" cy="20" r="2.4" fill="#e03030"/>
        </svg>''', size, color)

    @staticmethod
    def show_backfaces_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Show back faces - front face solid, flipped back face dashed"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="9,3 21,8 13,21" fill="none" stroke="#e03030" stroke-width="1.4"
                     stroke-dasharray="2 1.6" stroke-linejoin="round"/>
            <polygon points="3,7 15,4 9,19" fill="currentColor" opacity="0.85"/>
            <path d="M15.5,13 C19,13.5 21,16 20.5,19.5" fill="none" stroke="#30b040" stroke-width="1.5"/>
            <polygon points="20.3,21.8 18.4,18.6 22.3,18.9" fill="#30b040"/>
        </svg>''', size, color)

    @staticmethod
    def face_select_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Face select mode — filled triangle on mesh"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <polygon points="3,3 21,3 21,21 3,21"
                     stroke="currentColor" stroke-width="1.2" fill="none" opacity="0.4"/>
            <line x1="3" y1="3" x2="21" y2="21"
                  stroke="currentColor" stroke-width="1" opacity="0.3"/>
            <line x1="3" y1="21" x2="21" y2="3"
                  stroke="currentColor" stroke-width="1" opacity="0.3"/>
            <polygon points="12,3 21,21 3,21"
                     fill="currentColor" opacity="0.75"
                     stroke="currentColor" stroke-width="1"/>
        </svg>''', size, color)

    @staticmethod
    def poly_select_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Polygon / object select mode — filled quad"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="4" y="4" width="16" height="16" rx="1"
                  fill="currentColor" opacity="0.7"
                  stroke="currentColor" stroke-width="1.6"/>
            <line x1="4" y1="12" x2="20" y2="12"
                  stroke="currentColor" stroke-width="0.8" opacity="0.4"/>
            <line x1="12" y1="4" x2="12" y2="20"
                  stroke="currentColor" stroke-width="0.8" opacity="0.4"/>
        </svg>''', size, color)

    @staticmethod
    def col_from_dff_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Create COL from DFF — mesh cube producing a collision box"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- DFF mesh (wireframe cube, left) -->
            <polygon points="3,6 10,3 10,13 3,16"
                     stroke="currentColor" stroke-width="1.4" fill="none" opacity="0.7"/>
            <polygon points="10,3 17,6 10,9 3,6"
                     stroke="currentColor" stroke-width="1.4" fill="none" opacity="0.5"/>
            <!-- Arrow right -->
            <path d="M13 11 L17 11 L15 9 M17 11 L15 13"
                  stroke="currentColor" stroke-width="1.6" fill="none"
                  stroke-linecap="round" stroke-linejoin="round"/>
            <!-- COL box (solid, right) -->
            <rect x="17" y="8" width="6" height="8" rx="1"
                  stroke="currentColor" stroke-width="1.6"
                  fill="currentColor" opacity="0.25"/>
        </svg>''', size, color)

    @staticmethod
    def front_paint_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Front-only paint — eye + paint brush facing front face"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <ellipse cx="12" cy="10" rx="7" ry="4"
                     stroke="currentColor" stroke-width="1.6" fill="none"/>
            <circle cx="12" cy="10" r="2.2" fill="currentColor"/>
            <line x1="9" y1="15" x2="15" y2="15"
                  stroke="currentColor" stroke-width="1.4" opacity="0.5"/>
            <path d="M14 17 L16 21 L18 17"
                  stroke="currentColor" stroke-width="1.4" fill="none"
                  stroke-linecap="round" opacity="0.8"/>
        </svg>''', size, color)


    @staticmethod
    def dp_blur_brush_icon(size: int = 42, color: str = None, bg_color: str = None) -> 'QIcon':
        """Blur brush - concentric softening circles in a soft blue tint,
        suggesting a gentle/soft-focus effect rather than a neutral
        theme-tinted colour."""
        c = '#9fd4ee'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<circle cx="10" cy="10" r="7" fill="none" stroke="{c}" stroke-width="1.2" opacity="0.4"/>'
            f'<circle cx="10" cy="10" r="5" fill="none" stroke="{c}" stroke-width="1.4" opacity="0.6"/>'
            f'<circle cx="10" cy="10" r="3" fill="none" stroke="{c}" stroke-width="1.6" opacity="0.8"/>'
            f'<circle cx="10" cy="10" r="1.2" fill="{c}"/>'
            f'</svg>', size, color, bg_color)

    @staticmethod
    def dp_smudge_icon(size: int = 42, color: str = None, bg_color: str = None) -> 'QIcon':
        """Smudge - curved drag trail in a warm orange/brown tone,
        suggesting a physical push/drag effect."""
        c = '#d89050'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<path d="M4 16 Q6 10 10 8 Q14 6 16 4" fill="none" stroke="{c}"'
            f' stroke-width="2.5" stroke-linecap="round" opacity="0.5"/>'
            f'<path d="M4 16 Q6 10 10 8 Q14 6 16 4" fill="none" stroke="{c}"'
            f' stroke-width="1.2" stroke-linecap="round"/>'
            f'<circle cx="16" cy="4" r="2" fill="{c}"/>'
            f'</svg>', size, color, bg_color)

    @staticmethod
    def light_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Viewport light source — lightbulb with rays"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- Bulb body -->
            <path d="M9 21h6M10 17h4
                     M12 3 C8.5 3 6 5.5 6 9 C6 11.5 7.5 13.5 9 15 L9 17 L15 17 L15 15
                     C16.5 13.5 18 11.5 18 9 C18 5.5 15.5 3 12 3 Z"
                  stroke="currentColor" stroke-width="1.6"
                  fill="currentColor" fill-opacity="0.2"
                  stroke-linecap="round" stroke-linejoin="round"/>
            <!-- Rays -->
            <line x1="12" y1="1"  x2="12" y2="0"  stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <line x1="21" y1="9"  x2="22" y2="9"  stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <line x1="3"  y1="9"  x2="2"  y2="9"  stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <line x1="18.4" y1="4.6" x2="19.1" y2="3.9" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
            <line x1="5.6"  y1="4.6" x2="4.9"  y2="3.9" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def shading_off_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Shading disabled — flat shaded sphere with X"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <circle cx="12" cy="12" r="8"
                    stroke="currentColor" stroke-width="1.6" fill="currentColor" fill-opacity="0.15"/>
            <line x1="7" y1="7" x2="17" y2="17"
                  stroke="currentColor" stroke-width="2" stroke-linecap="round" opacity="0.7"/>
            <line x1="17" y1="7" x2="7" y2="17"
                  stroke="currentColor" stroke-width="2" stroke-linecap="round" opacity="0.7"/>
        </svg>''', size, color)

    @staticmethod
    def shading_sphere_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """Toggle shading — sphere with highlight suggesting smooth shading on."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <!-- Sphere body -->
            <circle cx="12" cy="12" r="9"
                stroke="currentColor" stroke-width="1.8"
                fill="currentColor" fill-opacity="0.3"/>
            <!-- Highlight spot — top-left, suggests a light source -->
            <circle cx="9" cy="9" r="3"
                fill="currentColor" fill-opacity="0.6"/>
            <circle cx="8" cy="8" r="1.5"
                fill="currentColor" fill-opacity="0.9"/>
        </svg>''', size, color)


    @staticmethod
    def dp_lighten_icon(size: int = 42, color: str = None, bg_color: str = None) -> 'QIcon':
        """Lighten / Dodge - golden sun with rays, classic sun colouring
        instead of a neutral theme tint."""
        c = '#f4d060'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<circle cx="10" cy="10" r="4" fill="{c}" opacity="0.95"/>'
            f'<line x1="10" y1="2" x2="10" y2="4.5" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="10" y1="15.5" x2="10" y2="18" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="2" y1="10" x2="4.5" y2="10" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="15.5" y1="10" x2="18" y2="10" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="4.1" y1="4.1" x2="5.9" y2="5.9" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="14.1" y1="14.1" x2="15.9" y2="15.9" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="14.1" y1="4.1" x2="15.9" y2="5.9" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'<line x1="4.1" y1="14.1" x2="5.9" y2="15.9" stroke="{c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'</svg>', size, color, bg_color)

    @staticmethod
    def dp_darken_icon(size: int = 42, color: str = None, bg_color: str = None) -> 'QIcon':
        """Darken / Burn - navy/purple crescent moon, pairing naturally
        with the golden sun used for Lighten."""
        c = '#6858c8'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<path d="M12 4 A7 7 0 1 0 12 16 A5 5 0 1 1 12 4 Z" fill="{c}"/>'
            f'</svg>', size, color, bg_color)

    @staticmethod
    def dp_seamless_op_icon(size: int = 42, color: str = None, bg_color: str = None) -> 'QIcon':
        """Seamless image op - 4-tile grid with wave, blue tile borders
        and a green wave for visual identity instead of a single
        neutral theme tint."""
        tile_c = '#5090e8'
        wave_c = '#50c880'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<rect x="1" y="1" width="8" height="8" fill="none" stroke="{tile_c}" stroke-width="1" rx="1"/>'
            f'<rect x="11" y="1" width="8" height="8" fill="none" stroke="{tile_c}" stroke-width="1" rx="1"/>'
            f'<rect x="1" y="11" width="8" height="8" fill="none" stroke="{tile_c}" stroke-width="1" rx="1"/>'
            f'<rect x="11" y="11" width="8" height="8" fill="none" stroke="{tile_c}" stroke-width="1" rx="1"/>'
            f'<path d="M2 10 Q6 6 10 10 Q14 14 18 10" fill="none" stroke="{wave_c}" stroke-width="1.5" stroke-linecap="round"/>'
            f'</svg>', size, color, bg_color)

    @staticmethod
    def dp_colour_correct_icon(size: int = 42, color: str = None, bg_color: str = None) -> 'QIcon':
        """Colour correction — RGB sliders."""
        c = color or '#f0f0f4'
        return SVGIconFactory._create_icon(
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20">'
            f'<line x1="2" y1="5" x2="18" y2="5" stroke="#ff6666" stroke-width="1.5" stroke-linecap="round"/>'
            f'<circle cx="11" cy="5" r="2.2" fill="#ff6666"/>'
            f'<line x1="2" y1="10" x2="18" y2="10" stroke="#66ff88" stroke-width="1.5" stroke-linecap="round"/>'
            f'<circle cx="7" cy="10" r="2.2" fill="#66ff88"/>'
            f'<line x1="2" y1="15" x2="18" y2="15" stroke="#6688ff" stroke-width="1.5" stroke-linecap="round"/>'
            f'<circle cx="14" cy="15" r="2.2" fill="#6688ff"/>'
            f'</svg>', size, color, bg_color)

    @staticmethod
    def dp_zoom_lens_icon(size: int = 42, color: str = None, bg_color: str = None) -> 'QIcon':
        """DP5 Zoom Lens - glass-tinted lens with a gold rim, DP5-specific
        so it can be coloured without affecting the 50 other places the
        shared zoom_in_icon is used across the suite."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <radialGradient id="dpZoomLensGrad" cx="0.35" cy="0.35" r="0.75">
                    <stop offset="0" stop-color="#dceefc" stop-opacity="0.55"/>
                    <stop offset="1" stop-color="#9fd4ee" stop-opacity="0.25"/>
                </radialGradient>
            </defs>
            <circle cx="10" cy="10" r="6.3" fill="url(#dpZoomLensGrad)"/>
            <path fill-rule="evenodd" clip-rule="evenodd"
                d="M10 3a7 7 0 1 0 4.39 12.476l4.567 4.567 1.414-1.414-4.567-4.567A7 7 0 0 0 10 3zm-5 7a5 5 0 1 1 10 0 5 5 0 0 1-10 0z"
                fill="#d0a030"/>
        </svg>''', size, color, bg_color)

    @staticmethod
    def dp_icon_editor_icon(size: int = 42, color: str = None, bg_color: str = None) -> 'QIcon':
        """DP5 Icon Editor - folder with a pencil badge, DP5-specific so
        it can be coloured without affecting the 110 other places the
        shared folder_icon is used across the suite."""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <defs>
                <linearGradient id="dpIconEditFolder" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="0" stop-color="#f0c860"/>
                    <stop offset="1" stop-color="#d0a030"/>
                </linearGradient>
            </defs>
            <path d="M2 5.5A1.5 1.5 0 0 1 3.5 4H9l2 2h9.5A1.5 1.5 0 0 1 22 7.5v11A1.5 1.5 0 0 1 20.5 20h-17A1.5 1.5 0 0 1 2 18.5z"
                fill="url(#dpIconEditFolder)" stroke="#a87a1f" stroke-width="0.4"/>
            <path d="M17.5 10.3 20 12.8 14.2 18.6 11 19.4l0.8-3.2z" fill="#e8c878" stroke="#8a6b2e" stroke-width="0.4"/>
            <path d="M20 12.8 21.3 11.5a1 1 0 0 0 0-1.4l-1-1a1 1 0 0 0-1.4 0L17.5 10.3z" fill="#e88fa8"/>
        </svg>''', size, color, bg_color)


    @staticmethod
    def swatch_icon(fg: str, bg: str, size: int = 24) -> QIcon: #vers 1
        """FG over BG colour swatch (paint-program style)."""
        svg_data = f'''<svg viewBox="0 0 24 24">
            <rect x="9" y="9" width="13" height="13" fill="{bg}" stroke="#888" stroke-width="1"/>
            <rect x="2" y="2" width="13" height="13" fill="{fg}" stroke="#888" stroke-width="1"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, '#888')

    @staticmethod
    def uv_map_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
        """UV map - checker square with U/V axes"""
        return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
            <rect x="6" y="2" width="16" height="16" stroke="currentColor" stroke-width="1.6" fill="none"/>
            <rect x="6" y="2" width="8" height="8" fill="currentColor" opacity="0.6"/>
            <rect x="14" y="10" width="8" height="8" fill="#e03030" opacity="0.9"/>
            <path d="M3 2v19h19" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linecap="round"/>
        </svg>''', size, color)

    @staticmethod
    def colour_view_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Full colour view: overlapping RGB circles."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="9" cy="9" r="6" fill="#e04040" fill-opacity="0.85"/>
            <circle cx="15" cy="9" r="6" fill="#40c040" fill-opacity="0.85"/>
            <circle cx="12" cy="15" r="6" fill="#4070e0" fill-opacity="0.85"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def bw_view_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Greyscale view: half filled circle."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="9" fill="none" stroke="currentColor" stroke-width="1.8"/>
            <path d="M12 3 A9 9 0 0 1 12 21 Z" fill="currentColor"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)

    @staticmethod
    def colour_to_alpha_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
        """Colour to alpha: solid square into checkerboard."""
        svg_data = '''<svg viewBox="0 0 24 24">
            <rect x="2" y="2" width="9" height="9" fill="currentColor"/>
            <path d="M12 7 H15 M13.5 5.5 L15 7 L13.5 8.5" stroke="currentColor" stroke-width="1.4" fill="none"/>
            <rect x="11" y="11" width="11" height="11" fill="none" stroke="currentColor" stroke-width="1.2"/>
            <rect x="11" y="11" width="3.7" height="3.7" fill="currentColor" opacity="0.6"/>
            <rect x="18.3" y="11" width="3.7" height="3.7" fill="currentColor" opacity="0.6"/>
            <rect x="14.7" y="14.7" width="3.6" height="3.6" fill="currentColor" opacity="0.6"/>
            <rect x="11" y="18.3" width="3.7" height="3.7" fill="currentColor" opacity="0.6"/>
            <rect x="18.3" y="18.3" width="3.7" height="3.7" fill="currentColor" opacity="0.6"/>
        </svg>'''
        return SVGIconFactory._create_icon(svg_data, size, color)



def get_extract_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """Extract - dashed box, green arrow pulling out right"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="2.5" y="4" width="13" height="16" rx="2" stroke="currentColor" stroke-width="2" fill="none" stroke-dasharray="3 2"/>
        <path d="M8 12h13.5M17.5 8l4 4-4 4" stroke="#3CB371" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)


def get_checkmark_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_checkmark_icon"""
    return SVGIconFactory.get_checkmark_icon(size, color)

def get_trash_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_trash_icon"""
    return SVGIconFactory.get_trash_icon(size, color)

def get_folder_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_folder_icon"""
    return SVGIconFactory.get_folder_icon(size, color)

def get_new_file_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_new_file_icon"""
    return SVGIconFactory.get_new_file_icon(size, color)

def get_undobar_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_undobar_icon"""
    return SVGIconFactory.get_undobar_icon(size, color)

def get_undo_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_undo_icon"""
    return SVGIconFactory.get_undo_icon(size, color)

def get_redo_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_redo_icon"""
    return SVGIconFactory.get_redo_icon(size, color)

def get_file_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_new_file_icon"""
    return SVGIconFactory.get_file_icon(size, color)

def get_back_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_back_icon"""
    return SVGIconFactory.get_back_icon(size, color)

def get_forward_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_forward_icon"""
    return SVGIconFactory.get_forward_icon(size, color)

def get_up_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_up_icon"""
    return SVGIconFactory.get_up_icon(size, color)

def get_home_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_home_icon"""
    return SVGIconFactory.get_home_icon(size, color)

def get_copy_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_copy_icon"""
    return SVGIconFactory.get_copy_icon(size, color)

def get_paste_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_paste_icon"""
    return SVGIconFactory.get_paste_icon(size, color)

def get_cut_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_cut_icon"""
    return SVGIconFactory.get_cut_icon(size, color)

def get_rename_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Rename - text line, yellow pencil"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 20h8" stroke="currentColor" stroke-width="2.2" fill="none" stroke-linecap="round"/>
        <path d="M15.5 4.5l4 4L10 18H6v-4z" stroke="#F0B030" stroke-width="2.2" fill="#F0B030" fill-opacity="0.35" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_terminal_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_terminal_icon"""
    return SVGIconFactory.get_terminal_icon(size, color)

def get_tools_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_tools_icon"""
    return SVGIconFactory.get_tools_icon(size, color)

def get_link_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_link_icon"""
    return SVGIconFactory.get_link_icon(size, color)

def get_calculator_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_calculator_icon"""
    return SVGIconFactory.get_calculator_icon(size, color)

def get_tree_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_tree_icon"""
    return SVGIconFactory.get_tree_icon(size, color)

def get_properties_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_properties_icon"""
    return SVGIconFactory.get_properties_icon(size, color)

def get_new_folder_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_new_folder_icon"""
    return SVGIconFactory.get_new_folder_icon(size, color)

def get_new_file_icon(size: int = 24, color: str = None) -> QIcon:
    """Wrapper for SVGIconFactory.get_new_file_icon"""
    return SVGIconFactory.get_new_file_icon(size, color)

def get_image_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Wrapper for SVGIconFactory.get_image_icon"""
    return SVGIconFactory.image_icon(size, color)

def get_info_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Wrapper for SVGIconFactory.get_info_icon"""
    return SVGIconFactory.info_icon(size, color)


def get_minimize_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Wrapper for SVGIconFactory.get_minimize_icon"""
    return SVGIconFactory.minimize_icon(size, color)

def get_maximize_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Wrapper for SVGIconFactory.get_maximize_icon"""
    return SVGIconFactory.maximize_icon(size, color)

# = STANDALONE FUNCTION WRAPPERS FOR BACKWARD COMPATIBILITY

def get_app_icon(size: int = 64) -> QIcon: #vers 1
    """Wrapper for SVGIconFactory.get_app_icon"""
    return SVGIconFactory.get_app_icon(size)

def get_add_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_add_icon"""
    icon = SVGIconFactory.get_add_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_edit_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_edit_icon"""
    icon = SVGIconFactory.get_edit_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_open_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_open_icon"""
    icon = SVGIconFactory.get_open_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_refresh_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """Refresh - two green circling arrows"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M20 8a8.5 8.5 0 00-15-1.5M4 16a8.5 8.5 0 0015 1.5" stroke="#3CB371" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M20 3v5h-5M4 21v-5h5" stroke="#3CB371" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)


def get_search_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_search_icon"""
    icon = SVGIconFactory.get_search_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_export_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """Export - tray with blue arrow going out"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 14v5a2 2 0 002 2h14a2 2 0 002-2v-5" stroke="currentColor" stroke-width="2.2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M12 15V3M7 8l5-5 5 5" stroke="#3B8FE0" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)


def get_import_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """Import - tray with red arrow coming in"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 14v5a2 2 0 002 2h14a2 2 0 002-2v-5" stroke="currentColor" stroke-width="2.2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M12 3v12M7 10l5 5 5-5" stroke="#E04848" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_warning_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_warning_icon"""
    icon = SVGIconFactory.get_warning_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_success_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_success_icon"""
    icon = SVGIconFactory.get_success_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_error_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_error_icon"""
    icon = SVGIconFactory.get_error_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_img_file_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_img_file_icon"""
    icon = SVGIconFactory.get_img_file_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_col_file_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_col_file_icon"""
    icon = SVGIconFactory.get_col_file_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_txd_file_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_txd_file_icon"""
    icon = SVGIconFactory.get_txd_file_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_close_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_close_icon"""
    icon = SVGIconFactory.get_close_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt, QRect
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon


def get_close_all_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Close All - two overlapping X marks"""
    stroke = color or "#333333"
    svg_data = f'''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <line x1="4" y1="4" x2="11" y2="11" stroke="{stroke}" stroke-width="2.5" stroke-linecap="round"/>
        <line x1="11" y1="4" x2="4" y2="11" stroke="{stroke}" stroke-width="2.5" stroke-linecap="round"/>
        <line x1="13" y1="9" x2="20" y2="20" stroke="{stroke}" stroke-width="2.5" stroke-linecap="round"/>
        <line x1="20" y1="9" x2="13" y2="20" stroke="{stroke}" stroke-width="2.5" stroke-linecap="round"/>
    </svg>'''
    icon = SVGIconFactory._create_icon(svg_data, size, stroke)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt, QRect
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon


def get_rebuild_all_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Rebuild All - circular arrows with stacked lines beneath"""
    stroke = color or "#333333"
    svg_data = f'''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M4 8a8 8 0 0 1 14-2.5" stroke="{stroke}" stroke-width="2.5" fill="none" stroke-linecap="round"/>
        <path d="M20 16a8 8 0 0 1-14 2.5" stroke="{stroke}" stroke-width="2.5" fill="none" stroke-linecap="round"/>
        <polyline points="18,3 18,8 13,8" stroke="{stroke}" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <polyline points="6,21 6,16 11,16" stroke="{stroke}" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <line x1="8" y1="12" x2="16" y2="12" stroke="{stroke}" stroke-width="1.5" stroke-linecap="round"/>
        <line x1="8" y1="15" x2="14" y2="15" stroke="{stroke}" stroke-width="1.5" stroke-linecap="round"/>
    </svg>'''
    icon = SVGIconFactory._create_icon(svg_data, size, stroke)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt, QRect
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon


def get_save_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_save_icon"""
    icon = SVGIconFactory.get_save_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_remove_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """Remove - bin with red cross"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M4 6h16M9 6V4h6v2M6 6l1 14h10l1-14" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M9.5 10.5l5 5M14.5 10.5l-5 5" stroke="#E04848" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)


def get_view_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_view_icon"""
    icon = SVGIconFactory.get_view_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_settings_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_settings_icon"""
    icon = SVGIconFactory.get_settings_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_rebuild_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Wrapper for SVGIconFactory.get_rebuild_icon"""
    icon = SVGIconFactory.get_rebuild_icon(size, color)
    if bg_color:
        from PyQt6.QtGui import QPixmap, QPainter, QColor
        from PyQt6.QtCore import Qt
        pm = QPixmap(size, size)
        pm.fill(Qt.GlobalColor.transparent)
        p = QPainter(pm)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.setBrush(QColor(bg_color))
        p.setPen(Qt.PenStyle.NoPen)
        p.drawRoundedRect(0, 0, size, size, 4, 4)
        from PyQt6.QtCore import QRect
        icon.paint(p, QRect(2, 2, size-4, size-4))
        p.end()
        return QIcon(pm)
    return icon

def get_panel_toggle_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Sidebar panel toggle - left panel + right content area"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="2" y="3" width="20" height="18" rx="2" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <line x1="8" y1="3" x2="8" y2="21" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        <line x1="11" y1="8" x2="19" y2="8" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="11" y1="12" x2="19" y2="12" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="11" y1="16" x2="19" y2="16" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)

def get_split_horizontal_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Two panels side by side - indicates horizontal split layout"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter, QColor
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    import xml.etree.ElementTree as ET
    c = color or "#aaaaaa"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <rect x="2" y="3" width="9" height="18" rx="1.5" fill="none" stroke="{c}" stroke-width="1.5"/>
      <rect x="13" y="3" width="9" height="18" rx="1.5" fill="none" stroke="{c}" stroke-width="1.5"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_split_vertical_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Two panels stacked - indicates vertical split layout"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter, QColor
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#aaaaaa"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <rect x="3" y="2" width="18" height="9" rx="1.5" fill="none" stroke="{c}" stroke-width="1.5"/>
      <rect x="3" y="13" width="18" height="9" rx="1.5" fill="none" stroke="{c}" stroke-width="1.5"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_twin_panel_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Two equal side-by-side panels [Tc] style"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#aaaaaa"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <rect x="1" y="3" width="10" height="18" rx="1.5" fill="none" stroke="{c}" stroke-width="1.5"/>
      <rect x="13" y="3" width="10" height="18" rx="1.5" fill="none" stroke="{c}" stroke-width="1.5"/>
      <line x1="1" y1="7" x2="11" y2="7" stroke="{c}" stroke-width="1"/>
      <line x1="13" y1="7" x2="23" y2="7" stroke="{c}" stroke-width="1"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)



def get_single_panel_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Single full-width panel"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#aaaaaa"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <rect x="2" y="3" width="20" height="18" rx="1.5" fill="none" stroke="{c}" stroke-width="1.5"/>
      <line x1="2" y1="7" x2="22" y2="7" stroke="{c}" stroke-width="1"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_arrow_right_icon(size: int = 24, color: str = None) -> QIcon: #vers 3
    """Wide right arrow - filled head, double shaft lines"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#cccccc"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <line x1="1" y1="10" x2="15" y2="10" stroke="{c}" stroke-width="2" stroke-linecap="round"/>
      <line x1="1" y1="14" x2="15" y2="14" stroke="{c}" stroke-width="2" stroke-linecap="round"/>
      <polygon points="14,5 23,12 14,19" fill="{c}"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_arrow_left_icon(size: int = 24, color: str = None) -> QIcon: #vers 3
    """Wide left arrow - filled head, double shaft lines"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#cccccc"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <line x1="23" y1="10" x2="9" y2="10" stroke="{c}" stroke-width="2" stroke-linecap="round"/>
      <line x1="23" y1="14" x2="9" y2="14" stroke="{c}" stroke-width="2" stroke-linecap="round"/>
      <polygon points="10,5 1,12 10,19" fill="{c}"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_go_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Go / navigate icon - filled arrow in circle"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#cccccc"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <circle cx="12" cy="12" r="10" stroke="{c}" stroke-width="1.5" fill="none"/>
      <path d="M9 8 L16 12 L9 16 Z" fill="{c}"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_layout_w1left_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """W1 left | W2 right"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#cccccc"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <rect x="1" y="2" width="10" height="20" rx="1" fill="{c}" opacity="0.9"/>
      <rect x="13" y="2" width="10" height="20" rx="1" fill="none" stroke="{c}" stroke-width="1.5"/>
      <line x1="12" y1="2" x2="12" y2="22" stroke="{c}" stroke-width="1"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_layout_w1top_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """W1 top / W2 bottom"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#cccccc"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <rect x="1" y="2" width="22" height="9" rx="1" fill="{c}" opacity="0.9"/>
      <rect x="1" y="13" width="22" height="9" rx="1" fill="none" stroke="{c}" stroke-width="1.5"/>
      <line x1="1" y1="12" x2="23" y2="12" stroke="{c}" stroke-width="1"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_layout_w2left_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """W2 left | W1 right"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#cccccc"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <rect x="1" y="2" width="10" height="20" rx="1" fill="none" stroke="{c}" stroke-width="1.5"/>
      <rect x="13" y="2" width="10" height="20" rx="1" fill="{c}" opacity="0.9"/>
      <line x1="12" y1="2" x2="12" y2="22" stroke="{c}" stroke-width="1"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)

def get_layout_w2top_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """W2 top / W1 bottom"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or "#cccccc"
    svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="{size}" height="{size}">
      <rect x="1" y="2" width="22" height="9" rx="1" fill="none" stroke="{c}" stroke-width="1.5"/>
      <rect x="1" y="13" width="22" height="9" rx="1" fill="{c}" opacity="0.9"/>
      <line x1="1" y1="12" x2="23" y2="12" stroke="{c}" stroke-width="1"/>
    </svg>'''
    renderer = QSvgRenderer(svg.encode())
    pixmap = QPixmap(size, size)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    renderer.render(painter)
    painter.end()
    return QIcon(pixmap)


#    NEW BUTTON ICONS                                                           

def get_merge_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Two files merging - handdrawn outline"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="2" y="2" width="8" height="7" rx="1.5" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <rect x="14" y="2" width="8" height="7" rx="1.5" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M6 9v3h12V9M12 12v6" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <rect x="8.5" y="18" width="7" height="4" rx="1.5" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_split_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """One file splitting into two: the merge icon flipped vertically"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <g transform="translate(0 24) scale(1 -1)">
        <rect x="2" y="2" width="8" height="7" rx="1.5" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <rect x="14" y="2" width="8" height="7" rx="1.5" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M6 9v3h12V9M12 12v6" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <rect x="8.5" y="18" width="7" height="4" rx="1.5" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        </g>
    </svg>''', size, color, bg_color)

def get_convert_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Format conversion arrows - handdrawn outline"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M17 4l4 4-4 4" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M3 8h18" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round"/>
        <path d="M7 20l-4-4 4-4" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M21 16H3" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)

def get_reload_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Reload from disk - document with blue circling arrow"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M13 2H6a2 2 0 00-2 2v16a2 2 0 002 2h5" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M13 2v5h5M18 7v3" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M21 16a4.5 4.5 0 11-1.3-3.2M21 11.5v3.3h-3.3" stroke="#3B8FE0" stroke-width="2.4" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_import_via_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Import via - tray, red arrow in, orange options dot"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 14v5a2 2 0 002 2h14a2 2 0 002-2v-5" stroke="currentColor" stroke-width="2.2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M11 3v12M6.5 10.5L11 15l4.5-4.5" stroke="#E04848" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <circle cx="18.5" cy="5.5" r="4" fill="#F0A030"/>
        <circle cx="18.5" cy="5.5" r="1.5" fill="#202020"/>
    </svg>''', size, color, bg_color)

def get_export_via_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Export via - tray, blue arrow out, orange options dot"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 14v5a2 2 0 002 2h9" stroke="currentColor" stroke-width="2.2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M11 14V3M6.5 7.5L11 3l4.5 4.5" stroke="#3B8FE0" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <circle cx="18.5" cy="18.5" r="4" fill="#F0A030"/>
        <circle cx="18.5" cy="18.5" r="1.5" fill="#202020"/>
    </svg>''', size, color, bg_color)


def get_dump_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Dump all entries - document, purple arrow out of the bottom"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M14 2H6a2 2 0 00-2 2v16a2 2 0 002 2h12a2 2 0 002-2V8z" stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/>
        <path d="M14 2v6h6" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M12 10v8M8.5 14.5L12 18l3.5-3.5" stroke="#A070E8" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_remove_via_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Remove via - bin, red cross, orange options dot"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 6h14M7.5 6V4h5v2M5 6l1 14h7" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M7.5 10.5l4.5 4.5M12 10.5L7.5 15" stroke="#E04848" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <circle cx="18.5" cy="18.5" r="4" fill="#F0A030"/>
        <circle cx="18.5" cy="18.5" r="1.5" fill="#202020"/>
    </svg>''', size, color, bg_color)


def get_select_all_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """Select all - dashed border, green tick"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="3" y="3" width="18" height="18" rx="2" stroke="currentColor" stroke-width="2.2" fill="none" stroke-dasharray="5 2.5" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M7 12l4 4 6-6" stroke="#3CB371" stroke-width="2.8" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_select_inverse_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Inverse selection - outline box, blue filled box"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="3" y="3" width="12" height="12" rx="1" stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/>
        <rect x="9" y="9" width="12" height="12" rx="1" stroke="#3B8FE0" stroke-width="2" fill="#3B8FE0" fill-opacity="0.45" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_sort_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """Sort - three lines, orange down arrow"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 6h18M3 12h12M3 18h7" stroke="currentColor" stroke-width="2.4" fill="none" stroke-linecap="round"/>
        <path d="M19 10v9M16 16l3 3 3-3" stroke="#F0A030" stroke-width="2.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_pin_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 3
    """Pin - red thumbtack head, grey needle"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M9 3h6v5l2 3H7l2-3V3z" stroke="#E04848" stroke-width="2" fill="#E04848" fill-opacity="0.55" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M12 11v10" stroke="currentColor" stroke-width="2.4" fill="none" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)

def get_col_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """COL Workshop - collision box - handdrawn outline"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M12 3L22 8v8L12 21 2 16V8z" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M12 3v18M2 8l10 5 10-5" stroke="currentColor" stroke-width="1.8" fill="none" stroke-linecap="round" stroke-opacity="0.7"/>
    </svg>''', size, color, bg_color)

def get_txd_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """TXD Workshop - texture grid - handdrawn outline"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="3" y="3" width="18" height="18" rx="2" stroke="currentColor" stroke-width="2.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M3 9h18M3 15h18M9 3v18M15 3v18" stroke="currentColor" stroke-width="1.5" fill="none" stroke-opacity="0.6"/>
        <path d="M6 6h2v2H6z" stroke="currentColor" stroke-width="1.5" fill="currentColor" fill-opacity="0.4"/>
        <path d="M16 16h2v2h-2z" stroke="currentColor" stroke-width="1.5" fill="currentColor" fill-opacity="0.4"/>
    </svg>''', size, color, bg_color)

def get_map_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Map Workshop - folded map panels with a location marker -
    handdrawn outline, matching the same style as COL/TXD Workshop's
    icons above. Was referenced (wrapped in try/except) in Map
    Workshop's own titlebar/tab-icon code from early on, but never
    actually existed until now - every call site was silently falling
    through to a generic fallback icon this whole time."""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M8 4L3 6v14l5-2 8 2 5-2V4l-5 2-8-2z" stroke="currentColor" stroke-width="2.2" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M8 4v14M16 6v14" stroke="currentColor" stroke-width="1.4" fill="none" stroke-opacity="0.6"/>
        <circle cx="12" cy="12" r="2.3" stroke="currentColor" stroke-width="1.8" fill="currentColor" fill-opacity="0.35"/>
    </svg>''', size, color, bg_color)

def get_hybrid_load_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Hybrid Load — IMG archive merged with COL shield, two overlapping documents"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Back document (COL) -->
        <path d="M8 4h8l4 4v11a1 1 0 0 1-1 1H9a1 1 0 0 1-1-1V5a1 1 0 0 1 1-1z"
              stroke="currentColor" stroke-width="1.8" fill="none"
              stroke-linecap="round" stroke-opacity="0.5"/>
        <!-- Front document (IMG) -->
        <path d="M4 7h8l3 3v9a1 1 0 0 1-1 1H5a1 1 0 0 1-1-1V8a1 1 0 0 1 1-1z"
              stroke="currentColor" stroke-width="2.2" fill="none" stroke-linecap="round"/>
        <!-- Link/merge arrow -->
        <path d="M13 12l2 2-2 2" stroke="currentColor" stroke-width="2"
              fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M7 14h8" stroke="currentColor" stroke-width="2"
              fill="none" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_scan_folder_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Scan Folder — folder with magnifying glass"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Folder body -->
        <path d="M3 7a2 2 0 0 1 2-2h4l2 2h8a2 2 0 0 1 2 2v8a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V7z"
              stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
        <!-- Magnifying glass circle -->
        <circle cx="14" cy="14" r="3.5" stroke="currentColor" stroke-width="2" fill="none"/>
        <!-- Magnifying glass handle -->
        <line x1="16.5" y1="16.5" x2="19.5" y2="19.5"
              stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_recent_scans_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Recent Scans — folder with clock overlay"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Folder -->
        <path d="M3 7a2 2 0 0 1 2-2h4l2 2h3a2 2 0 0 1 2 2v2"
              stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
        <path d="M3 9v9a2 2 0 0 0 2 2h7"
              stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
        <!-- Clock face -->
        <circle cx="17" cy="17" r="5" stroke="currentColor" stroke-width="2" fill="none"/>
        <!-- Clock hands -->
        <path d="M17 14v3.5l2 1.5" stroke="currentColor" stroke-width="2"
              fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)



def get_water_anchor_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Water Workshop — anchor"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <circle cx="12" cy="6" r="2.5" stroke="currentColor" stroke-width="2" fill="none"/>
        <line x1="12" y1="8.5" x2="12" y2="19" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="7" y1="11" x2="17" y2="11" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <path d="M7 19 Q9 17 12 19 Q15 21 17 19" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)

def get_dp5_panel_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """DP5 Paint — paintbrush"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M4 20 Q6 16 10 14 L18 6 Q20 4 22 6 Q24 8 22 10 L14 18 Q12 22 8 21 Q6 22 4 20Z"
              stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/>
        <path d="M14 10 L18 6" stroke="currentColor" stroke-width="1.5" stroke-opacity="0.6"/>
        <circle cx="7" cy="19" r="1.5" fill="currentColor" fill-opacity="0.7"/>
    </svg>''', size, color, bg_color)


def get_data_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """Data Workshop - hexagon badge, code brackets, centre dot"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M12 2 L20.5 6.5 V17.5 L12 22 L3.5 17.5 V6.5 Z" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linejoin="round"/>
        <path d="M9.3 9 L7 12 L9.3 15" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M14.7 9 L17 12 L14.7 15" stroke="currentColor" stroke-width="1.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <circle cx="12" cy="12" r="1.3" fill="currentColor"/>
    </svg>''', size, color, bg_color)

def get_paths_map_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Paths Map — node path graph"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <circle cx="5" cy="19" r="2.5" stroke="currentColor" stroke-width="2" fill="none"/>
        <circle cx="19" cy="5" r="2.5" stroke="currentColor" stroke-width="2" fill="none"/>
        <circle cx="12" cy="12" r="2.5" stroke="currentColor" stroke-width="2" fill="none"/>
        <circle cx="5" cy="5" r="2" stroke="currentColor" stroke-width="1.5" fill="none" stroke-opacity="0.6"/>
        <line x1="7" y1="17.5" x2="10" y2="14" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        <line x1="14" y1="10" x2="16.8" y2="6.8" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        <line x1="6.5" y1="6.5" x2="9.5" y2="10.5" stroke="currentColor" stroke-width="1.2" stroke-opacity="0.6" stroke-linecap="round" stroke-dasharray="2 2"/>
    </svg>''', size, color, bg_color)


def get_timecyc_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Timecyc Workshop — sky gradient with sun and horizon line"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Sky gradient backdrop: top arc -->
        <path d="M2 16 Q12 2 22 16 Z"
              stroke="currentColor" stroke-width="1.4" fill="none"
              stroke-linejoin="round" opacity="0.5"/>
        <!-- Sun circle -->
        <circle cx="12" cy="10" r="3"
                stroke="currentColor" stroke-width="1.6" fill="none"/>
        <!-- Sun rays -->
        <line x1="12" y1="4"  x2="12" y2="6"  stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <line x1="17" y1="5.5" x2="16" y2="7" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <line x1="19" y1="10" x2="17" y2="10" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <line x1="7"  y1="5.5" x2="8"  y2="7" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <line x1="5"  y1="10" x2="7"  y2="10" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <!-- Horizon line -->
        <line x1="1" y1="16" x2="23" y2="16"
              stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        <!-- Time grid cells below horizon -->
        <rect x="2"  y="17.5" width="4" height="3" rx="0.5"
              stroke="currentColor" stroke-width="1" fill="none" opacity="0.7"/>
        <rect x="7"  y="17.5" width="4" height="3" rx="0.5"
              stroke="currentColor" stroke-width="1" fill="none" opacity="0.7"/>
        <rect x="12" y="17.5" width="4" height="3" rx="0.5"
              stroke="currentColor" stroke-width="1" fill="none" opacity="0.7"/>
        <rect x="17" y="17.5" width="4" height="3" rx="0.5"
              stroke="currentColor" stroke-width="1" fill="none" opacity="0.7"/>
    </svg>''', size, color, bg_color)


def get_hex_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Hex Workshop - window with offset column and hex byte pairs"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="2" y="3" width="20" height="18" rx="2"
              stroke="currentColor" stroke-width="1.6" fill="none"/>
        <line x1="2" y1="7" x2="22" y2="7" stroke="currentColor" stroke-width="1.2"/>
        <circle cx="4.5" cy="5" r="0.7" fill="currentColor"/>
        <circle cx="6.8" cy="5" r="0.7" fill="currentColor"/>
        <!-- Offset column -->
        <line x1="7.5" y1="7" x2="7.5" y2="21" stroke="currentColor" stroke-width="1.2" opacity="0.6"/>
        <line x1="4" y1="10.5" x2="6" y2="10.5" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" opacity="0.6"/>
        <line x1="4" y1="14" x2="6" y2="14" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" opacity="0.6"/>
        <line x1="4" y1="17.5" x2="6" y2="17.5" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" opacity="0.6"/>
        <!-- Hex byte pairs, cursor byte filled -->
        <line x1="9.5" y1="10.5" x2="11.5" y2="10.5" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        <line x1="13.5" y1="10.5" x2="15.5" y2="10.5" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        <line x1="17.5" y1="10.5" x2="19.5" y2="10.5" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        <line x1="9.5" y1="14" x2="11.5" y2="14" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        <rect x="12.8" y="12.6" width="3.4" height="2.8" rx="0.5" fill="currentColor"/>
        <line x1="17.5" y1="14" x2="19.5" y2="14" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        <line x1="9.5" y1="17.5" x2="11.5" y2="17.5" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
        <line x1="13.5" y1="17.5" x2="15.5" y2="17.5" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_weather_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Weather / timecyc editor — cloud"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M6 19a4 4 0 0 1 0-8 5.5 5.5 0 0 1 10.5-1A4 4 0 1 1 18 19H6Z"
              stroke="currentColor" stroke-width="2" fill="none"
              stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)

def get_dff_edit_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """DFF / Model Editor — 3D mesh cube with edit pencil"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- 3D cube outline (isometric) -->
        <polygon points="12,3 20,8 20,16 12,21 4,16 4,8"
                 stroke="currentColor" stroke-width="1.8" fill="none"
                 stroke-linejoin="round"/>
        <!-- Top face -->
        <polygon points="12,3 20,8 12,13 4,8"
                 stroke="currentColor" stroke-width="1.4" fill="none"
                 stroke-linejoin="round" opacity="0.7"/>
        <!-- Centre vertical -->
        <line x1="12" y1="13" x2="12" y2="21"
              stroke="currentColor" stroke-width="1.4" opacity="0.7"/>
        <!-- Edit pencil (bottom-right) -->
        <line x1="17" y1="17" x2="21" y2="13"
              stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        <path d="M21 13 l1 2 -2 1 z"
              fill="currentColor" opacity="0.9"/>
    </svg>''', size, color, bg_color)


def get_asset_db_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Asset Database — classic cylinder stack (3-tier database symbol)"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Bottom ellipse -->
        <ellipse cx="12" cy="18" rx="8" ry="2.8"
                 stroke="currentColor" stroke-width="1.6" fill="none"/>
        <!-- Middle tier sides -->
        <line x1="4" y1="13" x2="4" y2="18"
              stroke="currentColor" stroke-width="1.6"/>
        <line x1="20" y1="13" x2="20" y2="18"
              stroke="currentColor" stroke-width="1.6"/>
        <!-- Middle ellipse -->
        <ellipse cx="12" cy="13" rx="8" ry="2.8"
                 stroke="currentColor" stroke-width="1.6" fill="none"/>
        <!-- Top tier sides -->
        <line x1="4" y1="8" x2="4" y2="13"
              stroke="currentColor" stroke-width="1.6"/>
        <line x1="20" y1="8" x2="20" y2="13"
              stroke="currentColor" stroke-width="1.6"/>
        <!-- Top ellipse -->
        <ellipse cx="12" cy="8" rx="8" ry="2.8"
                 stroke="currentColor" stroke-width="1.6" fill="none"/>
        <!-- Top cap highlight -->
        <ellipse cx="12" cy="8" rx="8" ry="2.8"
                 fill="currentColor" opacity="0.15"/>
    </svg>''', size, color, bg_color)


def get_db_build_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Build DB — database cylinder with a plus / lightning bolt"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <ellipse cx="12" cy="6" rx="8" ry="2.5"
                 stroke="currentColor" stroke-width="1.6" fill="none"/>
        <line x1="4" y1="6" x2="4" y2="16"
              stroke="currentColor" stroke-width="1.6"/>
        <line x1="20" y1="6" x2="20" y2="16"
              stroke="currentColor" stroke-width="1.6"/>
        <ellipse cx="12" cy="16" rx="8" ry="2.5"
                 stroke="currentColor" stroke-width="1.6" fill="none"/>
        <ellipse cx="12" cy="11" rx="8" ry="2.5"
                 stroke="currentColor" stroke-width="1.4" fill="none" opacity="0.5"/>
        <!-- Lightning bolt = build/index action -->
        <path d="M13 4 L10 11 L13 11 L11 17 L15 9 L12 9 Z"
              fill="currentColor" opacity="0.85"/>
    </svg>''', size, color, bg_color)


def get_db_update_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Update DB — database cylinder with refresh arrows"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <ellipse cx="12" cy="6" rx="8" ry="2.5"
                 stroke="currentColor" stroke-width="1.6" fill="none"/>
        <line x1="4" y1="6" x2="4" y2="14"
              stroke="currentColor" stroke-width="1.6"/>
        <line x1="20" y1="6" x2="20" y2="14"
              stroke="currentColor" stroke-width="1.6"/>
        <ellipse cx="12" cy="14" rx="8" ry="2.5"
                 stroke="currentColor" stroke-width="1.6" fill="none"/>
        <!-- Refresh arc bottom-right -->
        <path d="M15 18 A4 4 0 1 0 9 18" fill="none"
              stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        <polyline points="15,16 15,19 18,19"
                  fill="none" stroke="currentColor" stroke-width="1.6"
                  stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)


def get_db_new_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """New DB profile — database cylinder with plus"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <ellipse cx="10" cy="6" rx="7" ry="2.2"
                 stroke="currentColor" stroke-width="1.5" fill="none"/>
        <line x1="3" y1="6" x2="3" y2="15"
              stroke="currentColor" stroke-width="1.5"/>
        <line x1="17" y1="6" x2="17" y2="11"
              stroke="currentColor" stroke-width="1.5"/>
        <ellipse cx="10" cy="15" rx="7" ry="2.2"
                 stroke="currentColor" stroke-width="1.5" fill="none"/>
        <!-- Plus sign (top-right) -->
        <line x1="19" y1="13" x2="19" y2="21"
              stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="15" y1="17" x2="23" y2="17"
              stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_db_delete_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Delete DB profile — database cylinder with X"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <ellipse cx="10" cy="6" rx="7" ry="2.2"
                 stroke="currentColor" stroke-width="1.5" fill="none"/>
        <line x1="3" y1="6" x2="3" y2="15"
              stroke="currentColor" stroke-width="1.5"/>
        <line x1="17" y1="6" x2="17" y2="11"
              stroke="currentColor" stroke-width="1.5"/>
        <ellipse cx="10" cy="15" rx="7" ry="2.2"
                 stroke="currentColor" stroke-width="1.5" fill="none"/>
        <!-- X mark (top-right) -->
        <line x1="15" y1="13" x2="22" y2="20"
              stroke="currentColor" stroke-width="2" stroke-linecap="round" opacity="0.85"/>
        <line x1="22" y1="13" x2="15" y2="20"
              stroke="currentColor" stroke-width="2" stroke-linecap="round" opacity="0.85"/>
    </svg>''', size, color, bg_color)


def get_vehicle_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Vehicle - car side outline with wheels"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 15v-3l2-4h10l4 4h2v3z" stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/><circle cx="7" cy="16" r="2" stroke="currentColor" stroke-width="2" fill="none"/><circle cx="17" cy="16" r="2" stroke="currentColor" stroke-width="2" fill="none"/>
    </svg>''', size, color, bg_color)


def get_handling_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Handling - steering wheel"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <circle cx="12" cy="12" r="9" stroke="currentColor" stroke-width="2" fill="none"/><circle cx="12" cy="12" r="2.5" stroke="currentColor" stroke-width="2" fill="none"/><path d="M3.5 10.5h6M14.5 10.5h6M12 14.5V21" stroke="currentColor" stroke-width="2" fill="none"/>
    </svg>''', size, color, bg_color)


def get_carcols_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Car colours - car with paint drop"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M2 16v-3l2-3h8l3 3h1v3z" stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/><circle cx="6" cy="17" r="1.6" stroke="currentColor" stroke-width="1.6" fill="none"/><circle cx="13" cy="17" r="1.6" stroke="currentColor" stroke-width="1.6" fill="none"/><path d="M19 3c-2 3-3 4.5-3 6a3 3 0 0 0 6 0c0-1.5-1-3-3-6z" stroke="currentColor" stroke-width="1.8" fill="none"/>
    </svg>''', size, color, bg_color)


def get_peds_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Peds - standing person"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <circle cx="12" cy="4.5" r="2.5" stroke="currentColor" stroke-width="2" fill="none"/><path d="M12 7v8M8 10h8M12 15l-3 7M12 15l3 7" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_ipf_anim_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """IFP animation - coloured IFP letters"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <text x="1" y="17" font-family="DejaVu Sans, Arial, sans-serif" font-size="11" font-weight="bold" fill="#E04848">I</text>
        <text x="6" y="17" font-family="DejaVu Sans, Arial, sans-serif" font-size="11" font-weight="bold" fill="#3CB371">F</text>
        <text x="14" y="17" font-family="DejaVu Sans, Arial, sans-serif" font-size="11" font-weight="bold" fill="#3B8FE0">P</text>
    </svg>''', size, color, bg_color)


def get_weapons_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Weapons - crosshair"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <circle cx="12" cy="12" r="7" stroke="currentColor" stroke-width="2" fill="none"/><path d="M12 2v6M12 16v6M2 12h6M16 12h6" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_breakable_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Breakable objects - cracked box"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M3 7l9-4 9 4v10l-9 4-9-4z" stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/><path d="M12 3l-1 5 3 3-2 4 1 6" stroke="currentColor" stroke-width="1.8" fill="none" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)


def get_scm_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """SCM scripts - code braces"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M8 4c-3 0-3 2-3 4s-1 3-2 4c1 1 2 2 2 4s0 4 3 4M16 4c3 0 3 2 3 4s1 3 2 4c-1 1-2 2-2 4s0 4-3 4" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/><path d="M10 12h4" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_gxt_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """GXT text - letters A a"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <path d="M2 20L7 4l5 16M4 14h6" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round" stroke-linejoin="round"/><path d="M21 20v-6a3 3 0 0 0-6 0M21 17c0 2-1.5 3-3 3s-3-1-3-2.5 1.5-2.5 6-2.5" stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_menu_edit_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Menu editor - menu panel with lines"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="3" y="3" width="18" height="18" rx="2" stroke="currentColor" stroke-width="2" fill="none"/><path d="M7 8h10M7 12h10M7 16h6" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_tba_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """TBA / Not Yet Implemented — dashed box with question mark"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Dashed border box -->
        <rect x="3" y="3" width="18" height="18" rx="3"
              stroke="currentColor" stroke-width="1.8" fill="none"
              stroke-dasharray="3 2" opacity="0.55"/>
        <!-- Question mark -->
        <path d="M9.5 9.5a2.5 2.5 0 0 1 5 0c0 1.5-2.5 2-2.5 3.5"
              stroke="currentColor" stroke-width="2.2" fill="none"
              stroke-linecap="round"/>
        <circle cx="12" cy="17" r="1.2" fill="currentColor" opacity="0.7"/>
    </svg>''', size, color, bg_color)


def get_dat_browser_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 2
    """DAT Browser - table with DAT letters over it"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="3" y="4" width="18" height="16" rx="2" stroke="currentColor" stroke-width="2" fill="none" opacity="0.55"/>
        <line x1="3" y1="9" x2="21" y2="9" stroke="currentColor" stroke-width="2" opacity="0.55"/>
        <line x1="3" y1="15" x2="21" y2="15" stroke="currentColor" stroke-width="1.2" opacity="0.4"/>
        <text x="12" y="17" text-anchor="middle" font-family="DejaVu Sans, Arial, sans-serif" font-size="9.5" font-weight="bold" fill="currentColor" stroke="none">DAT</text>
    </svg>''', size, color, bg_color)


def get_ide_editor_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """IDE Editor — code file with tag brackets"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Document -->
        <path d="M6 3h8l5 5v13a1 1 0 0 1-1 1H6a1 1 0 0 1-1-1V4a1 1 0 0 1 1-1z"
              stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
        <!-- Fold corner -->
        <path d="M14 3v5h5" stroke="currentColor" stroke-width="1.8"
              fill="none" stroke-linecap="round"/>
        <!-- Code brackets  < > -->
        <path d="M9 11l-2.5 2.5 2.5 2.5" stroke="currentColor" stroke-width="2"
              fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <path d="M15 11l2.5 2.5-2.5 2.5" stroke="currentColor" stroke-width="2"
              fill="none" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>''', size, color, bg_color)


#                                                                              
#  DP5 Workshop icons — paint editor suite
#                                                                              

def get_dp5_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 5
    """DP5 Workshop - classic artist's palette (clean oval with a
    thumb-hole) plus three primary-colour paint dabs and a single
    paintbrush crossing diagonally. Simplified from the previous design,
    which used a complex bezier palette outline plus a separately
    angled brush handle that read as cluttered at small icon sizes -
    this uses fewer, cleaner shapes for a more recognisable silhouette."""
    svg = '''<svg viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
        <defs>
            <linearGradient id="dp5PaletteWood" x1="0" y1="0" x2="1" y2="1">
                <stop offset="0" stop-color="#d8a860"/>
                <stop offset="1" stop-color="#a8763a"/>
            </linearGradient>
        </defs>
        <!-- Palette body: clean oval with a thumb-hole cutout -->
        <path fill-rule="evenodd" clip-rule="evenodd"
            d="M24 5C12.4 5 3 13.5 3 24s9.4 19 21 19c3.3 0 6-2.4 6-5.4
               0-1.4-.6-2.6-1.5-3.6-.6-.7-.9-1.5-.9-2.4 0-2 1.7-3.6 3.8-3.6H33
               c6.6 0 12-4.8 12-10.7C45 10.9 35.6 5 24 5z
               M9 26a3 3 0 1 1 0-6 3 3 0 0 1 0 6z"
            fill="url(#dp5PaletteWood)" stroke="#7a5228" stroke-width="1"/>
        <!-- Paint dabs -->
        <circle cx="15" cy="15" r="4.2" fill="#e05050" stroke="#fff" stroke-width="1"/>
        <circle cx="26" cy="12" r="4.2" fill="#4a90d8" stroke="#fff" stroke-width="1"/>
        <circle cx="35" cy="17" r="4.2" fill="#f0c840" stroke="#fff" stroke-width="1"/>
        <!-- Paintbrush crossing diagonally -->
        <rect x="26" y="27" width="4.2" height="16" rx="1.5"
            transform="rotate(35 28.1 35)" fill="#e8c878" stroke="#8a6b2e" stroke-width="0.8"/>
        <rect x="24.5" y="24.5" width="7.2" height="5" rx="1"
            transform="rotate(35 28.1 27)" fill="#b9bec6" stroke="#7d828a" stroke-width="0.6"/>
        <ellipse cx="30.5" cy="21.5" rx="3.6" ry="2.4"
            transform="rotate(35 30.5 21.5)" fill="#3868b8" stroke="#284888" stroke-width="0.8"/>
    </svg>'''
    px = QPixmap(size, size)
    px.fill(Qt.GlobalColor.transparent)
    renderer = QSvgRenderer(svg.encode())
    from PyQt6.QtGui import QPainter
    p = QPainter(px)
    renderer.render(p)
    p.end()
    return QIcon(px)


# Attach as static method on SVGIconFactory for consistency
SVGIconFactory.dp5_workshop_icon = staticmethod(get_dp5_workshop_icon)


def get_clear_canvas_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Clear canvas — bold X on a canvas rectangle"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Canvas rectangle -->
        <rect x="3" y="4" width="18" height="16" rx="2"
              stroke="currentColor" stroke-width="2" fill="none"/>
        <!-- Bold X -->
        <line x1="8" y1="9"  x2="16" y2="15" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
        <line x1="16" y1="9" x2="8"  y2="15" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"/>
    </svg>''', size, color, bg_color)


def get_brushes_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Brush manager — three brushes of different sizes"""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <!-- Brush 1 — thick -->
        <rect x="3" y="3" width="5" height="12" rx="2.5" fill="currentColor"/>
        <rect x="4" y="15" width="3" height="4" rx="1" fill="currentColor"/>
        <!-- Brush 2 — medium -->
        <rect x="10" y="5" width="4" height="10" rx="2" fill="currentColor"/>
        <rect x="11" y="15" width="2" height="4" rx="1" fill="currentColor"/>
        <!-- Brush 3 — fine -->
        <rect x="17" y="7" width="3" height="8" rx="1.5" fill="currentColor"/>
        <rect x="17.5" y="15" width="2" height="5" rx="1" fill="currentColor"/>
    </svg>''', size, color, bg_color)


SVGIconFactory.get_clear_canvas_icon = staticmethod(get_clear_canvas_icon)
SVGIconFactory.get_brushes_icon      = staticmethod(get_brushes_icon)


def get_fit_grid_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Fit grid — arrows pointing inward to a grid rectangle."""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <rect x="6" y="6" width="8" height="8" fill="none" stroke="{c}" stroke-width="1.3"/>
      <line x1="7" y1="7" x2="9.5" y2="9.5"   stroke="{c}" stroke-width="1.3" stroke-linecap="round"/>
      <line x1="13" y1="7" x2="10.5" y2="9.5"  stroke="{c}" stroke-width="1.3" stroke-linecap="round"/>
      <line x1="7" y1="13" x2="9.5" y2="10.5"  stroke="{c}" stroke-width="1.3" stroke-linecap="round"/>
      <line x1="13" y1="13" x2="10.5" y2="10.5" stroke="{c}" stroke-width="1.3" stroke-linecap="round"/>
      <polyline points="2,5 2,2 5,2"   fill="none" stroke="{c}" stroke-width="1.3" stroke-linecap="round" stroke-linejoin="round"/>
      <polyline points="15,2 18,2 18,5" fill="none" stroke="{c}" stroke-width="1.3" stroke-linecap="round" stroke-linejoin="round"/>
      <polyline points="2,15 2,18 5,18" fill="none" stroke="{c}" stroke-width="1.3" stroke-linecap="round" stroke-linejoin="round"/>
      <polyline points="15,18 18,18 18,15" fill="none" stroke="{c}" stroke-width="1.3" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.fit_grid_icon = staticmethod(get_fit_grid_icon)


def get_list_view_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """List view — 3 horizontal rows, for "Show as List" style menu
    actions (Sep 5 2026)"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <rect x="2" y="3" width="16" height="3.2" fill="{c}"/>
      <rect x="2" y="8.4" width="16" height="3.2" fill="{c}"/>
      <rect x="2" y="13.8" width="16" height="3.2" fill="{c}"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.list_view_icon = staticmethod(get_list_view_icon)


def get_asset_checker_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Asset Checker - a checkmark over 3 small rows, for the new
    IMG/COL/IDE cross-reference feature (Sep 5 2026)"""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <rect x="1" y="2.5" width="11" height="2.4" fill="{c}" opacity="0.55"/>
      <rect x="1" y="8.8" width="11" height="2.4" fill="{c}" opacity="0.55"/>
      <rect x="1" y="15.1" width="11" height="2.4" fill="{c}" opacity="0.55"/>
      <polyline points="9,15 13,19 19,5" fill="none" stroke="{c}"
        stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.asset_checker_icon = staticmethod(get_asset_checker_icon)


def get_quad_view_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Quad view — 4 separate panes (Top/Front/Side/Perspective split),
    like 3ds Max's viewport-configuration icon. Distinct from fit_grid_icon
    (which means 'zoom to fit'), this means 'split into 4 viewports'."""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <rect x="2"  y="2"  width="7" height="7" fill="none" stroke="{c}" stroke-width="1.4"/>
      <rect x="11" y="2"  width="7" height="7" fill="none" stroke="{c}" stroke-width="1.4"/>
      <rect x="2"  y="11" width="7" height="7" fill="none" stroke="{c}" stroke-width="1.4"/>
      <rect x="11" y="11" width="7" height="7" fill="none" stroke="{c}" stroke-width="1.4"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.quad_view_icon = staticmethod(get_quad_view_icon)


def get_locate_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Locate/jump to selected — crosshair with centre dot."""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <circle cx="10" cy="10" r="5.5" fill="none" stroke="{c}" stroke-width="1.4"/>
      <circle cx="10" cy="10" r="1.5" fill="{c}"/>
      <line x1="10" y1="1"  x2="10" y2="4.5" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>
      <line x1="10" y1="15.5" x2="10" y2="19" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>
      <line x1="1"  y1="10" x2="4.5" y2="10" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>
      <line x1="15.5" y1="10" x2="19" y2="10" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.locate_icon = staticmethod(get_locate_icon)


def get_line_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Diagonal line from top-left to bottom-right."""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <line x1="3" y1="3" x2="17" y2="17" stroke="{c}" stroke-width="2.2"
            stroke-linecap="round"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.line_icon = staticmethod(get_line_icon)


def get_rect_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Rect outline — empty square."""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <rect x="3" y="3" width="14" height="14" fill="none"
            stroke="{c}" stroke-width="2" rx="1"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.rect_icon = staticmethod(get_rect_icon)


def get_rect_fill_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Filled rect — solid square."""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <rect x="3" y="3" width="14" height="14" fill="{c}" rx="1"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.rect_fill_icon = staticmethod(get_rect_fill_icon)


def get_scissors_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Scissors — cut tool."""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <!-- Left blade -->
      <circle cx="5" cy="15" r="2.5" fill="none" stroke="{c}" stroke-width="1.5"/>
      <!-- Right blade -->
      <circle cx="9" cy="15" r="2.5" fill="none" stroke="{c}" stroke-width="1.5"/>
      <!-- Left arm -->
      <line x1="7" y1="13.5" x2="16" y2="3" stroke="{c}" stroke-width="1.8"
            stroke-linecap="round"/>
      <!-- Right arm -->
      <line x1="11" y1="13.5" x2="16" y2="3" stroke="{c}" stroke-width="1.8"
            stroke-linecap="round"/>
      <!-- Cross point -->
      <circle cx="13.5" cy="8" r="1" fill="{c}"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.scissors_icon = staticmethod(get_scissors_icon)


def get_paste_brush_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Paste brush — clipboard with brush tip."""
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = f'''<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">
      <!-- Clipboard body -->
      <rect x="4" y="5" width="10" height="12" rx="1" fill="none"
            stroke="{c}" stroke-width="1.5"/>
      <!-- Clipboard clip -->
      <rect x="7" y="3" width="6" height="3" rx="1" fill="none"
            stroke="{c}" stroke-width="1.2"/>
      <!-- Brush handle -->
      <line x1="14" y1="13" x2="18" y2="17" stroke="{c}" stroke-width="2"
            stroke-linecap="round"/>
      <!-- Brush tip -->
      <circle cx="18" cy="17" r="1.5" fill="{c}"/>
    </svg>'''
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)

SVGIconFactory.paste_brush_icon = staticmethod(get_paste_brush_icon)


def get_spray_icon(size=20, color=None):  #vers 2
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = (
        '<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">'
        # can body — tall rounded rect left side
        f'<rect x="2" y="6" width="7" height="11" rx="1.5" fill="none" stroke="{c}" stroke-width="1.5"/>'
        # button on top of can
        f'<rect x="3.5" y="4" width="4" height="2.5" rx="1" fill="{c}"/>'
        # nozzle pointing right
        f'<rect x="9" y="9.5" width="3.5" height="1.8" rx="0.7" fill="{c}"/>'
        # spray dots — 3 rows fanning out right
        f'<circle cx="14" cy="7.5" r="1" fill="{c}"/>'
        f'<circle cx="14" cy="10.5" r="1" fill="{c}"/>'
        f'<circle cx="14" cy="13.5" r="1" fill="{c}"/>'
        f'<circle cx="17" cy="6" r="0.8" fill="{c}" opacity="0.7"/>'
        f'<circle cx="17" cy="10.5" r="0.8" fill="{c}" opacity="0.7"/>'
        f'<circle cx="17" cy="15" r="0.8" fill="{c}" opacity="0.7"/>'
        '</svg>'
    )
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)
SVGIconFactory.spray_icon = staticmethod(get_spray_icon)


def get_clone_stamp_icon(size=20, color=None):  #vers 1
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = (
        '<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">'
        f'<rect x="3" y="13" width="14" height="4" rx="1.2" fill="{c}"/>'
        f'<rect x="6" y="9" width="8" height="4" rx="0.8" fill="none" stroke="{c}" stroke-width="1.3"/>'
        f'<rect x="8.5" y="3" width="3" height="6" rx="1" fill="{c}"/>'
        f'<rect x="7" y="3" width="6" height="2" rx="1" fill="{c}"/>'
        '</svg>'
    )
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)
SVGIconFactory.clone_stamp_icon = staticmethod(get_clone_stamp_icon)


def get_brighten_icon(size=20, color=None):  #vers 1
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = (
        '<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">'
        f'<circle cx="10" cy="10" r="4" fill="none" stroke="{c}" stroke-width="1.5"/>'
        f'<line x1="10" y1="2" x2="10" y2="4.5" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>'
        f'<line x1="10" y1="15.5" x2="10" y2="18" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>'
        f'<line x1="2" y1="10" x2="4.5" y2="10" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>'
        f'<line x1="15.5" y1="10" x2="18" y2="10" stroke="{c}" stroke-width="1.4" stroke-linecap="round"/>'
        f'<line x1="4.5" y1="4.5" x2="6" y2="6" stroke="{c}" stroke-width="1.2" stroke-linecap="round"/>'
        f'<line x1="14" y1="6" x2="15.5" y2="4.5" stroke="{c}" stroke-width="1.2" stroke-linecap="round"/>'
        f'<line x1="4.5" y1="15.5" x2="6" y2="14" stroke="{c}" stroke-width="1.2" stroke-linecap="round"/>'
        f'<line x1="14" y1="14" x2="15.5" y2="15.5" stroke="{c}" stroke-width="1.2" stroke-linecap="round"/>'
        f'<line x1="10" y1="7.5" x2="10" y2="12.5" stroke="{c}" stroke-width="1.6" stroke-linecap="round"/>'
        f'<line x1="7.5" y1="10" x2="12.5" y2="10" stroke="{c}" stroke-width="1.6" stroke-linecap="round"/>'
        '</svg>'
    )
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)
SVGIconFactory.brighten_icon = staticmethod(get_brighten_icon)


def get_darken_icon(size=20, color=None):  #vers 2
    """Darken brush — crescent moon + minus, drawn with QPainter (no SVG path issues)."""
    from PyQt6.QtGui import (QIcon, QPixmap, QPainter, QPen, QBrush,
                              QColor, QPainterPath)
    from PyQt6.QtCore import Qt, QRectF
    col = QColor(color or '#ffffff')
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    p = QPainter(px)
    p.setRenderHint(QPainter.RenderHint.Antialiasing)
    s = size / 20.0
    # Crescent: big circle minus offset smaller circle
    big    = QPainterPath(); big.addEllipse(QRectF(2*s, 2*s, 13*s, 13*s))
    cutout = QPainterPath(); cutout.addEllipse(QRectF(5*s, 2*s, 11*s, 11*s))
    crescent = big.subtracted(cutout)
    p.setPen(Qt.PenStyle.NoPen)
    p.setBrush(QBrush(col))
    p.drawPath(crescent)
    # Minus sign below
    pen = QPen(col, 1.7*s); pen.setCapStyle(Qt.PenCapStyle.RoundCap)
    p.setPen(pen)
    p.drawLine(int(5*s), int(17*s), int(15*s), int(17*s))
    p.end()
    return QIcon(px)
SVGIconFactory.darken_icon = staticmethod(get_darken_icon)


def get_checker_fill_icon(size=20, color=None):  #vers 1
    from PyQt6.QtGui import QIcon, QPixmap, QPainter
    from PyQt6.QtCore import Qt
    from PyQt6.QtSvg import QSvgRenderer
    c = color or '#ffffff'
    svg = (
        '<svg viewBox="0 0 20 20" xmlns="http://www.w3.org/2000/svg">'
        f'<rect x="2" y="2" width="16" height="16" rx="1.5" fill="none" stroke="{c}" stroke-width="1.2"/>'
        f'<rect x="3" y="3" width="4" height="4" fill="{c}"/>'
        f'<rect x="11" y="3" width="4" height="4" fill="{c}"/>'
        f'<rect x="7" y="7" width="4" height="4" fill="{c}"/>'
        f'<rect x="3" y="11" width="4" height="4" fill="{c}"/>'
        f'<rect x="11" y="11" width="4" height="4" fill="{c}"/>'
        f'<rect x="7" y="15" width="4" height="2" fill="{c}"/>'
        f'<rect x="15" y="7" width="2" height="4" fill="{c}"/>'
        '</svg>'
    )
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    r = QSvgRenderer(svg.encode()); p = QPainter(px); r.render(p); p.end()
    return QIcon(px)
SVGIconFactory.checker_fill_icon = staticmethod(get_checker_fill_icon)


def get_upscale_icon(size=20, color=None):  #vers 2
    """Upscale — small dotted square top-left, arrow, large solid square bottom-right."""
    from PyQt6.QtGui import (QIcon, QPixmap, QPainter, QPen, QBrush,
                              QColor, QPainterPath)
    from PyQt6.QtCore import Qt, QRectF, QPointF
    col = QColor(color or '#ffffff')
    px = QPixmap(size, size); px.fill(Qt.GlobalColor.transparent)
    p = QPainter(px)
    p.setRenderHint(QPainter.RenderHint.Antialiasing)
    s = size / 20.0
    # Small dotted square — top left, 7x7
    pen = QPen(col, 1.6*s); pen.setStyle(Qt.PenStyle.DashLine)
    pen.setDashPattern([2.0, 1.5])
    p.setPen(pen); p.setBrush(Qt.BrushStyle.NoBrush)
    p.drawRoundedRect(QRectF(1.5*s, 1.5*s, 7*s, 7*s), 1*s, 1*s)
    # Diagonal arrow from small to large
    pen2 = QPen(col, 1.5*s); pen2.setCapStyle(Qt.PenCapStyle.RoundCap)
    p.setPen(pen2)
    p.drawLine(QPointF(9.5*s, 9.5*s), QPointF(11.5*s, 11.5*s))
    # Arrowhead
    arr = QPainterPath()
    arr.moveTo(9.5*s, 12.5*s); arr.lineTo(11.5*s, 11.5*s); arr.lineTo(12.5*s, 9.5*s)
    p.drawPath(arr)
    # Large solid square — bottom right, 9x9
    p.setPen(Qt.PenStyle.NoPen); p.setBrush(QBrush(col))
    p.drawRoundedRect(QRectF(10.5*s, 10.5*s, 8*s, 8*s), 1.2*s, 1.2*s)
    p.end()
    return QIcon(px)
SVGIconFactory.upscale_icon = staticmethod(get_upscale_icon)


def get_radar_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Radar Workshop — circular radar sweep with map tiles grid."""
    svg = '''<svg viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
        <!-- Dark radar background circle -->
        <circle cx="24" cy="24" r="22" fill="#0a1628" stroke="#1a3a5c" stroke-width="1.5"/>
        <!-- Grid lines (map tiles) -->
        <line x1="8"  y1="16" x2="40" y2="16" stroke="#1a4a2e" stroke-width="0.8" opacity="0.7"/>
        <line x1="8"  y1="24" x2="40" y2="24" stroke="#1a4a2e" stroke-width="0.8" opacity="0.7"/>
        <line x1="8"  y1="32" x2="40" y2="32" stroke="#1a4a2e" stroke-width="0.8" opacity="0.7"/>
        <line x1="16" y1="8"  x2="16" y2="40" stroke="#1a4a2e" stroke-width="0.8" opacity="0.7"/>
        <line x1="24" y1="8"  x2="24" y2="40" stroke="#1a4a2e" stroke-width="0.8" opacity="0.7"/>
        <line x1="32" y1="8"  x2="32" y2="40" stroke="#1a4a2e" stroke-width="0.8" opacity="0.7"/>
        <!-- Radar sweep -->
        <path d="M24 24 L24 4 A20 20 0 0 1 40 30 Z" fill="#00ff44" opacity="0.25"/>
        <!-- Radar crosshairs -->
        <circle cx="24" cy="24" r="20" fill="none" stroke="#00aa33" stroke-width="0.8" opacity="0.5"/>
        <circle cx="24" cy="24" r="13" fill="none" stroke="#00aa33" stroke-width="0.8" opacity="0.5"/>
        <circle cx="24" cy="24" r="7"  fill="none" stroke="#00aa33" stroke-width="0.8" opacity="0.5"/>
        <line x1="4"  y1="24" x2="44" y2="24" stroke="#00aa33" stroke-width="0.6" opacity="0.4"/>
        <line x1="24" y1="4"  x2="24" y2="44" stroke="#00aa33" stroke-width="0.6" opacity="0.4"/>
        <!-- Sweep line -->
        <line x1="24" y1="24" x2="40" y2="10" stroke="#00ff44" stroke-width="1.5" opacity="0.9"/>
        <!-- Centre dot -->
        <circle cx="24" cy="24" r="2.5" fill="#00ff44"/>
        <!-- Blip -->
        <circle cx="32" cy="14" r="2" fill="#00ff44" opacity="0.9"/>
        <circle cx="18" cy="30" r="1.5" fill="#00ff44" opacity="0.6"/>
    </svg>'''
    px = QPixmap(size, size)
    px.fill(Qt.GlobalColor.transparent)
    renderer = QSvgRenderer(svg.encode())
    from PyQt6.QtGui import QPainter
    p = QPainter(px)
    renderer.render(p)
    p.end()
    return QIcon(px)


def get_water_workshop_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """Water Workshop — water waves with level indicator."""
    svg = '''<svg viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
        <!-- Background -->
        <rect x="2" y="2" width="44" height="44" rx="6" fill="#0a2a3a" stroke="#1a4a5c" stroke-width="1.5"/>
        <!-- Water body -->
        <rect x="4" y="26" width="40" height="18" rx="2" fill="#1a6a9a" opacity="0.8"/>
        <!-- Wave top -->
        <path d="M4 26 Q10 22 16 26 Q22 30 28 26 Q34 22 40 26 Q43 28 44 26 L44 28 Q41 30 38 28 Q32 24 26 28 Q20 32 14 28 Q8 24 4 28 Z" fill="#2a8abb"/>
        <!-- Second wave -->
        <path d="M4 32 Q11 28 18 32 Q25 36 32 32 Q38 28 44 32 L44 34 Q37 30 30 34 Q23 38 16 34 Q9 30 4 34 Z" fill="#3a9acc" opacity="0.7"/>
        <!-- Water level lines -->
        <line x1="6"  y1="20" x2="42" y2="20" stroke="#2a8abb" stroke-width="1" stroke-dasharray="3,2" opacity="0.5"/>
        <line x1="6"  y1="14" x2="42" y2="14" stroke="#2a8abb" stroke-width="1" stroke-dasharray="3,2" opacity="0.3"/>
        <!-- Level indicator on right -->
        <rect x="38" y="8" width="4" height="32" rx="2" fill="#0a2a3a" stroke="#2a5a7a" stroke-width="1"/>
        <rect x="38" y="26" width="4" height="14" rx="2" fill="#2a8abb"/>
        <!-- Droplet -->
        <path d="M12 6 Q12 4 14 8 Q16 12 14 14 Q12 16 10 14 Q8 12 10 8 Q11 5 12 6Z" fill="#4ab8dd"/>
        <!-- Number label -->
        <text x="20" y="11" font-family="Arial" font-size="7" fill="#4ab8dd" font-weight="bold">H2O</text>
    </svg>'''
    px = QPixmap(size, size)
    px.fill(Qt.GlobalColor.transparent)
    renderer = QSvgRenderer(svg.encode())
    from PyQt6.QtGui import QPainter
    p = QPainter(px)
    renderer.render(p)
    p.end()
    return QIcon(px)


def list_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
    """List view — three horizontal lines."""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <line x1="3" y1="6"  x2="21" y2="6"  stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="3" y1="12" x2="21" y2="12" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="3" y1="18" x2="21" y2="18" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
    </svg>''', size, color)


def grid_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
    """Grid/thumbnail view — 2x2 squares."""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <rect x="3"  y="3"  width="8" height="8" rx="1"
              stroke="currentColor" stroke-width="1.8" fill="currentColor" fill-opacity="0.2"/>
        <rect x="13" y="3"  width="8" height="8" rx="1"
              stroke="currentColor" stroke-width="1.8" fill="currentColor" fill-opacity="0.2"/>
        <rect x="3"  y="13" width="8" height="8" rx="1"
              stroke="currentColor" stroke-width="1.8" fill="currentColor" fill-opacity="0.2"/>
        <rect x="13" y="13" width="8" height="8" rx="1"
              stroke="currentColor" stroke-width="1.8" fill="currentColor" fill-opacity="0.2"/>
    </svg>''', size, color)


def model_workshop_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 2
    """Model Workshop - wireframe M: front face, depth edges, vertex dots."""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <g stroke="currentColor" stroke-width="1" fill="none" stroke-dasharray="1.5,1.2" opacity="0.75">
            <polyline points="9,17 9,3 15,11 21,3 21,17"/><line x1="3" y1="21" x2="9" y2="17"/><line x1="3" y1="7" x2="9" y2="3"/><line x1="9" y1="15" x2="15" y2="11"/><line x1="15" y1="7" x2="21" y2="3"/><line x1="15" y1="21" x2="21" y2="17"/>
        </g>
        <polyline points="3,21 3,7 9,15 15,7 15,21" stroke="currentColor" stroke-width="1.9" fill="none"
                  stroke-linejoin="round" stroke-linecap="round"/>
        <circle cx="3" cy="21" r="1.3" fill="currentColor"/><circle cx="3" cy="7" r="1.3" fill="currentColor"/><circle cx="9" cy="15" r="1.3" fill="currentColor"/><circle cx="15" cy="7" r="1.3" fill="currentColor"/><circle cx="15" cy="21" r="1.3" fill="currentColor"/>
    </svg>''', size, color)


def light_preset_top_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
    """Light preset: top-down sun with downward ray."""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <circle cx="12" cy="7" r="3" stroke="currentColor" stroke-width="1.8" fill="currentColor" fill-opacity="0.2"/>
        <line x1="12" y1="1.5" x2="12" y2="4" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        <line x1="17.5" y1="3.5" x2="16" y2="5" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <line x1="6.5"  y1="3.5" x2="8"  y2="5" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <line x1="3" y1="19" x2="21" y2="19" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="12" y1="10" x2="12" y2="19" stroke="currentColor" stroke-width="1.4" stroke-dasharray="2,1.5"/>
    </svg>''', size, color)


def light_preset_gta_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
    """Light preset: 45-degree GTA default angle."""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <circle cx="5" cy="5" r="2.5" stroke="currentColor" stroke-width="1.6" fill="currentColor" fill-opacity="0.2"/>
        <line x1="5"   y1="1"   x2="5"   y2="2.5" stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
        <line x1="1.5" y1="2"   x2="2.8" y2="3.3" stroke="currentColor" stroke-width="1.2" stroke-linecap="round"/>
        <line x1="8.5" y1="2"   x2="7.2" y2="3.3" stroke="currentColor" stroke-width="1.2" stroke-linecap="round"/>
        <line x1="7"   y1="7"   x2="21"  y2="21"  stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-dasharray="3,2"/>
    </svg>''', size, color)


def light_preset_side_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
    """Light preset: side (east) angle."""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <circle cx="20" cy="12" r="3" stroke="currentColor" stroke-width="1.8" fill="currentColor" fill-opacity="0.2"/>
        <line x1="21" y1="7"  x2="18.5" y2="7"  stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <line x1="21" y1="17" x2="18.5" y2="17" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/>
        <line x1="17" y1="12" x2="3"    y2="12" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-dasharray="3,2"/>
    </svg>''', size, color)


def light_preset_sunset_icon(size: int = 20, color: str = None) -> 'QIcon': #vers 1
    """Light preset: low-angle sunset."""
    return SVGIconFactory._create_icon('''<svg viewBox="0 0 24 24" xmlns="http://www.w3.org/2000/svg">
        <line x1="3" y1="16" x2="21" y2="16" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>
        <path d="M5.5 16 A6.5 6.5 0 0 1 18.5 16" stroke="currentColor" stroke-width="1.8" fill="none"/>
        <line x1="12"  y1="8.5"  x2="12"  y2="7"  stroke="currentColor" stroke-width="1.5" stroke-linecap="round"/>
        <line x1="7"   y1="11"   x2="5.5" y2="9.5" stroke="currentColor" stroke-width="1.3" stroke-linecap="round"/>
        <line x1="17"  y1="11"   x2="18.5" y2="9.5" stroke="currentColor" stroke-width="1.3" stroke-linecap="round"/>
    </svg>''', size, color)



# Attach as static methods on SVGIconFactory
SVGIconFactory.list_icon              = staticmethod(list_icon)
SVGIconFactory.grid_icon              = staticmethod(grid_icon)
SVGIconFactory.model_workshop_icon    = staticmethod(model_workshop_icon)
SVGIconFactory.light_preset_top_icon    = staticmethod(light_preset_top_icon)
SVGIconFactory.light_preset_gta_icon    = staticmethod(light_preset_gta_icon)
SVGIconFactory.light_preset_side_icon   = staticmethod(light_preset_side_icon)
SVGIconFactory.light_preset_sunset_icon = staticmethod(light_preset_sunset_icon)
SVGIconFactory.radar_workshop_icon    = staticmethod(get_radar_workshop_icon)
SVGIconFactory.water_workshop_icon    = staticmethod(get_water_workshop_icon)
SVGIconFactory.timecyc_workshop_icon  = staticmethod(get_timecyc_workshop_icon)
SVGIconFactory.get_timecyc_workshop_icon = staticmethod(get_timecyc_workshop_icon)
SVGIconFactory.hex_workshop_icon      = staticmethod(get_hex_workshop_icon)
SVGIconFactory.get_hex_workshop_icon  = staticmethod(get_hex_workshop_icon)


def get_cull_zone_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Cull zones - a 3D box outline (cull zones hide geometry when
    the camera is outside them)."""
    svg_data = '''<svg viewBox="0 0 24 24">
        <path d="M12 2 3 7v10l9 5 9-5V7z"
            stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/>
        <path d="M3 7l9 5 9-5M12 12v10"
            stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/>
    </svg>'''
    return SVGIconFactory._create_icon(svg_data, size, color)

def get_zone_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Zones - a dashed boundary rectangle (gameplay/audio/info
    region markers)."""
    svg_data = '''<svg viewBox="0 0 24 24">
        <rect x="3" y="4" width="18" height="16" rx="2"
            stroke="currentColor" stroke-width="2" fill="none" stroke-dasharray="3 3"/>
        <circle cx="12" cy="12" r="2.5" stroke="currentColor" stroke-width="2" fill="none"/>
    </svg>'''
    return SVGIconFactory._create_icon(svg_data, size, color)

def get_occlusion_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Occlusion boxes - an eye with a slash through it (blocks
    rendering of things behind it)."""
    svg_data = '''<svg viewBox="0 0 24 24">
        <path d="M2 12s3.5-6 10-6 10 6 10 6-3.5 6-10 6-10-6-10-6z"
            stroke="currentColor" stroke-width="2" fill="none" stroke-linejoin="round"/>
        <circle cx="12" cy="12" r="3" stroke="currentColor" stroke-width="2" fill="none"/>
        <line x1="3" y1="21" x2="21" y2="3" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
    </svg>'''
    return SVGIconFactory._create_icon(svg_data, size, color)

def get_paths_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Vehicle/ped paths - a winding line with node dots along it."""
    svg_data = '''<svg viewBox="0 0 24 24">
        <path d="M3 20c4-1 4-7 8-8s5 6 10 5"
            stroke="currentColor" stroke-width="2" fill="none" stroke-linecap="round"/>
        <circle cx="3" cy="20" r="2" fill="currentColor"/>
        <circle cx="11" cy="12" r="2" fill="currentColor"/>
        <circle cx="21" cy="17" r="2" fill="currentColor"/>
    </svg>'''
    return SVGIconFactory._create_icon(svg_data, size, color)

def get_tracks_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Train tracks - parallel rails with cross-ties."""
    svg_data = '''<svg viewBox="0 0 24 24">
        <line x1="4" y1="3" x2="4" y2="21" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="20" y1="3" x2="20" y2="21" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="2" y1="6" x2="22" y2="6" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="2" y1="12" x2="22" y2="12" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="2" y1="18" x2="22" y2="18" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
    </svg>'''
    return SVGIconFactory._create_icon(svg_data, size, color)

def get_tcyc_toggle_icon(size: int = 24, color: str = None) -> QIcon: #vers 1
    """Timecyc - a sun/moon day-night split circle (distinct from the
    existing get_timecyc_workshop_icon app-launcher brand icon)."""
    svg_data = '''<svg viewBox="0 0 24 24">
        <circle cx="12" cy="12" r="9" stroke="currentColor" stroke-width="2" fill="none"/>
        <path d="M12 3a9 9 0 010 18z" fill="currentColor"/>
        <line x1="12" y1="1" x2="12" y2="3" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
        <line x1="12" y1="21" x2="12" y2="23" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
    </svg>'''
    return SVGIconFactory._create_icon(svg_data, size, color)


def redo_icon(size: int = 20, color: str = None) -> QIcon: #vers 1
    """Redo - mirror of undo_icon (curved arrow pointing right)."""
    svg_data = '''<svg viewBox="0 0 24 24">
        <path d="M15 10 L15 6 L22 10 L15 14 L15 10 Z" fill="currentColor"/>
        <path d="M15 10 H8 C5.8 10 4 11.8 4 14 C4 16.2 5.8 18 8 18 H12"
            stroke="currentColor" stroke-width="2.5" stroke-linecap="round"
            stroke-linejoin="round" fill="none"/>
    </svg>'''
    return SVGIconFactory._create_icon(svg_data, size, color)


SVGIconFactory.redo_icon            = staticmethod(redo_icon)
SVGIconFactory.get_cull_zone_icon   = staticmethod(get_cull_zone_icon)
SVGIconFactory.get_zone_icon        = staticmethod(get_zone_icon)
SVGIconFactory.get_pin_icon         = staticmethod(get_pin_icon)
SVGIconFactory.get_occlusion_icon   = staticmethod(get_occlusion_icon)
SVGIconFactory.get_paths_icon       = staticmethod(get_paths_icon)
SVGIconFactory.get_tracks_icon      = staticmethod(get_tracks_icon)
SVGIconFactory.get_tcyc_toggle_icon = staticmethod(get_tcyc_toggle_icon)

def get_rw_configurator_icon(size: int = 24, color: str = None, bg_color: str = None) -> QIcon: #vers 1
    """RW CoreFramework Configurator — circuit board with RW badge and patch wrench."""
    svg = '''<svg viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg">
        <!-- Dark background -->
        <rect width="48" height="48" rx="8" fill="#0d1117"/>
        <!-- Circuit board traces -->
        <line x1="4"  y1="12" x2="18" y2="12" stroke="#1a4a7a" stroke-width="1.2" opacity="0.8"/>
        <line x1="18" y1="12" x2="18" y2="20" stroke="#1a4a7a" stroke-width="1.2" opacity="0.8"/>
        <line x1="30" y1="12" x2="44" y2="12" stroke="#1a4a7a" stroke-width="1.2" opacity="0.8"/>
        <line x1="30" y1="12" x2="30" y2="20" stroke="#1a4a7a" stroke-width="1.2" opacity="0.8"/>
        <line x1="4"  y1="36" x2="18" y2="36" stroke="#1a4a7a" stroke-width="1.2" opacity="0.8"/>
        <line x1="18" y1="36" x2="18" y2="28" stroke="#1a4a7a" stroke-width="1.2" opacity="0.8"/>
        <line x1="30" y1="36" x2="44" y2="36" stroke="#1a4a7a" stroke-width="1.2" opacity="0.8"/>
        <line x1="30" y1="36" x2="30" y2="28" stroke="#1a4a7a" stroke-width="1.2" opacity="0.8"/>
        <!-- Circuit nodes -->
        <circle cx="4"  cy="12" r="1.8" fill="#2a6aaa" opacity="0.9"/>
        <circle cx="44" cy="12" r="1.8" fill="#2a6aaa" opacity="0.9"/>
        <circle cx="4"  cy="36" r="1.8" fill="#2a6aaa" opacity="0.9"/>
        <circle cx="44" cy="36" r="1.8" fill="#2a6aaa" opacity="0.9"/>
        <!-- Central chip/badge -->
        <rect x="14" y="16" width="20" height="16" rx="3" fill="#1a2a4a" stroke="#3a6aaa" stroke-width="1.5"/>
        <!-- RW text -->
        <text x="24" y="27" font-family="monospace" font-size="9" font-weight="bold"
              fill="#4a9aff" text-anchor="middle" letter-spacing="-0.5">RW</text>
        <!-- Wrench overlay - patch indicator -->
        <g transform="translate(32,30) rotate(-40)">
            <rect x="-1.5" y="-6" width="3" height="10" rx="1" fill="#ff8c00" opacity="0.9"/>
            <circle cx="0" cy="-6" r="3" fill="none" stroke="#ff8c00" stroke-width="1.5" opacity="0.9"/>
        </g>
        <!-- Accent dots top -->
        <circle cx="18" cy="12" r="1.5" fill="#4a9aff" opacity="0.7"/>
        <circle cx="30" cy="12" r="1.5" fill="#4a9aff" opacity="0.7"/>
        <circle cx="18" cy="36" r="1.5" fill="#4a9aff" opacity="0.7"/>
        <circle cx="30" cy="36" r="1.5" fill="#4a9aff" opacity="0.7"/>
    </svg>'''
    from PyQt6.QtGui import QPixmap, QPainter
    from PyQt6.QtSvg import QSvgRenderer
    from PyQt6.QtCore import Qt
    px = QPixmap(size, size)
    px.fill(Qt.GlobalColor.transparent)
    renderer = QSvgRenderer(svg.encode())
    p = QPainter(px)
    renderer.render(p)
    p.end()
    return QIcon(px)
