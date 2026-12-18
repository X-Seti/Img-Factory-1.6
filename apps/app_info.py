#!/usr/bin/env python3
#this belongs in root /apps/app_info.py - Version: 14
# X-Seti - Feb 24 2026 - IMG Factory 1.6 - App constants
"""
App-wide constants - import from here to avoid circular imports.

Build numbering:  Build <App_release>.<App_file_version>
  App_release      - raised by hand for each release
  App_file_version - the Version: N of imgfactory.py; tests/test_app_build.py checks they match.
"""

App_name  = "Img Factory 1.6"
App_release      = 435                              # raise by hand for each release
App_version_file = "components/Img_Factory/imgfactory.py"   # App_file_version follows this file
App_file_version = 138                             # must match its Version: N (tests/test_app_build.py)
App_build        = f"{App_release}.{App_file_version}"   # e.g. 435.N
App_date         = "October 29 2026"
App_auth  = "X-Seti"

def get_full_build() -> str:
    """Return combined build string e.g. 'Build 369.77'"""
    return f"Build {App_build}"
