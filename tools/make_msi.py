#!/usr/bin/env python3
"""Author the local-install Learning A Book MSI package.

Requires Python <= 3.12 because the standard-library msilib module (used to
write the MSI database and CAB stream) was removed in Python 3.13.

Usage:
    make_msi.py <stage_dir> <output.msi> <version> <manufacturer>
"""

import os
import re
import sys
import uuid
import warnings

warnings.filterwarnings("ignore", category=DeprecationWarning)

try:
    import msilib
    import msilib.schema
    import msilib.sequence
    import msilib.text
except ImportError:
    sys.stderr.write(
        "ERROR: Python 3.12 or older with msilib is required to build MSI.\n"
    )
    sys.exit(1)


PRODUCT_NAME = "Learning A Book"
# Fixed across versions so newer MSI packages can upgrade older installs.
UPGRADE_CODE = "{B2B72326-311D-401E-A263-D6FF2A883783}"


def deterministic_guid(name):
    ns = uuid.UUID(UPGRADE_CODE.strip("{}"))
    return "{" + str(uuid.uuid5(ns, name)).upper() + "}"


def sanitize_short(text):
    return re.sub(r"[^A-Za-z0-9_]", "", text.upper())


def make_short_name(filename, used):
    """Return a valid, unique 8.3 short name for a destination file name."""
    base, ext = os.path.splitext(filename)
    ext3 = sanitize_short(ext[1:])[:3]
    upper = filename.upper()
    ubase, uext = os.path.splitext(upper)
    if (
        ubase
        and len(ubase) <= 8
        and len(uext.lstrip(".")) <= 3
        and re.fullmatch(r"[A-Z0-9_]+", ubase)
        and (not uext or re.fullmatch(r"\.[A-Z0-9_]{1,3}", uext))
        and upper not in used
    ):
        used.add(upper)
        return upper
    prefix = sanitize_short(base)[:6] or "FILE"
    n = 1
    while True:
        candidate = "%s~%d" % (prefix, n)
        if ext3:
            candidate += "." + ext3
        if candidate not in used:
            used.add(candidate)
            return candidate
        n += 1


def collect_components(stage_dir):
    """Group stage files into MSI components keyed by destination directory."""
    def sorted_files(path):
        if not os.path.isdir(path):
            return []
        return sorted(
            f for f in os.listdir(path)
            if os.path.isfile(os.path.join(path, f))
        )

    root_names = sorted_files(stage_dir)
    if "main.exe" not in root_names:
        raise RuntimeError("main.exe not found in stage directory: %s" % stage_dir)

    components = []

    root_files = [os.path.join(stage_dir, f) for f in root_names]
    components.append({
        "id": "MainComponent",
        "directory": "INSTALLDIR",
        "files": root_files,
        "keyfile": "main.exe",
    })

    asset_specs = [
        ("FontsComponent", "FONTSDIR", os.path.join(stage_dir, "assets", "fonts")),
        ("I18nComponent", "I18NDIR", os.path.join(stage_dir, "assets", "i18n")),
        ("IconsComponent", "ICONSDIR", os.path.join(stage_dir, "assets", "icons")),
        ("CaComponent", "CADIR", os.path.join(stage_dir, "assets", "ca")),
    ]
    for comp_id, dir_key, path in asset_specs:
        names = sorted_files(path)
        if names:
            files = [os.path.join(path, n) for n in names]
            components.append({
                "id": comp_id,
                "directory": dir_key,
                "files": files,
                "keyfile": names[0],
            })

    relay_presets = os.path.join(stage_dir, "assets", "relay_presets.json")
    if os.path.isfile(relay_presets):
        components.append({
            "id": "RelayPresetsComponent",
            "directory": "ASSETSDIR",
            "files": [relay_presets],
            "keyfile": "relay_presets.json",
        })

    extra_dirs = []

    # Bogue theme/config asset tree has nested directories (themes/default,
    # themes/common/fonts, ...); add one component per directory so every file
    # is included in the installer with the right destination path.
    bogue_root = os.path.join(stage_dir, "assets", "bogue")
    if os.path.isdir(bogue_root):
        dir_counter = [0]

        def walk_bogue_dir(path, parent_key, name):
            dir_counter[0] += 1
            dir_key = "BOGUEDIR" if dir_counter[0] == 1 else "BOGUED_%03d" % dir_counter[0]
            extra_dirs.append((dir_key, parent_key, name))
            names = sorted_files(path)
            if names:
                components.append({
                    "id": dir_key + "Component",
                    "directory": dir_key,
                    "files": [os.path.join(path, n) for n in names],
                    "keyfile": names[0],
                })
            for sub in sorted(os.listdir(path)):
                full = os.path.join(path, sub)
                if os.path.isdir(full):
                    walk_bogue_dir(full, dir_key, sub)

        walk_bogue_dir(bogue_root, "ASSETSDIR", "bogue")

    # Detect unexpected files under assets/ so nothing is silently omitted.
    assets_dir = os.path.join(stage_dir, "assets")
    allowed_top = {"fonts", "i18n", "icons", "bogue", "ca", "relay_presets.json"}
    if os.path.isdir(assets_dir):
        for name in os.listdir(assets_dir):
            full = os.path.join(assets_dir, name)
            if name in allowed_top:
                continue
            if os.path.isdir(full):
                raise RuntimeError("unexpected asset directory in stage: %s" % full)
            if os.path.isfile(full):
                raise RuntimeError("unexpected asset file in stage: %s" % full)

    return components, extra_dirs


def add_minimal_ui(db):
    """Add a minimal progress / finish wizard so double-clicking the MSI
    shows installer UI instead of running silently."""
    def dialog(name, width, height, attrs, title, first, default, cancel):
        msilib.add_data(
            db,
            "Dialog",
            [(name, 50, 50, width, height, attrs, title, first, default, cancel)],
        )

    def control(dlg, name, typ, x, y, w, h, attrs, prop, text, next_ctrl):
        msilib.add_data(
            db,
            "Control",
            [(dlg, name, typ, x, y, w, h, attrs, prop, text, next_ctrl, None)],
        )

    def event(dlg, ctrl, ev, arg, cond="1", ordering=0):
        msilib.add_data(
            db, "ControlEvent", [(dlg, ctrl, ev, arg, cond, ordering)]
        )

    # ── Progress dialog (shown around ExecuteAction) ──
    dialog("ProgressDlg", 370, 270, 5, "[ProductName] Setup",
           "TitleInstalling", "Cancel", "Cancel")
    control("ProgressDlg", "TitleInstalling", "Text", 20, 15, 330, 18,
            196611, None, "Installing [ProductName]", "TextInstalling")
    control("ProgressDlg", "TextInstalling", "Text", 20, 55, 330, 35,
            196611, None,
            "Please wait while the Setup Wizard installs [ProductName].",
            "StatusLabel")
    control("ProgressDlg", "StatusLabel", "Text", 20, 100, 50, 10,
            196611, None, "Status:", "ActionText")
    control("ProgressDlg", "ActionText", "Text", 70, 100, 285, 10,
            3, None, "", "ProgressBar")
    control("ProgressDlg", "ProgressBar", "ProgressBar", 20, 115, 330, 10,
            65537, None, "Progress done", "Cancel")
    control("ProgressDlg", "Cancel", "PushButton", 304, 243, 56, 17,
            3, None, "Cancel", "TitleInstalling")
    event("ProgressDlg", "Cancel", "SpawnDialog", "CancelDlg")

    # ── Cancel confirmation dialog ──
    dialog("CancelDlg", 260, 85, 7, "[ProductName] Setup",
           "No", "No", "No")
    control("CancelDlg", "Text", "Text", 20, 15, 220, 30, 196611, None,
            "Are you sure you want to cancel [ProductName] installation?",
            "No")
    control("CancelDlg", "Yes", "PushButton", 72, 57, 56, 17, 3, None,
            "&Yes", "No")
    control("CancelDlg", "No", "PushButton", 132, 57, 56, 17, 3, None,
            "&No", "Yes")
    event("CancelDlg", "No", "EndDialog", "Return")
    event("CancelDlg", "Yes", "EndDialog", "Exit")

    # ── Exit dialog ──
    dialog("ExitDialog", 370, 270, 7, "[ProductName] Setup",
           "Finish", "Finish", "Finish")
    control("ExitDialog", "Title", "Text", 20, 20, 330, 40, 196611, None,
            "Completed the [ProductName] Setup Wizard", "Description")
    control("ExitDialog", "Description", "Text", 20, 70, 330, 60, 196611,
            None, "Click the Finish button to exit the Setup Wizard.",
            "Finish")
    control("ExitDialog", "Finish", "PushButton", 294, 243, 56, 17, 3,
            None, "&Finish", "Title")
    event("ExitDialog", "Finish", "EndDialog", "Return", "1", 999)

    # ── Fatal error / interrupted dialogs ──
    dialog("FatalError", 370, 270, 7, "[ProductName] Setup",
           "Finish", "Finish", "Finish")
    control("FatalError", "Title", "Text", 20, 20, 330, 40, 196611, None,
            "[ProductName] Setup Wizard ended prematurely", "Description")
    control("FatalError", "Description", "Text", 20, 70, 330, 120, 196611,
            None,
            "[ProductName] Setup Wizard ended prematurely because of an "
            "error. Your system has not been modified. To install this "
            "program at a later time, run Setup Wizard again. Click the "
            "Finish button to exit the Setup Wizard.",
            "Finish")
    control("FatalError", "Finish", "PushButton", 294, 243, 56, 17, 3,
            None, "&Finish", "Title")
    event("FatalError", "Finish", "EndDialog", "Exit")

    dialog("UserExit", 370, 270, 7, "[ProductName] Setup",
           "Finish", "Finish", "Finish")
    control("UserExit", "Title", "Text", 20, 20, 330, 40, 196611, None,
            "[ProductName] Setup Wizard was interrupted", "Description")
    control("UserExit", "Description", "Text", 20, 70, 330, 120, 196611,
            None,
            "[ProductName] setup was interrupted. Your system has not been "
            "modified. To install this program at a later time, please run "
            "the installation again. Click the Finish button to exit the "
            "Setup Wizard.",
            "Finish")
    control("UserExit", "Finish", "PushButton", 294, 243, 56, 17, 3,
            None, "&Finish", "Title")
    event("UserExit", "Finish", "EndDialog", "Exit")


def build_msi(stage_dir, output_path, version, manufacturer):
    stage_dir = os.path.abspath(stage_dir)
    output_path = os.path.abspath(output_path)
    os.makedirs(os.path.dirname(output_path), exist_ok=True)

    # ProductCode changes on every build; UpgradeCode stays fixed and the
    # inclusive Upgrade range replaces older builds, including rebuilds of
    # the same version.
    product_code = msilib.gen_uuid()
    components, extra_dirs = collect_components(stage_dir)

    db = msilib.init_database(
        output_path,
        msilib.schema,
        PRODUCT_NAME,
        product_code,
        version,
        manufacturer,
    )

    try:
        # ── Properties ──
        properties = [
            ("UpgradeCode", UPGRADE_CODE),
            ("ARPPRODUCTICON", "app.ico"),
            ("ARPNOMODIFY", "1"),
            # Install for the current user (no administrator rights needed).
            ("ALLUSERS", "2"),
            ("MSIINSTALLPERUSER", "1"),
            ("SecureCustomProperties", "INSTALLDIR;UPGRADEFOUND"),
        ]
        msilib.add_data(db, "Property", properties)

        # ── Tables ──
        directories = [
            ("TARGETDIR", None, "SourceDir"),
            ("LocalAppDataFolder", "TARGETDIR", "."),
            ("ProgramsFolder", "LocalAppDataFolder", "Programs"),
            ("INSTALLDIR", "ProgramsFolder", "LearningABook"),
            ("ASSETSDIR", "INSTALLDIR", "assets"),
            ("FONTSDIR", "ASSETSDIR", "fonts"),
            ("I18NDIR", "ASSETSDIR", "i18n"),
            ("ICONSDIR", "ASSETSDIR", "icons"),
            ("CADIR", "ASSETSDIR", "ca"),
            ("ProgramMenuFolder", "TARGETDIR", "."),
        ]
        directories.extend(extra_dirs)
        msilib.add_data(db, "Directory", directories)

        feature_rows = [
            (
                "MainFeature",
                None,
                PRODUCT_NAME,
                "Multi-format e-book reader with highlights, notes and themes",
                1,
                1,
                "INSTALLDIR",
                0,
            )
        ]
        msilib.add_data(db, "Feature", feature_rows)

        # ── Files / components / CAB ──
        cab = msilib.CAB("app.cab")
        used_short_names = set()
        component_rows = []
        feature_component_rows = []
        file_rows = []
        key_by_rel = {}
        file_counter = 1

        for comp in components:
            comp_id = comp["id"]
            comp_files = []
            keypath = None
            for full in comp["files"]:
                long_name = os.path.basename(full)
                rel = os.path.relpath(full, stage_dir).replace("\\", "/")
                if long_name == "main.exe":
                    key = "main_exe"
                else:
                    key = "f%04d" % file_counter
                    file_counter += 1
                short_name = make_short_name(long_name, used_short_names)
                seq, key = cab.append(full, long_name, key)
                key_by_rel[rel] = key
                if os.path.normcase(long_name) == os.path.normcase(comp["keyfile"]):
                    keypath = key
                comp_files.append(
                    (
                        key,
                        comp_id,
                        "%s|%s" % (short_name, long_name),
                        os.path.getsize(full),
                        None,
                        None,
                        512,
                        seq,
                    )
                )
            if keypath is None:
                raise RuntimeError("component %s has no key file" % comp_id)
            component_rows.append(
                (
                    comp_id,
                    deterministic_guid("component:" + comp_id),
                    comp["directory"],
                    256,  # 64-bit component
                    None,
                    keypath,
                )
            )
            feature_component_rows.append(("MainFeature", comp_id))
            file_rows.extend(comp_files)

        msilib.add_data(db, "Component", component_rows)
        msilib.add_data(db, "FeatureComponents", feature_component_rows)
        msilib.add_data(db, "File", file_rows)

        if "main_exe" not in key_by_rel.values():
            raise RuntimeError("main.exe was not added to the package")

        # ── Application icon / shortcut ──
        icon_path = os.path.join(stage_dir, "assets", "icons", "app.ico")
        if not os.path.isfile(icon_path):
            raise RuntimeError("assets/icons/app.ico not found in stage directory")
        msilib.add_data(
            db, "Icon", [("app.ico", msilib.Binary(icon_path))]
        )

        shortcuts = [
            (
                "StartMenuShortcut",
                "ProgramMenuFolder",
                PRODUCT_NAME,
                "MainComponent",
                "[#main_exe]",
                None,
                PRODUCT_NAME,
                None,
                "app.ico",
                0,
                1,
                "INSTALLDIR",
            )
        ]
        msilib.add_data(db, "Shortcut", shortcuts)

        # ── Install requirements ──
        msilib.add_data(
            db,
            "LaunchCondition",
            [
                (
                    "VersionNT64",
                    "64-bit Windows is required.",
                )
            ],
        )

        # ── Upgrades ──
        # 769 = MigrateFeatures (1) + VersionMinInclusive (256)
        #       + VersionMaxInclusive (512);
        # matches any installed build up to and including this version,
        # so rebuilding the same version also replaces the previous install.
        msilib.add_data(
            db,
            "Upgrade",
            [
                (
                    UPGRADE_CODE,
                    "0.0.0",
                    version,
                    None,
                    769,
                    "ALL",
                    "UPGRADEFOUND",
                )
            ],
        )

        # ── Standard sequences / progress text ──
        msilib.change_sequence(
            msilib.sequence.InstallExecuteSequence,
            "RemoveExistingProducts",
            1450,
            "UPGRADEFOUND",
        )
        msilib.add_tables(db, msilib.sequence)

        # Set ARPINSTALLLOCATION to the resolved install directory at runtime.
        msilib.add_data(
            db,
            "CustomAction",
            [("SetARPINSTALLLOCATION", 51, "ARPINSTALLLOCATION", "[INSTALLDIR]")],
        )
        msilib.add_data(
            db,
            "InstallExecuteSequence",
            [("SetARPINSTALLLOCATION", None, 1100)],
        )
        add_minimal_ui(db)
        msilib.add_data(
            db,
            "InstallUISequence",
            [("ProgressDlg", None, 1299)],
        )
        msilib.add_data(db, "ActionText", msilib.text.ActionText)
        msilib.add_data(db, "UIText", msilib.text.UIText)

        # ── Cabinet stream + Media row ──
        cab.commit(db)
        db.Commit()
    finally:
        try:
            db.Close()
        except Exception:
            pass

    return product_code


def main(argv):
    if len(argv) != 5:
        sys.stderr.write(
            "Usage: make_msi.py <stage_dir> <output.msi> <version> <manufacturer>\n"
        )
        return 2
    stage_dir, output_path, version, manufacturer = argv[1:5]
    if not re.fullmatch(r"\d+(\.\d+){2,3}", version):
        sys.stderr.write("ERROR: invalid version: %s\n" % version)
        return 2
    try:
        product_code = build_msi(stage_dir, output_path, version, manufacturer)
    except Exception as exc:
        sys.stderr.write("ERROR: failed to build MSI: %s\n" % exc)
        return 1
    print("MSI: %s" % output_path)
    print("ProductCode: %s" % product_code)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
