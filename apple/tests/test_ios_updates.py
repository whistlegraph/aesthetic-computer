import contextlib
import io
import subprocess
import unittest
from unittest.mock import patch

from apple.scripts import ios_updates as updates


TODAY = "2026-12-16"
RELEASE = {"ProductVersion": "27.3", "Build": "24C69", "SupportedDevices": ["iPhone1,1"]}
PHONE = {
    "identifier": "private-id",
    "hardwareProperties": {"platform": "iOS", "productType": "iPhone1,1", "serialNumber": "private-serial"},
    "connectionProperties": {"pairingState": "paired", "tunnelState": "disconnected"},
    "deviceProperties": {"name": "private-name", "osVersionNumber": "27.2.1", "osBuildUpdate": "24B156"},
}
DETAIL = {
    "identifier": PHONE["identifier"],
    "properties": {
        "connection": {"state": "connected", "lastConnectionDate": 0},
        "software": {"osVersionNumber": {"stringValue": "27.3"},
                     "osBuildVersions": {"buildVersion": {"name": "24C69"}}},
    },
}


class UpdateChecks(unittest.TestCase):
    def test_catalog_checks_build_model_and_date(self):
        releases = [RELEASE, dict(RELEASE, Build="24C6069"),
                    dict(RELEASE, ProductVersion="27.10", PostingDate="2027-01-01"),
                    dict(RELEASE, ProductVersion="28.0", ExpirationDate="2026-12-10"),
                    dict(RELEASE, ProductVersion="29.0", SupportedDevices=["iPad1,1"])]
        def compare(version, build):
            return updates.compare("iPhone1,1", version, build, releases, TODAY)
        self.assertEqual(compare("27.3.0", "24C6069"), updates.CURRENT)
        self.assertIn("update available to 27.3", compare("27.2.1", "24B156"))
        for version, build in [("27.3", "24C65"), ("27.4", "beta"), ("bad", "24C69"), ("27.3", None)]:
            self.assertNotEqual(compare(version, build), updates.CURRENT)
        self.assertNotEqual(updates.compare("iPhone1,1", "27.3", "24C69", [], TODAY), updates.CURRENT)
        self.assertGreater(updates.version_key("27.10"), updates.version_key("27.9"))

    def check_report(self, devices, detail):
        output = io.StringIO()
        with patch.object(updates, "devicectl", return_value=detail), \
                contextlib.redirect_stdout(output), contextlib.redirect_stderr(output):
            code = updates.report(devices, [RELEASE], TODAY)
        self.assertNotIn("private-", output.getvalue())
        return code, output.getvalue()

    def test_live_detail_supersedes_old_inventory(self):
        code, text = self.check_report([PHONE], DETAIL)
        self.assertEqual(code, 0)
        self.assertIn("27.3 (24C69)  live", text)

    def test_ipad_and_legacy_xcode(self):
        pad = dict(PHONE, hardwareProperties={"platform": "iPadOS", "productType": "iPad1,1"})
        data = dict(pad, connectionProperties={"tunnelState": "connected"},
                    deviceProperties={"osVersionNumber": "27.3", "osBuildUpdate": "24C69"})
        self.assertEqual(self.check_report([pad], data)[0], 1, "An iPhone build cannot qualify an iPad")
        self.assertEqual(self.check_report([PHONE], data)[0], 1)
        self.assertEqual(self.check_report([PHONE], dict(data, hardwareProperties=PHONE["hardwareProperties"]))[0], 0)

    def test_missing_or_invalid_software_detail(self):
        code, report = self.check_report([PHONE], dict(DETAIL, properties={"connection": {"state": "connected"},
                                                                      "software": {"osBuildVersions": None}}))
        self.assertEqual(code, 1)
        self.assertIn("comparison unavailable", report)
        self.assertEqual(self.check_report([PHONE, None], DETAIL)[0], 2)
        self.assertEqual(self.check_report([PHONE], dict(DETAIL, properties="bad"))[0], 1)
        self.assertNotEqual(updates.compare("iPhone1,1", "27.3", "24C69",
                                            [dict(RELEASE, SupportedDevices="iPhone1,1")], TODAY), updates.CURRENT)

    def test_cached_even_if_details_succeed(self):
        cached = dict(PHONE, deviceProperties={"osVersionNumber": "27.3", "osBuildUpdate": "24C69"})
        for detail in [cached, {}, dict(DETAIL, identifier="another")]:
            code, text = self.check_report([cached], detail)
            self.assertEqual(code, 1)
            self.assertIn("cached", text)
        offline = dict(PHONE, connectionProperties={"pairingState": "paired", "tunnelState": "unavailable"})
        self.assertEqual(self.check_report([PHONE, offline], DETAIL)[0], 1)

    def test_missing_inventory_or_simulator_cannot_pass(self):
        for devices in [[], [dict(PHONE, connectionProperties={"pairingState": "unpaired"})],
                        [dict(PHONE, hardwareProperties={"platform": "iOS", "reality": "simulator"})]]:
            self.assertEqual(self.check_report(devices, {})[0], 2)

    def test_xcode_error_redacted(self):
        with patch.object(subprocess, "run", side_effect=subprocess.TimeoutExpired("private-id", 1)):
            self.assertEqual(updates.devicectl("list", "devices"), {})
