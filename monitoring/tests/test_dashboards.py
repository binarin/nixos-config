"""Tests for Grafana dashboard generation.

These tests verify that dashboard definitions build correctly and produce
valid, well-formed JSON that can be used with grafanactl.
"""

import json

from grafana_foundation_sdk.cog.encoder import JSONEncoder

from monitoring.dashboards import (
    build_disk_space_dashboard,
    build_network_links_dashboard,
)
from monitoring.dashboards.network_links import PHYSICAL_NIC_REGEX


class TestDiskSpaceDashboard:
    """Tests for the disk space monitoring dashboard."""

    def test_builds_successfully(self):
        """Test that the dashboard builds without errors."""
        builder = build_disk_space_dashboard()
        dashboard = builder.build()
        assert dashboard is not None

    def test_has_required_properties(self):
        """Test that the dashboard has required properties set correctly."""
        dashboard = build_disk_space_dashboard().build()
        assert dashboard.uid == "disk-space-monitoring"
        assert dashboard.title == "Disk Space Monitoring"
        assert "generated" in dashboard.tags
        assert "infrastructure" in dashboard.tags

    def test_json_serializable(self):
        """Test that the dashboard can be serialized to valid JSON."""
        dashboard = build_disk_space_dashboard().build()
        encoder = JSONEncoder(sort_keys=True, indent=2)
        json_str = encoder.encode(dashboard)
        # Verify it's valid JSON
        parsed = json.loads(json_str)
        assert "uid" in parsed
        assert parsed["uid"] == "disk-space-monitoring"

    def test_has_variables(self):
        """Test that the dashboard has the expected template variables."""
        dashboard = build_disk_space_dashboard().build()
        # Templating contains list of variables
        assert dashboard.templating is not None
        assert dashboard.templating.list_val is not None
        var_names = [v.name for v in dashboard.templating.list_val]
        assert "host" in var_names
        assert "mountpoint" in var_names

    def test_has_panels(self):
        """Test that the dashboard has panels defined."""
        dashboard = build_disk_space_dashboard().build()
        # Panels are stored in the panels list
        assert dashboard.panels is not None
        assert len(dashboard.panels) > 0


class TestNetworkLinksDashboard:
    """Tests for the network link health dashboard."""

    def test_builds_successfully(self):
        """Test that the dashboard builds without errors."""
        dashboard = build_network_links_dashboard().build()
        assert dashboard is not None

    def test_has_required_properties(self):
        """Test that the dashboard has required properties set correctly."""
        dashboard = build_network_links_dashboard().build()
        assert dashboard.uid == "network-link-health"
        assert dashboard.title == "Network Link Health"
        assert "generated" in dashboard.tags
        assert "network" in dashboard.tags
        assert dashboard.time.from_val == "now-7d"

    def test_json_serializable(self):
        """Test that the dashboard can be serialized to valid JSON."""
        dashboard = build_network_links_dashboard().build()
        encoder = JSONEncoder(sort_keys=True, indent=2)
        parsed = json.loads(encoder.encode(dashboard))
        assert parsed["uid"] == "network-link-health"

    def test_has_multi_select_variables(self):
        """Test that host and device variables are multi-select with All."""
        dashboard = build_network_links_dashboard().build()
        variables = {v.name: v for v in dashboard.templating.list_val}
        assert set(variables) == {"host", "device"}
        for variable in variables.values():
            assert variable.multi
            assert variable.include_all

    def test_panels_cover_link_metrics(self):
        """Test that every link metric from the brief is queried."""
        dashboard = build_network_links_dashboard().build()
        exprs = [
            target.expr
            for panel in dashboard.panels
            for target in (getattr(panel, "targets", None) or [])
        ]
        joined = "\n".join(exprs)
        for metric in [
            "node_network_carrier_changes_total",
            "node_network_speed_bytes",
            "node_network_up",
            "node_network_receive_errs_total",
            "node_network_transmit_errs_total",
            "node_network_receive_drop_total",
            "node_network_transmit_drop_total",
        ]:
            assert metric in joined
        assert "$__range" in joined
        assert "$__interval" in joined

    def test_queries_restricted_to_physical_nics(self):
        """Test that every query filters to physical NICs and the variables."""
        dashboard = build_network_links_dashboard().build()
        exprs = [
            target.expr
            for panel in dashboard.panels
            for target in (getattr(panel, "targets", None) or [])
        ]
        assert exprs
        for expr in exprs:
            assert f'device=~"{PHYSICAL_NIC_REGEX}"' in expr
            assert 'bhost=~"$host"' in expr
            assert 'device=~"$device"' in expr
