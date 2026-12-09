"""Tests for Grafana dashboard generation.

These tests verify that dashboard definitions build correctly and produce
valid, well-formed JSON that can be used with grafanactl.
"""

import json

from grafana_foundation_sdk.cog.encoder import JSONEncoder

from monitoring.dashboards import (
    build_disk_space_dashboard,
    build_memory_dashboard,
    build_network_links_dashboard,
)
from monitoring.dashboards.network_links import (
    NIC_SELECTOR,
    PHYSICAL_NIC_REGEX,
    physical_nics,
)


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
        per_step = f"and on(bhost, device) ({physical_nics(NIC_SELECTOR)})"
        windowed = (
            f"and on(bhost, device) ({physical_nics(NIC_SELECTOR, window='$__range')})"
        )
        for expr in exprs:
            assert f'device=~"{PHYSICAL_NIC_REGEX}"' in expr
            assert 'bhost=~"$host"' in expr
            assert 'device=~"$device"' in expr
            assert per_step in expr or windowed in expr, expr

    def test_carrier_table_keeps_nics_that_vanished_during_the_range(self):
        """Test that the instant table query looks back over the whole range."""
        dashboard = build_network_links_dashboard().build()
        (table_panel,) = [p for p in dashboard.panels if p.type_val == "table"]
        (target,) = table_panel.targets
        assert target.expr.startswith("sort_desc(")
        assert physical_nics(NIC_SELECTOR, window="$__range") in target.expr

    def test_physical_nics_fragment(self):
        """Test the rules that make a NIC physical and in use."""
        fragment = physical_nics('device=~"eth0"')
        assert (
            'node_network_iface_link{device=~"eth0"} == on(bhost, device) '
            'node_network_iface_id{device=~"eth0"}'
        ) in fragment
        assert 'unless on(bhost) node_dmi_info{system_vendor="QEMU"}' in fragment
        assert (
            'and on(bhost, device) max_over_time(node_network_up{device=~"eth0"}'
            "[$__range] @ end()) > 0"
        ) in fragment

    def test_windowed_physical_nics_fragment(self):
        """Test that the windowed fragment takes the last value in the window."""
        fragment = physical_nics('device=~"eth0"', window="$__range")
        for metric in [
            'node_network_iface_link{device=~"eth0"}',
            'node_network_iface_id{device=~"eth0"}',
            'node_dmi_info{system_vendor="QEMU"}',
        ]:
            assert f"last_over_time({metric}[$__range])" in fragment

    def test_variables_list_only_physical_nics(self):
        """Test that host and device variables come from the physical NIC set."""
        dashboard = build_network_links_dashboard().build()
        variables = {v.name: v for v in dashboard.templating.list_val}
        nic_regex = f'device=~"{PHYSICAL_NIC_REGEX}"'
        host_nics = physical_nics(nic_regex, window="$__range")
        assert variables["host"].query == (
            f"query_result(count by (bhost) ({host_nics}))"
        )
        assert variables["host"].regex == '/bhost="([^"]+)"/'
        device_nics = physical_nics(f'bhost=~"$host", {nic_regex}', window="$__range")
        assert variables["device"].query == (
            f"query_result(count by (device) ({device_nics}))"
        )
        assert variables["device"].regex == '/device="([^"]+)"/'


def _exprs(dashboard):
    return [
        target.expr
        for panel in dashboard.panels
        for target in (getattr(panel, "targets", None) or [])
    ]


class TestMemoryDashboard:
    """Tests for the host memory dashboard."""

    def test_has_required_properties(self):
        dashboard = build_memory_dashboard().build()
        assert dashboard.uid == "host-memory"
        assert dashboard.title == "Host Memory"
        assert "generated" in dashboard.tags

    def test_json_serializable(self):
        dashboard = build_memory_dashboard().build()
        parsed = json.loads(JSONEncoder(sort_keys=True, indent=2).encode(dashboard))
        assert parsed["uid"] == "host-memory"

    def test_bhost_variable_defaults_to_raum(self):
        dashboard = build_memory_dashboard().build()
        (variable,) = dashboard.templating.list_val
        assert variable.name == "bhost"
        assert variable.current.value == "raum"

    def test_rows(self):
        dashboard = build_memory_dashboard().build()
        rows = [p.title for p in dashboard.panels if p.type_val == "row"]
        assert rows == ["Host", "zram", "Guests"]

    def test_every_query_selects_the_host(self):
        dashboard = build_memory_dashboard().build()
        exprs = _exprs(dashboard)
        assert exprs
        for expr in exprs:
            assert 'bhost="$bhost"' in expr, expr

    def test_uses_the_collector_metrics(self):
        exprs = " ".join(_exprs(build_memory_dashboard().build()))
        for metric in [
            "pve_memory_zram_orig_data_bytes",
            "pve_memory_zram_compr_data_bytes",
            "pve_memory_zram_mem_used_total_bytes",
            "pve_memory_zram_mem_limit_bytes",
            "pve_memory_zram_disksize_bytes",
            "pve_memory_guest_current_bytes",
            "pve_memory_guest_max_bytes",
            "pve_memory_guest_swap_current_bytes",
            "pve_memory_guest_swap_max_bytes",
            "pve_memory_guest_events_total",
            "pve_memory_guest_pressure_waiting_seconds_total",
            "pve_memory_guest_pressure_stalled_seconds_total",
        ]:
            assert metric in exprs, metric
