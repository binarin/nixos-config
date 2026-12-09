"""Network link health dashboard definition.

Makes physical NIC link flapping visible: carrier changes, link speed,
link state, and rx/tx errors and drops for every host.
"""

from grafana_foundation_sdk.builders import (
    dashboard,
    statetimeline,
    table,
    timeseries,
)
from grafana_foundation_sdk.models.common import GraphDrawStyle, VisibilityMode
from grafana_foundation_sdk.models.dashboard import (
    DataSourceRef,
    DataTransformerConfig,
    DynamicConfigValue,
    ValueMap,
    ValueMappingResult,
    VariableOption,
    VariableRefresh,
    VariableSort,
)
from grafana_foundation_sdk.models import units

from .disk_space import (
    DATASOURCE_UID,
    default_timeseries,
    prometheus_query,
    table_query,
)

# Physical NICs only: drops veth, tap, PVE fw*, vmbr*, tailscale and VLAN
# sub-interfaces (enp8s0.4).
PHYSICAL_NIC_REGEX = "(en|eth)[^.]*"

# Label selector shared by every query on this dashboard.
NIC_SELECTOR = f'bhost=~"$host", device=~"{PHYSICAL_NIC_REGEX}", device=~"$device"'

# Lower bound for $__interval in per-interval panels; node_exporter is
# scraped every 10s, shorter windows only add noise.
MIN_INTERVAL = "1m"


def increase_per_nic(metric: str, window: str) -> str:
    """Increase of a counter per host and NIC over the given window."""
    return f"sum by (bhost, device) (increase({metric}{{{NIC_SELECTOR}}}[{window}]))"


def carrier_changes_table() -> table.Panel:
    """Table of total carrier changes per host and NIC over the dashboard range."""
    query = f"sort_desc({increase_per_nic('node_network_carrier_changes_total', '$__range')})"

    return (
        table.Panel()
        .title("Carrier Changes over Range")
        .description(
            "Total carrier changes per host and physical NIC over the dashboard "
            "time range, highest first. A boot or replug accounts for up to 4."
        )
        .height(10)
        .span(8)
        .datasource(DataSourceRef(uid=DATASOURCE_UID))
        .with_target(table_query(query, "carrier"))
        .with_transformation(
            DataTransformerConfig(
                id_val="organize",
                options={
                    "excludeByName": {"Time": True},
                    "indexByName": {"bhost": 0, "device": 1, "Value": 2},
                    "renameByName": {
                        "bhost": "Host",
                        "device": "Device",
                        "Value": "Carrier Changes",
                    },
                },
            )
        )
        .with_transformation(
            DataTransformerConfig(
                id_val="sortBy",
                options={
                    "fields": {},
                    "sort": [{"field": "Carrier Changes", "desc": True}],
                },
            )
        )
        .override_by_name(
            "Carrier Changes",
            [DynamicConfigValue(id_val="decimals", value=0)],
        )
    )


def carrier_changes_timeseries() -> timeseries.Panel:
    """Bars of carrier changes per host and NIC for each interval."""
    query = increase_per_nic("node_network_carrier_changes_total", "$__interval")

    return (
        default_timeseries()
        .title("Carrier Changes per Interval")
        .description(
            "Carrier changes per host and physical NIC in each interval. While a "
            "link is down the host's metrics have a gap; the counter catches up "
            "when they resume."
        )
        .height(10)
        .span(16)
        .interval(MIN_INTERVAL)
        .with_target(prometheus_query(query, "{{ bhost }} {{ device }}"))
        .draw_style(GraphDrawStyle.BARS)
        .fill_opacity(80)
        .unit(units.Short)
        .decimals(0)
        .min(0)
    )


def link_speed_timeseries() -> timeseries.Panel:
    """Negotiated link speed in bits per second."""
    # node_exporter reports -1 Mbit/s when the speed is unknown (link down,
    # virtual NIC); hide those samples.
    query = f"node_network_speed_bytes{{{NIC_SELECTOR}}} * 8 > 0"

    return (
        default_timeseries()
        .title("Link Speed")
        .description(
            "Negotiated link speed per host and physical NIC; a drop shows a "
            "downshift. Unknown speeds (-1) are hidden."
        )
        .span(12)
        .with_target(prometheus_query(query, "{{ bhost }} {{ device }}"))
        .unit(units.BitsPerSecondSI)
        .min(0)
    )


def link_up_state_timeline() -> statetimeline.Panel:
    """Link up/down state per host and NIC."""
    query = f"node_network_up{{{NIC_SELECTOR}}}"

    return (
        statetimeline.Panel()
        .title("Link Up")
        .description(
            "Operational state per host and physical NIC (node_network_up). "
            "Gaps mean the host's metrics were missing."
        )
        .height(8)
        .span(12)
        .datasource(DataSourceRef(uid=DATASOURCE_UID))
        .with_target(prometheus_query(query, "{{ bhost }} {{ device }}"))
        .show_value(VisibilityMode.NEVER)
        .mappings(
            [
                ValueMap(
                    options={
                        "0": ValueMappingResult(text="Down", color="red", index=0),
                        "1": ValueMappingResult(text="Up", color="green", index=1),
                    }
                )
            ]
        )
    )


def rx_tx_increase_timeseries(
    title: str, description: str, rx_metric: str, tx_metric: str
) -> timeseries.Panel:
    """Per-interval increase of a receive and a transmit counter."""
    return (
        default_timeseries()
        .title(title)
        .description(description)
        .span(12)
        .interval(MIN_INTERVAL)
        .with_target(
            prometheus_query(
                increase_per_nic(rx_metric, "$__interval"),
                "{{ bhost }} {{ device }} rx",
            ).ref_id("rx")
        )
        .with_target(
            prometheus_query(
                increase_per_nic(tx_metric, "$__interval"),
                "{{ bhost }} {{ device }} tx",
            ).ref_id("tx")
        )
        .unit(units.Short)
        .decimals(0)
        .min(0)
    )


def errors_timeseries() -> timeseries.Panel:
    """Receive and transmit errors per interval."""
    return rx_tx_increase_timeseries(
        "Errors per Interval",
        "Receive and transmit errors per host and physical NIC in each interval.",
        "node_network_receive_errs_total",
        "node_network_transmit_errs_total",
    )


def drops_timeseries() -> timeseries.Panel:
    """Receive and transmit drops per interval."""
    return rx_tx_increase_timeseries(
        "Drops per Interval",
        "Receive and transmit drops per host and physical NIC in each interval.",
        "node_network_receive_drop_total",
        "node_network_transmit_drop_total",
    )


def build_network_links_dashboard() -> dashboard.Dashboard:
    """Build the network link health dashboard."""
    return (
        dashboard.Dashboard("Network Link Health")
        .uid("network-link-health")
        .tags(["generated", "infrastructure", "network"])
        .editable()
        .refresh("5m")
        .time("now-7d", "now")
        .timezone("browser")
        .timepicker(
            dashboard.TimePicker().refresh_intervals(
                ["1m", "5m", "15m", "30m", "1h", "2h", "1d"]
            )
        )
        .with_variable(
            dashboard.QueryVariable("host")
            .label("Host")
            .query(
                f'label_values(node_network_carrier_changes_total{{device=~"{PHYSICAL_NIC_REGEX}"}}, bhost)'
            )
            .datasource(DataSourceRef(uid=DATASOURCE_UID))
            .current(VariableOption(selected=True, text="All", value="$__all"))
            .refresh(VariableRefresh.ON_TIME_RANGE_CHANGED)
            .sort(VariableSort.ALPHABETICAL_ASC)
            .multi(True)
            .include_all(True)
        )
        .with_variable(
            dashboard.QueryVariable("device")
            .label("Device")
            .query(
                f'label_values(node_network_carrier_changes_total{{bhost=~"$host", device=~"{PHYSICAL_NIC_REGEX}"}}, device)'
            )
            .datasource(DataSourceRef(uid=DATASOURCE_UID))
            .current(VariableOption(selected=True, text="All", value="$__all"))
            .refresh(VariableRefresh.ON_TIME_RANGE_CHANGED)
            .sort(VariableSort.ALPHABETICAL_ASC)
            .multi(True)
            .include_all(True)
        )
        .with_row(dashboard.Row("Carrier Changes"))
        .with_panel(carrier_changes_table())
        .with_panel(carrier_changes_timeseries())
        .with_row(dashboard.Row("Link State"))
        .with_panel(link_speed_timeseries())
        .with_panel(link_up_state_timeline())
        .with_row(dashboard.Row("Errors and Drops"))
        .with_panel(errors_timeseries())
        .with_panel(drops_timeseries())
    )
