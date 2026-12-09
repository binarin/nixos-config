"""Host memory dashboard: RAM breakdown, swap and zram, pressure, per-guest memory.

Host rows use node_exporter (meminfo, vmstat, PSI, ZFS ARC) and pve-memguard's
textfile metrics; the zram and per-guest rows use pve-memory-textfile
(ansible/playbooks/pve/files/pve_memory_textfile.py) and stay empty on hosts
without it.
"""

from grafana_foundation_sdk.builders import (
    bargauge,
    dashboard,
    common as common_builder,
)
from grafana_foundation_sdk.models.common import (
    BarGaugeDisplayMode,
    GraphDrawStyle,
    StackingMode,
    VizOrientation,
)
from grafana_foundation_sdk.models.dashboard import (
    DataSourceRef,
    DynamicConfigValue,
    VariableOption,
    VariableRefresh,
    VariableSort,
)
from grafana_foundation_sdk.models import units

from .disk_space import DATASOURCE_UID, default_timeseries, prometheus_query

HOST = 'bhost="$bhost"'
PAGE_SIZE = 4096  # node_vmstat_pswpin/pswpout count pages
GUEST_LEGEND = "{{ type }} {{ vmid }}"


def node(metric: str) -> str:
    return f"node_{metric}{{{HOST}}}"


def meminfo(field: str) -> str:
    return node(f"memory_{field}_bytes")


def arc_above_c_min() -> str:
    return f'clamp_min({node("zfs_arc_size")} - {node("zfs_arc_c_min")}, 0)'


def limit_line() -> list[DynamicConfigValue]:
    """Overrides that draw a series as an unstacked dashed line."""
    return [
        DynamicConfigValue(id_val="custom.stacking", value={"mode": "none"}),
        DynamicConfigValue(id_val="custom.fillOpacity", value=0),
        DynamicConfigValue(
            id_val="custom.lineStyle", value={"fill": "dash", "dash": [10, 10]}
        ),
    ]


def bars() -> list[DynamicConfigValue]:
    return [
        DynamicConfigValue(id_val="custom.drawStyle", value="bars"),
        DynamicConfigValue(id_val="custom.fillOpacity", value=80),
    ]


# --- host ------------------------------------------------------------------


def memory_breakdown_timeseries():
    page_cache = f'{meminfo("Cached")} + {meminfo("Buffers")} - {meminfo("Shmem")}'
    other = (
        f'clamp_min({meminfo("MemTotal")} - {meminfo("MemFree")} - {meminfo("AnonPages")}'
        f' - {meminfo("Cached")} - {meminfo("Buffers")} - {node("zfs_arc_size")}, 0)'
    )
    return (
        default_timeseries()
        .title("Memory breakdown")
        .description(
            "Where RAM goes, stacked up to MemTotal. Page cache is Cached + Buffers"
            " without Shmem. Other is the rest of used memory: slab, page tables,"
            " kernel stacks, and zram's compressed store."
        )
        .span(24)
        .stacking(common_builder.StackingConfig().mode(StackingMode.NORMAL))
        .fill_opacity(40)
        .unit(units.BytesIEC)
        .min(0)
        .with_target(prometheus_query(meminfo("AnonPages"), "Anon"))
        .with_target(prometheus_query(page_cache, "Page cache"))
        .with_target(prometheus_query(meminfo("Shmem"), "Shmem"))
        .with_target(prometheus_query(node("zfs_arc_size"), "ZFS ARC"))
        .with_target(prometheus_query(other, "Other"))
        .with_target(prometheus_query(meminfo("MemFree"), "Free"))
        .with_target(prometheus_query(meminfo("MemTotal"), "MemTotal"))
        .override_by_name("MemTotal", limit_line())
    )


def available_timeseries():
    available_arc = f'{meminfo("MemAvailable")} + {arc_above_c_min()}'
    headroom = f'{available_arc} + {meminfo("SwapFree")}'
    return (
        default_timeseries()
        .title("Available memory and headroom")
        .description(
            "MemAvailable; plus the ZFS ARC above c_min, which the shrinker gives"
            " back within seconds; plus SwapFree, which is pve-memguard's host-wide"
            " headroom. pve-memguard's own figure appears after its first"
            " pressure event."
        )
        .unit(units.BytesIEC)
        .min(0)
        .with_target(prometheus_query(meminfo("MemAvailable"), "MemAvailable"))
        .with_target(prometheus_query(available_arc, "MemAvailable + ARC above c_min"))
        .with_target(prometheus_query(headroom, "Headroom (+ SwapFree)"))
        .with_target(
            prometheus_query(
                f"pve_memguard_headroom_bytes{{{HOST}}}", "pve-memguard headroom"
            )
        )
    )


def swap_timeseries():
    return (
        default_timeseries()
        .title("Swap used")
        .description(
            "SwapTotal - SwapFree, and SwapCached: pages both in swap and in RAM."
            " With zram as the swap device, used swap is compressed into RAM;"
            " see the zram row."
        )
        .unit(units.BytesIEC)
        .min(0)
        .with_target(
            prometheus_query(f'{meminfo("SwapTotal")} - {meminfo("SwapFree")}', "Used")
        )
        .with_target(prometheus_query(meminfo("SwapCached"), "SwapCached"))
        .with_target(prometheus_query(meminfo("SwapTotal"), "SwapTotal"))
        .override_by_name("SwapTotal", limit_line())
    )


def swap_io_timeseries():
    return (
        default_timeseries()
        .title("Swap in / out")
        .description("Pages swapped in and out (pswpin, pswpout), as bytes per second.")
        .unit(units.BytesPerSecondIEC)
        .min(0)
        .with_target(
            prometheus_query(
                f'rate({node("vmstat_pswpin")}[$__interval]) * {PAGE_SIZE}', "In"
            )
        )
        .with_target(
            prometheus_query(
                f'rate({node("vmstat_pswpout")}[$__interval]) * {PAGE_SIZE}', "Out"
            )
        )
    )


def pressure_timeseries():
    return (
        default_timeseries()
        .title("Memory pressure (PSI)")
        .description(
            "Share of time some tasks (some) or all non-idle tasks (full) stalled"
            " waiting for memory."
        )
        .unit(units.PercentUnit)
        .min(0)
        .with_target(
            prometheus_query(
                f'rate({node("pressure_memory_waiting_seconds_total")}[$__interval])',
                "some",
            )
        )
        .with_target(
            prometheus_query(
                f'rate({node("pressure_memory_stalled_seconds_total")}[$__interval])',
                "full",
            )
        )
    )


def faults_timeseries():
    return (
        default_timeseries()
        .title("Major faults and OOM kills")
        .description(
            "Major page faults per second (left), kernel OOM kills (right, bars)."
        )
        .unit(units.OpsPerSecond)
        .min(0)
        .with_target(
            prometheus_query(
                f'rate({node("vmstat_pgmajfault")}[$__interval])', "Major faults"
            )
        )
        .with_target(
            prometheus_query(
                f'increase({node("vmstat_oom_kill")}[$__interval])', "OOM kills"
            )
        )
        .override_by_name(
            "OOM kills",
            [
                *bars(),
                DynamicConfigValue(id_val="unit", value="short"),
                DynamicConfigValue(id_val="decimals", value=0),
                DynamicConfigValue(id_val="custom.axisPlacement", value="right"),
            ],
        )
    )


def arc_timeseries():
    return (
        default_timeseries()
        .title("ZFS ARC")
        .description("ARC size against its target c and the c_min / c_max bounds.")
        .span(24)
        .unit(units.BytesIEC)
        .min(0)
        .with_target(prometheus_query(node("zfs_arc_size"), "size"))
        .with_target(prometheus_query(node("zfs_arc_c"), "c"))
        .with_target(prometheus_query(node("zfs_arc_c_min"), "c_min"))
        .with_target(prometheus_query(node("zfs_arc_c_max"), "c_max"))
        .override_by_name("c_min", limit_line())
        .override_by_name("c_max", limit_line())
    )


def memguard_events_timeseries():
    return (
        default_timeseries()
        .title("pve-memguard pressure events")
        .description(
            "Memory PSI trigger events seen by pve-memguard, by the decision taken."
        )
        .draw_style(GraphDrawStyle.BARS)
        .fill_opacity(80)
        .stacking(common_builder.StackingConfig().mode(StackingMode.NORMAL))
        .decimals(0)
        .min(0)
        .with_target(
            prometheus_query(
                f"sum by (decision) (increase(pve_memguard_pressure_events_total{{{HOST}}}[$__interval]))",
                "{{ decision }}",
            )
        )
    )


# --- zram ------------------------------------------------------------------


def zram(metric: str) -> str:
    return f"pve_memory_zram_{metric}{{{HOST}}}"


def zram_sizes_timeseries():
    return (
        default_timeseries()
        .title("zram: stored, compressed, RAM used")
        .description(
            "Data stored in zram (uncompressed), its compressed size, and the RAM"
            " zram takes for it, allocator overhead included."
        )
        .unit(units.BytesIEC)
        .min(0)
        .with_target(prometheus_query(zram("orig_data_bytes"), "{{ device }} stored"))
        .with_target(
            prometheus_query(zram("compr_data_bytes"), "{{ device }} compressed")
        )
        .with_target(
            prometheus_query(zram("mem_used_total_bytes"), "{{ device }} RAM used")
        )
    )


def zram_ratio_timeseries():
    ratio = (
        f'{zram("orig_data_bytes")} / {zram("compr_data_bytes")}'
        f' * on (bhost, device) group_left (comp_algorithm) {zram("info")}'
    )
    return (
        default_timeseries()
        .title("zram compression ratio")
        .description("Stored (uncompressed) size over compressed size.")
        .unit("suffix:×")
        .decimals(2)
        .min(0)
        .with_target(prometheus_query(ratio, "{{ device }} ({{ comp_algorithm }})"))
    )


def zram_limits_timeseries():
    return (
        default_timeseries()
        .title("zram against its limits")
        .span(24)
        .description(
            "RAM used against mem_limit (shown only when set), stored data against"
            " the device size (disksize)."
        )
        .unit(units.BytesIEC)
        .min(0)
        .with_target(
            prometheus_query(zram("mem_used_total_bytes"), "{{ device }} RAM used")
        )
        .with_target(
            prometheus_query(f'{zram("mem_limit_bytes")} > 0', "{{ device }} mem_limit")
        )
        .with_target(prometheus_query(zram("orig_data_bytes"), "{{ device }} stored"))
        .with_target(prometheus_query(zram("disksize_bytes"), "{{ device }} disksize"))
        .override_by_regexp(".* (mem_limit|disksize)", limit_line())
    )


# --- guests ----------------------------------------------------------------


def guest(metric: str) -> str:
    return f"pve_memory_guest_{metric}{{{HOST}}}"


def guest_ratio_timeseries(title, description, used, limit):
    return (
        default_timeseries()
        .title(title)
        .description(description)
        .unit(units.PercentUnit)
        .min(0)
        .with_target(prometheus_query(f"{guest(used)} / {guest(limit)}", GUEST_LEGEND))
    )


def top_guests_bargauge(title, description, metric):
    return (
        bargauge.Panel()
        .title(title)
        .description(description)
        .height(8)
        .span(12)
        .datasource(DataSourceRef(uid=DATASOURCE_UID))
        .with_target(
            prometheus_query(
                f"sort_desc(topk(10, {guest(metric)}))", GUEST_LEGEND
            ).instant()
        )
        .unit(units.BytesIEC)
        .min(0)
        .orientation(VizOrientation.HORIZONTAL)
        .display_mode(BarGaugeDisplayMode.GRADIENT)
        .reduce_options(
            common_builder.ReduceDataOptions().calcs(["lastNotNull"]).values(False)
        )
    )


def guest_events_timeseries():
    return (
        default_timeseries()
        .title("Guest memory events")
        .span(24)
        .description(
            "memory.events increases: max (hit memory.max, reclaim forced) and"
            " oom_kill (processes killed by the cgroup OOM killer); intervals"
            " without any are not drawn."
        )
        .draw_style(GraphDrawStyle.BARS)
        .fill_opacity(80)
        .decimals(0)
        .min(0)
        .with_target(
            prometheus_query(
                f'increase(pve_memory_guest_events_total{{{HOST}, event=~"max|oom_kill"}}[$__interval]) > 0',
                GUEST_LEGEND + " {{ event }}",
            )
        )
    )


def guest_pressure_timeseries(kind, metric):
    return (
        default_timeseries()
        .title(f"Guest memory pressure ({kind})")
        .description(
            f"Share of time {'some' if kind == 'some' else 'all non-idle'} tasks of"
            f" the guest stalled waiting for memory (memory.pressure {kind})."
        )
        .unit(units.PercentUnit)
        .min(0)
        .with_target(
            prometheus_query(f"rate({guest(metric)}[$__interval])", GUEST_LEGEND)
        )
    )


def build_memory_dashboard() -> dashboard.Dashboard:
    """Build the host memory dashboard."""
    return (
        dashboard.Dashboard("Host Memory")
        .uid("host-memory")
        .tags(["generated", "infrastructure", "memory"])
        .editable()
        .refresh("1m")
        .time("now-6h", "now")
        .timezone("browser")
        .timepicker(
            dashboard.TimePicker().refresh_intervals(
                ["30s", "1m", "5m", "15m", "30m", "1h", "2h", "1d"]
            )
        )
        .with_variable(
            dashboard.QueryVariable("bhost")
            .label("Host")
            .query("label_values(node_memory_MemTotal_bytes, bhost)")
            .datasource(DataSourceRef(uid=DATASOURCE_UID))
            .current(VariableOption(selected=True, text="raum", value="raum"))
            .refresh(VariableRefresh.ON_TIME_RANGE_CHANGED)
            .sort(VariableSort.ALPHABETICAL_ASC)
        )
        .with_row(dashboard.Row("Host"))
        .with_panel(memory_breakdown_timeseries())
        .with_panel(available_timeseries())
        .with_panel(memguard_events_timeseries())
        .with_panel(pressure_timeseries())
        .with_panel(faults_timeseries())
        .with_panel(swap_timeseries())
        .with_panel(swap_io_timeseries())
        .with_panel(arc_timeseries())
        .with_row(dashboard.Row("zram"))
        .with_panel(zram_sizes_timeseries())
        .with_panel(zram_ratio_timeseries())
        .with_panel(zram_limits_timeseries())
        .with_row(dashboard.Row("Guests"))
        .with_panel(
            guest_ratio_timeseries(
                "Guest memory against memory.max",
                "memory.current / memory.max per guest; guests without a limit are"
                " not shown.",
                "current_bytes",
                "max_bytes",
            )
        )
        .with_panel(
            guest_ratio_timeseries(
                "Guest swap against memory.swap.max",
                "memory.swap.current / memory.swap.max per guest; guests without a"
                " swap limit are not shown.",
                "swap_current_bytes",
                "swap_max_bytes",
            )
        )
        .with_panel(
            top_guests_bargauge(
                "Top guests by memory",
                "The ten guests with the most memory.current now.",
                "current_bytes",
            )
        )
        .with_panel(
            top_guests_bargauge(
                "Top guests by swap",
                "The ten guests with the most memory.swap.current now.",
                "swap_current_bytes",
            )
        )
        .with_panel(guest_pressure_timeseries("some", "pressure_waiting_seconds_total"))
        .with_panel(guest_pressure_timeseries("full", "pressure_stalled_seconds_total"))
        .with_panel(guest_events_timeseries())
    )
