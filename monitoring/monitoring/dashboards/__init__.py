"""Dashboard definitions for Grafana."""

from .disk_space import build_disk_space_dashboard
from .network_links import build_network_links_dashboard

__all__ = ["build_disk_space_dashboard", "build_network_links_dashboard"]
