# Palau_Child_Coverage_Planning_Dashboard
Palau child coverage assessment and outreach planning

## Map backgrounds and publishing

All five maps use OpenStreetMap background tiles over HTTPS and do not require
an API key. The shared `add_dashboard_basemap()` helper in `app.R` sets the tile
URL and visible attribution. Vaccination markers and route overlays are separate
from these background tiles.

The previous CARTO Positron basemap now requires an API key, which caused the
"API key required" background on published dashboards. Republish the updated
app to apply the fix, then reload the published dashboard.

Viewers need network access to `tile.openstreetmap.org`. Keep attribution visible
and follow the [OpenStreetMap tile usage policy](https://operations.osmfoundation.org/policies/tiles/).
The public tile service is best-effort; high-volume deployments should use a
dedicated tile service by updating the shared helper.

#Updates 8/24/26 - AT
Added telephone, cell phone to dataset and enhanced reminder/recall
