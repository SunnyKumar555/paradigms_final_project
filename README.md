# Update the Waypoint Database with R

Requires R and internet access. Install the packages once in R:

```r
install.packages(c("DBI", "RSQLite", "httr2", "jsonlite", "dplyr"))
```

Run from the folder containing `update_waypoint.R` and `waypoint.sqlite`.

**Check for changes without updating the database:**

```bash
Rscript update_waypoint.R --check
```

**Check and apply updates:**

```bash
Rscript update_waypoint.R
```

**Use a database in another location:**

```bash
Rscript update_waypoint.R --db path/to/waypoint.sqlite
```

The script creates a backup before updating and saves download/change logs in `refresh_logs/` beside the database. Check-only mode also downloads data and saves logs. Run manually each month; no scheduler is installed.

The updater keeps Maryland records and the project's 17 selected measures. Existing coordinates are retained when addresses match; new or changed addresses are flagged for geocoding. The Python updater remains available as an alternative.
