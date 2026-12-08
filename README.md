README for update_waypoint.py

Requires Python 3.

Run from the folder containing `update_waypoint.py` and `waypoint.sqlite`.

**Check for changes without updating the database:**

```bash
python3 update_waypoint.py --check
```

**Check and apply updates:**

```bash
python3 update_waypoint.py
```

**Use a database in another location:**

```bash
python3 update_waypoint.py --db path/to/waypoint.sqlite
```

The script creates a backup before updating and saves download/change logs in `refresh_logs/` beside the database.
