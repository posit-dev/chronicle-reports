# Chronicle Reports

> [!NOTE]
> For data collected by Chronicle `v2026.1.0` or earlier, use `v0.2.2` of these reports.
> To install using pak: `pak::pak("posit-dev/chronicle-reports@v0.2.2")`.

Chronicle Reports is an R package that provides pre-built Shiny dashboards and data access tools for analyzing usage data from Posit Chronicle. Chronicle helps organizations understand their use of Posit Connect and Posit Workbench through comprehensive metrics on users, content, and activity patterns. See the [Chronicle announcement](https://posit.co/blog/chronicle-product-announcement-aug-2025/) for more details.

This package serves two primary use cases:
- **For IT admins**: Deploy pre-built dashboards to Posit Connect with minimal configuration
- **For power users**: Access Chronicle data programmatically to build custom analyses and reports

## Quick Start

Install the package and explore using sample data:

```r
# Install from GitHub
pak::pak("posit-dev/chronicle-reports")

# Get sample data path
sample_path <- chronicle.reports::chronicle_sample_data()

# Run the Connect dashboard
# Run the Connect dashboard
chronicle.reports::chronicle_run_app("connect", base_path = sample_path)

# Run the Workbench dashboard
chronicle.reports::chronicle_run_app("workbench", base_path = sample_path)

# Run the Posit Usage Report
chronicle.reports::chronicle_run_app("usage", base_path = sample_path)
```

## Installation

### From GitHub

Install the stable release from the main branch:

```r
# install.packages("pak")
pak::pak("posit-dev/chronicle-reports")
```

For contributors, the development version is available:

> [!IMPORTANT]
> The `dev` branch may contain unstable or experimental features. Use at your own risk.

```r
pak::pak("posit-dev/chronicle-reports@dev")
```

### Prerequisites

**R Version**: Requires R >= 4.2.0.

**Package Manager (optional)**: If using Posit Package Manager, [obtain an appropriate URL](https://docs.posit.co/rspm/user/get-repo-url.html) and [configure your R environment](https://docs.posit.co/rspm/user/configure-r.html) for optimized package installation:

```r
# Example configuration (adjust 'noble' to match your Linux distribution)
options(repos = c(
  CRAN = sprintf(
    "https://packagemanager.posit.co/cran/latest/bin/linux/noble-%s/%s",
    R.version["arch"],
    substr(getRversion(), 1, 3)
  )
))
```

## Running Reports

### Basic Usage


Discover which apps are available using `chronicle_list_apps()`:

```r
# With default data path (/var/lib/posit-chronicle/data)
chronicle.reports::chronicle_list_apps()
```

Run any report application using `chronicle_run_app()`:

```r
# With default data path (/var/lib/posit-chronicle/data)
chronicle.reports::chronicle_run_app("connect")
```

### Data Source Options

#### Custom Filesystem Path

If your Chronicle data is in a non-default location:

```r
chronicle.reports::chronicle_run_app(
  "connect",
  base_path = "/path/to/chronicle/data"
)
```

#### S3 Storage

For Chronicle data stored in S3:

```r
chronicle.reports::chronicle_run_app(
  "connect",
  base_path = "s3://chronicle-bucket/optional-prefix"
)
```

#### Environment Variables

Set `CHRONICLE_BASE_PATH` to avoid the need to pass in the path every time:

```r
Sys.setenv(CHRONICLE_BASE_PATH = "/path/to/chronicle/data")
chronicle.reports::chronicle_run_app("connect")
```

Set `CHRONICLE_DATA_WINDOW` to limit how many days of data the dashboards load on startup. This is useful for improving load times when you have a large amount of historical data:

```r
# Only load the last 90 days of data on startup
Sys.setenv(CHRONICLE_DATA_WINDOW = 90)
chronicle.reports::chronicle_run_app("connect")
```

When unset all available data is loaded by default.

## Available Reports

Chronicle Reports includes two comprehensive dashboards and a usage report. List available reports at any time:

```r
chronicle.reports::chronicle_list_apps()
# Returns: c("connect", "usage", "workbench")
```

### Connect Dashboard

A multi-page dashboard for Posit Connect usage analysis with three main sections:

- **Users**:
  - Overview: Total licensed users, daily active users, publishers with trend visualizations
  - User List: Searchable, filterable table of all users with role and activity details
- **Content**:
  - Overview: Content metrics and trends
  - Content List: Searchable inventory of all published content
- **Usage**:
  - Content Hits: Hit trends and patterns
  - Content Hits by User: Detailed view of content hits per user

Run it: `chronicle_run_app("connect")`

<img width="2509" height="1296" alt="Connect Dashboard showing user overview, content metrics, and usage statistics" src="https://github.com/user-attachments/assets/9a9726ea-22e0-44a5-ae1c-c5a0ea1f1ffa" />


### Workbench Dashboard

A multi-page dashboard for Posit Workbench user analytics:

- **Users**:
  - Overview: Licensed users, daily active users, administrators, and super administrators with trend analysis
  - User List: Searchable, Filterable table showing all users with role and activity information
- **Sessions**:
  - Overview: Sessions started over time by session type, plus startup-duration trends (median and P95) per session type, with date and environment filters; includes total session hours for the selected range
  - Duration: Median session-duration trend by session type and a sessions-by-exit-reason breakdown (one bar per session type, colored by exit reason), with date, environment, and session type filters
  - User Summary: One row per user (with usernames from the latest user list) and session counts pivoted by session type, with date range and environment filters, searchable by username or GUID
  - User Detail: Single-user drill-down with a searchable user selector (labeled by username), totals, a Gantt-style session timeline colored by session type, and a table of that user's sessions

Run it: `chronicle_run_app("workbench")`

<img width="2005" height="1236" alt="Workbench Dashboard displaying user analytics and activity trends" src="https://github.com/user-attachments/assets/072e6dd7-f2a4-444f-ac2b-87f9382a3709" />

### Usage Report

Monthly usage for the last 12 months. Every product ID found in the data is shown at once as its own series: one line per product ID on the active-user charts, and one stacked panel per product ID on the charts that are split by content type or IDE. The product ID ties the usage back to the license it was collected for. Every figure is a calendar-month count:

- **Active users**: distinct users who hit Connect content (authenticated visitors only) or started a Workbench session
- **Content hits**: Connect hits, split into authenticated and anonymous, or grouped by content type
- **Content deployments**: Connect deployments by content type, either every deployment (including redeploys) or the number of unique content items deployed
- **Sessions started**: Workbench sessions by IDE
- **Servers running**: for Connect and Workbench, a daily chart per product ID of how many servers were running, from Chronicle's heartbeats. A shaded band shows the minimum to maximum over the day, and a line the median. A product ID has points only from its first to its last heartbeat, so one that stops reporting (for example, an old license) simply ends; a gap in between shows as 0. This chart is daily rather than monthly, and runs up to the day before the report's as-of date (the day it was built, also for a report rebuilt from a downloaded file), or to the last day with heartbeats if that is earlier.

Run it: `chronicle_run_app("usage")`

The **Download data (JSON)** button saves a small file of the monthly counts behind the charts. It holds only aggregates keyed by month (or day, for servers) and product ID (plus content type and IDE where charted), with no user, content or host identifiers. The report can be rebuilt from that file alone:

```r
# Build the monthly tables from Chronicle data and export them
tables <- chronicle.reports::chronicle_usage_data("/path/to/chronicle/data")
chronicle.reports::chronicle_usage_to_json(tables, "chronicle-usage.json")

# Rebuild the report from an exported file
Sys.setenv(CHRONICLE_USAGE_FILE = "chronicle-usage.json")
chronicle.reports::chronicle_run_app("usage")
```

The current month is still in progress, so it is marked with an asterisk and will usually look lower than a complete month.


## Publishing to Posit Connect

Deploy Chronicle Reports dashboards to Posit Connect for organization-wide access.

### Deploy directly from GitHub

The chronicle-reports repository includes manifest files for direct deployment from GitHub to Posit Connect. Refer to the [Posit Connect documentation](https://docs.posit.co/connect/user/git-backed) for detailed instructions.

You will need to define the `CHRONICLE_BASE_PATH` environment variable in Connect to point to your Chronicle data location. This may be set [globally](https://docs.posit.co/connect/admin/process-management/#example-environment-variables) or [per-application](https://docs.posit.co/connect/user/content-settings/#content-vars).


### Create your own deployment

Alternatively, create a custom Shiny application and deploy it to Posit Connect.

#### Step 1: Create Project Directory

Create a directory with an `app.R` file:

```bash
mkdir chronicle-connect-report
cd chronicle-connect-report
```

Create `app.R`:

```r
# app.R
chronicle.reports::chronicle_run_app(
  "connect",
  base_path = "/path/to/chronicle/data"
)
```

#### Step 2: Deploy to Connect

```r
# install.packages("rsconnect")
rsconnect::deployApp(
  appDir = "chronicle-connect-report",
  appFiles = c("app.R")
)
```

#### Step 3: Configure Environment Variable (Recommended)

Instead of hard coding the path, configure it in the Posit Connect UI:

1. Navigate to your deployed application in Connect
2. Go to the "Vars" panel
3. Add environment variable: `CHRONICLE_BASE_PATH = /path/to/chronicle/data`
4. Optionally add `CHRONICLE_DATA_WINDOW` to limit how many days of data the dashboard loads (e.g., `90` for the last 90 days)

Then simplify your `app.R`:

```r
# app.R
chronicle.reports::chronicle_run_app("connect")
```

#### Granting access to Chronicle data

The deployed content must be able to read the Chronicle data files on the Connect server. By default, Chronicle writes its data files with group-only permissions. Rather than loosening those permissions, a Connect admin can configure the content to [run as](https://docs.posit.co/connect/admin/process-management/#runas) a Unix account that belongs to the group that owns the Chronicle data.

## Sample Data

Use `chronicle_sample_data()` to explore Chronicle Reports without access to real Chronicle data. The sample covers about six months of Connect and Workbench activity, including product IDs, content types and deployments. By default, the function creates the sample once in a temporary directory and reuses it until the R session ends.

Sample data includes realistic user roles (viewers, publishers, administrators), environments (Production, Development, Staging), and usage data.

### Using Sample Data

```r
# Get path to sample data
sample_path <- chronicle.reports::chronicle_sample_data()

# List available metrics
chronicle.reports::chronicle_list_data(sample_path)

# Run an app with sample data
chronicle.reports::chronicle_run_app("connect", base_path = sample_path)

# Load and explore sample data
data <- chronicle.reports::chronicle_data("connect/user_totals", sample_path)
data |> dplyr::collect()
```

R removes the temporary sample when the session ends. To keep a sample across sessions, supply a dedicated directory, for example `chronicle_sample_data(base_path = "~/chronicle-sample")`.

The function creates the sample in a new or empty directory and reuses a compatible sample. For any other nonempty directory, including an older sample that lacks the required folders, the function stops without changing anything. Choose a new path to keep those files. **Setting `refresh = TRUE` deletes the entire directory, including unrelated files, before creating a new sample.**

## Data Access for Custom Analysis

Beyond pre-built dashboards, Chronicle Reports provides functions for accessing Chronicle data programmatically to build custom analyses and reports.

### Curated Metrics (Recommended)

Use `chronicle_data()` to access curated metrics. These are pre-processed datasets optimized for common analyses:

```r
# Load a curated metric
data <- chronicle.reports::chronicle_data(
  "connect/user_totals",
  base_path = "/path/to/chronicle/data"
)

# Works seamlessly with dplyr
library(dplyr)
data |>
  filter(date >= as.Date("2024-01-01")) |>
  collect()
```

List all available curated metrics:

```r
chronicle.reports::chronicle_list_data(base_path = "/path/to/chronicle/data")

# Returns:
[1] "connect/content_list"
[2] "connect/content_totals"
[3] "connect/content_hits_totals"
[4] "connect/content_hits_totals_by_user"
[5] "connect/user_list"
[6] "connect/user_totals"
[7] "workbench/session_duration"
[8] "workbench/session_start_totals"
[9] "workbench/session_start_totals_by_user"
[10] "workbench/user_list"
[11] "workbench/user_totals"
```

### Raw Metrics (Advanced)

Use `chronicle_raw_data()` for granular control over raw Chronicle metrics:

```r
# Load raw daily metrics
data <- chronicle.reports::chronicle_raw_data(
  "connect_users",
  base_path = "/path/to/chronicle/data",
  frequency = "daily"
)

# Load specific date range
data <- chronicle.reports::chronicle_raw_data(
  "connect_users",
  base_path = "/path/to/chronicle/data",
  frequency = "daily",
  ymd = list(year = 2024, month = 1, day = 15)
)
```

List all available raw metrics:

```r
chronicle.reports::chronicle_list_raw_data(
  base_path = "/path/to/chronicle/data",
  frequency = "daily"
)
```

## Building Custom Reports

Power users can build custom reports by copying and modifying existing dashboards.

### Copy Existing App as Template

```r
# Copy an existing app as a starting point
file.copy(
  system.file("apps/connect", package = "chronicle.reports"),
  "my-custom-report",
  recursive = TRUE
)

# Modify the code in my-custom-report/app.R

# Test your custom app
shiny::runApp("my-custom-report")
```

## Using Posit Assistant

[Posit Assistant](https://assistant.posit.co/) is Posit's AI data analysis assistant. It
runs in [Positron](https://assistant.posit.co/docs/downloads/positron),
[RStudio](https://assistant.posit.co/docs/downloads/rstudio), or your
[terminal](https://assistant.posit.co/docs/downloads/tui), and makes it easy to explore
Chronicle data interactively and to build or modify reports with AI.

This repository ships an [`AGENTS.md`](AGENTS.md) file that Posit Assistant loads
automatically at the start of every conversation. It gives the assistant accurate context.

### Getting started

1. [Set up Posit Assistant](https://assistant.posit.co/docs/getting-started/) if you
   haven't already.
2. Open this repository in your IDE (or start the assistant in the repository directory)
   and trust the workspace if prompted — `AGENTS.md` only loads in trusted workspaces.
3. Start an R session and load the package and some data to explore:

   ```r
   library(devtools)
   load_all()

   # Sample data lets you explore without a real Chronicle deployment.
   # If you have Chronicle installed you can skip this step and
   # use your Chronicle data directory as the path variable
   sample_path <- chronicle_sample_data()

   # Load a curated metric so the assistant can inspect its columns and types
   connect_users <- chronicle_data("connect/user_list", sample_path) |>
     dplyr::collect()
   ```

4. Open Posit Assistant and start asking questions. The assistant works best once data is
   loaded into your session, so it can inspect columns and run code against it.

### Example prompts for analyzing data

- "Using `sample_path`, which licensed Connect users haven't been active in the last 30
  days? I want to find seats we could reclaim."
- "Find Connect content with zero hits in the last 30 days — who owns it, and when was it
  last deployed? I'm looking for cleanup candidates."
- "Who are our most impactful publishers? Rank content owners by the total unique audience
  their content reaches, joining `connect/content_list`, `connect/content_hits_totals`,
  and `connect/user_list`."
- "Compare Connect and Workbench user lists: who is active in both products, and who uses
  Workbench heavily but never publishes to Connect?"
- "What R and Python versions is our deployed content running on? Show the spread from
  `connect/content_list` so we can plan runtime upgrades."

### Example prompts for building or altering reports

- "Add a license utilization value box to the Connect overview: 30-day active users as a
  percentage of licensed seats, with a trend chart."
- "Change the users trend chart in `inst/apps/connect/app.R` to a 7-day rolling average."
- "Add a stale content table to the Connect content page: items with no hits in the last
  30 days, showing owner and last-deployed date."
- "Copy the connect app as a template and start a new report focused on content ownership
  and orphaned content."

For larger changes, consider starting with `/plan` (Plan Mode), which has the assistant
explore the codebase and write a plan before touching code.

The assistant respects the conventions documented in [`AGENTS.md`](AGENTS.md).

## License

MIT License. See LICENSE file for details.
