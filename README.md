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

For scheduled email, install [Chronicle Usage Export](#schedule-a-monthly-usage-export) from the Connect Gallery. The package also includes three interactive Shiny apps.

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

The Usage Report shows 12 calendar months of activity by product ID. Each ID corresponds to a license. The active-user charts show one line per product ID. Charts grouped by content type or IDE have a separate panel for each ID. The first four measures are monthly.

- **Active users**: distinct users who hit Connect content (authenticated visitors only) or started a Workbench session
- **Content hits**: Connect hits, split into authenticated and anonymous, or grouped by content type
- **Content deployments**: Connect deployments by content type, either every deployment (including redeploys) or the number of unique content items deployed
- **Sessions started**: Workbench sessions by IDE
- **Servers running** shows the daily range as a shaded band and the median as a line for each Connect or Workbench product ID.

The report counts `server01` in production and `server01` in staging as two servers, even under the same product ID. The JSON contains the counts without host or environment names.

Each heartbeat counts for its five-minute UTC window and the next. If all servers for a product ID go silent and later resume reporting, the chart shows zero for the intervening windows, even when the gap began before the report period. The last possible day on the chart is the UTC day before the report date. The series ends earlier if the product stops reporting.

Run it: `chronicle_run_app("usage")`

The **Download data (JSON)** button saves the monthly usage totals and daily server counts behind the charts. It holds only aggregates keyed by month (or day, for servers) and product ID (plus content type and IDE where charted), with no user, content or host identifiers. The report can be rebuilt from that file alone:

```r
# Build the monthly tables from Chronicle data and export them
tables <- chronicle.reports::chronicle_usage_data("/path/to/chronicle/data")
chronicle.reports::chronicle_usage_to_json(tables, "chronicle-usage.json")

# Rebuild the report from an exported file
Sys.setenv(CHRONICLE_USAGE_FILE = "chronicle-usage.json")
chronicle.reports::chronicle_run_app("usage")
```

The current month is still in progress, so it is marked with an asterisk and will usually look lower than a complete month.

### Schedule a monthly usage export

**Chronicle Usage Export** is an R Markdown report that Connect can render and email on a schedule. It produces the same aggregate JSON as the Shiny Usage Report's **Download data (JSON)** button. You can install it independently of the Shiny app.

Only Connect administrators can see **Chronicle Usage Export** in the Gallery. It requires Posit Connect 2026.08.0 or later with Chronicle enabled. If **Chronicle Reports** is missing from the Gallery, add this feed to your Connect configuration. When configuring feeds, include any default feeds you want to keep. See [Gallery feeds in the Connect Admin Guide](https://docs.posit.co/connect/admin/connect-gallery/#gallery-feeds).

```ini
[GalleryFeed "chronicle"]
Name = "Chronicle Reports"
URL = "https://raw.githubusercontent.com/posit-dev/chronicle-reports/refs/heads/main/extensions.json"
```

#### Install and preview

1. In **Content → Gallery → Chronicle Reports**, click **Add** on **Chronicle Usage Export**. Connect publishes the R Markdown source as a separate content item. Installing it sends no email.
2. Give the report's [run-as account](#granting-access-to-chronicle-data) read access to the raw and curated data under `/var/lib/posit-chronicle/data`. To use a different directory or an S3 prefix, set `CHRONICLE_BASE_PATH` in the report's **Vars** panel. For S3, the scheduled process needs credentials to list the prefix and read its objects.
3. Open the report. Click **Refresh** if you changed the path or permissions. Expand **Inspect the JSON export** or click **Download the JSON export** to review what you would send.

The JSON can contain empty tables before Chronicle collects its first data or when there is no activity in the reporting window. If you expected usage, check the path and read permissions before scheduling delivery.

#### Try one email

If Connect has email configured, open **Settings → Access**. Under **Email**, select **just me** and click **Send**. The only attachment is the JSON file you just reviewed. This sends one message without creating a schedule.

#### Schedule monthly delivery

1. In **Settings → Schedule**, turn on **Render on a schedule**, choose **Monthly**, and set the time zone to **UTC**. We recommend the **second day of each month** to give Chronicle time to collect the previous month's data.
2. Enable **Send email after update**, choose the recipients, and save the schedule. Connect attaches the JSON from each new render. The owner also receives scheduled mail unless they unsubscribe.

Each export covers the previous 11 calendar months and the current month so far. For example, a December 2 export covers January through November and the first part of December. Daily server counts can extend through December 1.

To stop email and keep updating the report, clear **Send email after update**. To stop scheduled renders as well, turn off **Render on a schedule**. Save your changes.

For a pilot with a recipient outside Connect, give a regular Connect user viewer access to the report and select them under **Additional recipients**. They can review the JSON and forward it to the agreed recipient if your organization's policy allows.

For a closer look at individual users, content, or sessions, open the [Connect Dashboard](#connect-dashboard) or the [Workbench Dashboard](#workbench-dashboard).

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

Use `chronicle_sample_data()` to explore Chronicle Reports without access to real Chronicle data. This function creates a temporary directory with about six months of sample metrics for both Connect and Workbench, including product IDs, content types and deployments. Generating it takes a few seconds, and it is cached for the rest of the R session.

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

The sample data is cached per R session and automatically cleaned up. Use `chronicle_sample_data(refresh = TRUE)` to regenerate.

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

## License

MIT License. See LICENSE file for details.
