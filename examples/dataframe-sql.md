# SQL queries with `dataframe-sql`

Oftentimes query logic is more simply expressed or familiarly expressed as SQL query. In recognition of this, most dataframe allow users to query or ingest data with SQL. `dataframe-sql` gives Haskell dataframes the same affordance. The package works with various databases and flavours of SQL so you can ingest data from anywhere into a dataframe.

```haskell
-- cabal: build-depends: dataframe, dataframe-sql, text
-- cabal: default-extensions: DataKinds, OverloadedStrings, TypeApplications
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified DataFrame as D
import DataFrame ((|>))
import qualified DataFrame.Functions as F
import DataFrame.Sql.DuckDB (SqlFragment, ducksql, ident)
import qualified DataFrame.Typed as DT
```

## Querying Parquet files

DuckDB can query Parquet and CSV files directly. Any Haskell scalar inside
`#{...}` is bound as a prepared-statement parameter rather than concatenated
into the SQL string.

```haskell
minWidth = 3.5 :: Double

wide <- DuckDB.query [ducksql|
    SELECT "sepal.length" AS sepal_length,
           "sepal.width"  AS sepal_width,
           "petal.length" AS petal_length,
           variety
    FROM './examples/data/iris.parquet'
    WHERE "sepal.width" > #{minWidth}
    ORDER BY sepal_width DESC
    LIMIT 10
  |]

wide
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="3#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["sepal_length","sepal_width","petal_length","variety"],"types":["Double","Double","Double","Text"],"rows":[["5.7","4.4","1.5","Setosa"],["5.5","4.2","1.4","Setosa"],["5.2","4.1","1.5","Setosa"],["5.8","4.0","1.2","Setosa"],["5.4","3.9","1.7","Setosa"],["5.4","3.9","1.3","Setosa"],["5.7","3.8","1.7","Setosa"],["5.1","3.8","1.5","Setosa"],["5.1","3.8","1.9","Setosa"],["5.1","3.8","1.6","Setosa"]],"total":10}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Interactive queries with widgets

Because Sabela re-runs dependent cells when a widget changes, you can wire
widgets directly into SQL parameters and `[sqlFrag| ... |]` fragments. Below,
`varietyFilter` builds a reusable predicate and `ident` quotes the chosen
measurement column safely.

```haskell
varietyFilter :: Text -> SqlFragment
varietyFilter "All" = [sqlFrag| TRUE |]
varietyFilter v     = [sqlFrag| variety = #{v} |]
```

```haskell
selected  <- mkWidget (dropdown "variety" ["All", "Setosa", "Versicolor", "Virginica"] "All")
metric    <- mkWidget (dropdown "metric" ["petal.length", "petal.width", "sepal.length", "sepal.width"] "petal.length")
minTenths <- mkWidget (slider "min_sepal_width_x10" (28 :: Int) 20 44)

minW = fromIntegral minTenths / 10.0 :: Double
col  = ident (T.pack metric)
flt  = varietyFilter (T.pack selected)

res <- DuckDB.query [ducksql|
      SELECT variety,
             count(*)               AS n,
             round(min(#{col}), 2)  AS min_val,
             round(avg(#{col}), 2)  AS avg_val,
             round(max(#{col}), 2)  AS max_val
      FROM './examples/data/iris.parquet'
      WHERE #{flt} AND "sepal.width" >= #{minW}
      GROUP BY variety
      ORDER BY avg_val DESC
    |]

display res
```

> <!-- scripths:mime text/plain -->
> <!-- MIME:text/html -->
> <div id='sw_6_variety'></div><script>/*sabela:runtime:widgets*/sabelaDropdown({elId:"sw_6_variety",cid:6,name:"variety",options:["All","Setosa","Versicolor","Virginica"],value:"All"});</script>
> <!-- MIME:text/html -->
> <div id='sw_6_metric'></div><script>/*sabela:runtime:widgets*/sabelaDropdown({elId:"sw_6_metric",cid:6,name:"metric",options:["petal.length","petal.width","sepal.length","sepal.width"],value:"petal.length"});</script>
> <!-- MIME:text/html -->
> <div id='sw_6_min_sepal_width_x10'></div><script>/*sabela:runtime:widgets*/sabelaSlider({elId:"sw_6_min_sepal_width_x10",cid:6,name:"min_sepal_width_x10",min:20,max:44,value:28});</script>
> <!-- MIME:text/html -->
> <div class="sabela-grid" data-frame-slot="6#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["variety","n","min_val","avg_val","max_val"],"types":["Text","Int64","Double","Double","Double"],"rows":[["Virginica","39","4.8","5.63","6.7"],["Versicolor","29","3.6","4.47","5.0"],["Setosa","49","1.0","1.47","1.9"]],"total":3}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Querying in-memory DataFrames

You can splice an existing `DataFrame` (or `TypedDataFrame`) into `FROM #{df}`
or `JOIN #{df2}`. Since dataframes are arrow compatible, DuckDB reads the columns over the Arrow C Data Interface
without writing temporary files to disk.

Here we derive `petal_area` in Haskell and aggregate it in DuckDB:

```haskell
iris <- D.readParquet "./examples/data/iris.parquet"

withArea =
  iris
    |> D.derive "petal_area" (F.col @Double "petal.length" * F.col @Double "petal.width")
```

```haskell
DuckDB.query [ducksql|
    SELECT variety,
           round(avg(petal_area), 2) AS mean_petal_area,
           round(max(petal_area), 2) AS max_petal_area,
           count(*)                  AS n
    FROM #{withArea}
    GROUP BY variety
    ORDER BY mean_petal_area DESC
  |]
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="9#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["variety","mean_petal_area","max_petal_area","n"],"types":["Text","Double","Double","Int64"],"rows":[["Virginica","11.3","15.87","50"],["Versicolor","5.72","8.64","50"],["Setosa","0.37","0.96","50"]],"total":3}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Typed query results

`DuckDB.queryTyped` checks the returned column names and types against a
type-level schema and hands back a `TypedDataFrame`. Note that DuckDB
`HUGEINT` results (such as `sum` over `BIGINT`) decode as `Double` over Arrow,
so cast to `BIGINT` if you want `Int64`.

```haskell
type VarietySummary =
  '[ '("variety", Text)
   , '("n", Int64)
   , '("mean_petal_len", Double)
   ]

typedSummary <- DuckDB.queryTyped @VarietySummary [ducksql|
    SELECT variety,
           count(*)                     AS n,
           round(avg("petal.length"), 2) AS mean_petal_len
    FROM './examples/data/iris.parquet'
    GROUP BY variety
    ORDER BY variety
  |]

DT.thaw typedSummary
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="11#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["variety","n","mean_petal_len"],"types":["Text","Int64","Double"],"rows":[["Setosa","50","1.46"],["Versicolor","50","4.26"],["Virginica","50","5.55"]],"total":3}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Persistent temp tables across cells

Outside Sabela, `DuckDB.query` and `DuckDB.exec` open a fresh `:memory:`
connection per call unless you pass an explicit handle or call
`setDefaultConnection`. Inside Sabela, the default connection is already set up
for the session, so DDL in one cell is visible in the cells below it.

```haskell
DuckDB.exec [ducksql|
    CREATE OR REPLACE TEMP TABLE iris_high_petal AS
    SELECT variety, "petal.length" AS petal_length, "petal.width" AS petal_width
    FROM './examples/data/iris.parquet'
    WHERE "petal.length" > 4.0
  |]
```

```haskell
DuckDB.query [ducksql|
    SELECT variety,
           count(*)                   AS n,
           round(avg(petal_length), 2) AS avg_len,
           round(avg(petal_width), 2)  AS avg_wid
    FROM iris_high_petal
    GROUP BY variety
    ORDER BY n DESC
  |]
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="14#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["variety","n","avg_len","avg_wid"],"types":["Text","Int64","Double","Double"],"rows":[["Virginica","50","5.55","2.03"],["Versicolor","34","4.52","1.41"]],"total":2}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Querying other databases with ADBC

`DataFrame.Sql.ADBC` connects to external databases through Apache Arrow ADBC
(SQLite, PostgreSQL, BigQuery, Snowflake, Arrow Flight SQL, or DuckDB) and
streams results straight into `DataFrame`s using the same `[sql| ... |]`
quasiquoter.

### SQLite in memory (with bulk ingestion)

`ADBC.withConnection` opens a scoped ADBC connection. Below, we ingest our
`withArea` DataFrame into an in-memory SQLite table with `ADBC.ingestWith` and
query it back with `[sql| ... |]`.
```haskell
-- If you don't have sqlite drivers installed you can install them
-- by uncommenting the lines below.
-- :! curl -LsSf https://dbc.columnar.tech/install.sh | sh
-- :! dbc install --level user sqlite

import qualified DataFrame.Sql.ADBC as ADBC

minArea = 1.0 :: Double

sqliteSummary <- ADBC.withConnection (ADBC.SQLite ADBC.sqliteMemory) $ \conn -> do
    _ <- ADBC.ingestWith conn (ADBC.tableRef "iris_area") ADBC.IngestCreate withArea
    ADBC.queryWith conn [sql|
        SELECT variety,
               count(*)                  AS n,
               round(avg(petal_area), 2) AS mean_petal_area
        FROM iris_area
        WHERE petal_area > #{minArea}
        GROUP BY variety
        ORDER BY mean_petal_area DESC
      |]

sqliteSummary
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="16#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["variety","n","mean_petal_area"],"types":["Text","Int64","Double"],"rows":[["Virginica","50","11.3"],["Versicolor","50","5.72"]],"total":2}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

### BigQuery public datasets (plus local DuckDB)

BigQuery hosts public datasets under `bigquery-public-data.*` that are free to
query under the BigQuery free tier. Google's BigQuery API still requires a GCP
billing project ID and credentials even for public tables, so set
`GOOGLE_CLOUD_PROJECT` and run `gcloud auth application-default login` before
running the query below.

Once rows come back from BigQuery as a `DataFrame`, you can aggregate or join
them locally in DuckDB with `FROM #{cities}` without another round trip.
```haskell
import System.Environment (lookupEnv)

do
  mProject <- lookupEnv "GOOGLE_CLOUD_PROJECT"
  case mProject of
    Nothing ->
      display $ md "Set `GOOGLE_CLOUD_PROJECT` (with `gcloud auth application-default login`) to run the BigQuery public dataset query."
    Just projectId -> do
      let bq = ADBC.BigQueryConfig
                 (T.pack projectId)
                 (Just "utility_us")
                 (Just "US")
                 ADBC.BqAuthAppDefaultCredentials
      cities <- ADBC.queryOn (ADBC.BigQuery bq) [sql|
          SELECT name,
                 area_type,
                 CAST(area_land_meters AS FLOAT64) AS area_land_meters
          FROM `bigquery-public-data.utility_us.us_cities_area`
          ORDER BY area_land_meters DESC
          LIMIT 20
        |]
      summary <- DuckDB.query [ducksql|
          SELECT area_type,
                 count(*)                              AS n_cities,
                 round(avg(area_land_meters) / 1e6, 1) AS avg_sq_km
          FROM #{cities}
          GROUP BY area_type
          ORDER BY n_cities DESC
        |]
      display summary
```

> <!-- scripths:mime text/markdown -->
> Set `GOOGLE_CLOUD_PROJECT` (with `gcloud auth application-default login`) to run the BigQuery public dataset query.
