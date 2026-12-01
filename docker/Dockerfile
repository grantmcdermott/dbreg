# R test runner for dbreg with client drivers for every backend in compose.yml
FROM rocker/r-ver:4.5

ARG SIMBA_SPARK_VERSION=2.9.2/SimbaSparkODBC-2.9.2.1008-Debian-64bit.zip

RUN apt-get update && apt-get install -y --no-install-recommends \
      curl ca-certificates gnupg unzip libpq-dev libmariadb-dev libmysqlclient21 unixodbc unixodbc-dev libsasl2-modules-gssapi-mit \
 # Microsoft ODBC Driver 18 for SQL Server
 && curl -fsSL https://packages.microsoft.com/config/ubuntu/24.04/packages-microsoft-prod.deb -o /tmp/ms.deb \
 && dpkg -i /tmp/ms.deb && apt-get update \
 && ACCEPT_EULA=Y apt-get install -y --no-install-recommends msodbcsql18 \
 # Simba Spark ODBC driver (the driver Databricks ships; also talks to a Spark Thrift server)
 && curl -fsSL "https://databricks-bi-artifacts.s3.us-east-2.amazonaws.com/simbaspark-drivers/odbc/${SIMBA_SPARK_VERSION}" -o /tmp/spark.zip \
 && unzip -q /tmp/spark.zip -d /tmp/spark && find /tmp/spark -name '*.zip' -exec unzip -q -o {} -d /tmp/spark \; \
 && apt-get install -y --no-install-recommends $(find /tmp/spark -name '*.deb' | head -1) \
 && printf '[Simba Spark ODBC Driver]\nDriver=/opt/simba/spark/lib/64/libsparkodbc_sb64.so\n' >> /etc/odbcinst.ini \
 && rm -rf /tmp/ms.deb /tmp/spark* /var/lib/apt/lists/*

# Package dependencies and DB clients: current P3M binaries (rocker pins its
# repo to the R release's snapshot, which can lag DESCRIPTION's minimums)
RUN echo 'options(repos = c(CRAN = "https://p3m.dev/cran/__linux__/noble/latest"))' >> /usr/local/lib/R/etc/Rprofile.site \
 && install2.r --error \
      DBI duckdb Formula generics glue MASS Matrix tinyplot \
      fixest RSQLite tinytest pkgload binsreg \
      RPostgres RMariaDB odbc

WORKDIR /dbreg
ENV DBREG_TEST_BACKENDS=all \
    DBREG_PG_HOST=postgres DBREG_MYSQL_HOST=mysql DBREG_MARIADB_HOST=mariadb \
    DBREG_MSSQL_HOST=sqlserver DBREG_SPARK_HOST=spark
# run_test_file() records failures rather than erroring: exit nonzero on any
CMD ["Rscript", "-e", "pkgload::load_all(); r = tinytest::run_test_file('inst/tinytest/test_backends.R'); print(r); quit(status = as.integer(any(!as.logical(r))))"]
