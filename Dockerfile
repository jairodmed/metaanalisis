FROM rocker/shiny:latest

# Dependencias del sistema para compilar metafor, bslib/sass y sus dependencias
RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libblas-dev \
    liblapack-dev \
    gfortran \
    cmake \
    && rm -rf /var/lib/apt/lists/*

# Instalar solo lo que falte y abortar con error claro si algún paquete falla
RUN R -e "paquetes <- c('shiny', 'bslib', 'metafor'); instalar <- setdiff(paquetes, rownames(installed.packages())); if (length(instalar)) install.packages(instalar, repos='https://cloud.r-project.org/'); faltan <- setdiff(paquetes, rownames(installed.packages())); if (length(faltan)) stop('Error: No se pudieron instalar: ', paste(faltan, collapse=', '));"

# Capa adicional para nuevas dependencias (mantiene en caché la capa anterior)
RUN R -e "install.packages('readxl', repos='https://cloud.r-project.org/'); if (!requireNamespace('readxl', quietly=TRUE)) stop('Error al instalar readxl')"

RUN mkdir -p /root/metaanalisis
COPY . /root/metaanalisis/

EXPOSE 3838
CMD ["R", "-e", "shiny::runApp('/root/metaanalisis', host = '0.0.0.0', port = 3838)"]
