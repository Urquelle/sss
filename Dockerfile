# Build-Stage: Kompilierung der Programme
# FROM debian:bookworm-slim AS erstellen
FROM mdashnet/mingw AS erstellen

WORKDIR /entwicklung

# Installiere nur die notwendigen MinGW-Pakete
# RUN apt-get update && \
#     apt-get install -y --no-install-recommends \
#     gcc-mingw-w64-x86-64 \
#     && apt-get clean && \
#     rm -rf /var/lib/apt/lists/*

# Kopiere die Quelldateien
COPY . .

# Kompiliere sss.c zu sss.exe mit PDB-Datei
RUN x86_64-w64-mingw32-gcc -O0 -g -Wno-pointer-to-int-cast -DSSS_SYNTAX_ANALYSE -D_CRT_SECURE_NO_WARNINGS \
    -I/entwicklung/q -I/entwicklung/t \
    /entwicklung/b/sss.c \
    -o sss.exe \
    -luser32 -lkernel32 -lmsvcrt \
    -Xlinker -pdb=sss.pdb \
    && rm -f *.o

# Kompiliere qs.c zu qs.exe mit PDB-Datei
RUN x86_64-w64-mingw32-gcc -O0 -g -Wno-pointer-to-int-cast -DSSS_SYNTAX_ANALYSE -D_CRT_SECURE_NO_WARNINGS \
    -I/entwicklung/q -I/entwicklung/t \
    /entwicklung/t/qs.c \
    -o qs.exe \
    -luser32 -lkernel32 -lmsvcrt \
    -Xlinker -pdb=qs.pdb \
    && rm -f *.o

# Debugging: Zeige erzeugte Dateien
RUN echo "Erzeugte Dateien nach Kompilierung:" && ls -l .

# FROM scratch
FROM debian:bookworm-slim

# Setze das Arbeitsverzeichnis
WORKDIR /entwicklung

# Erstelle das Zielverzeichnis
RUN mkdir -p /entwicklung/e

# Kopiere die kompilierten EXE- und PDB-Dateien aus der Build-Stage
COPY --from=erstellen /entwicklung/sss.exe /q/sss.exe
COPY --from=erstellen /entwicklung/qs.exe /q/qs.exe
COPY --from=erstellen /entwicklung/sss.pdb /q/sss.pdb
COPY --from=erstellen /entwicklung/qs.pdb /q/qs.pdb

# Debugging: Zeige Dateien in der finalen Stage
RUN echo "Dateien in der finalen Stage:" && ls -l /q

# Kein Einstiegspunkt, da es sich um Windows-EXEs handelt
CMD ["/bin/bash"]
