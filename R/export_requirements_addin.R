export_requirements_addin <- function() {

  # rstudioapi muss vorhanden sein
  if (!requireNamespace("rstudioapi", quietly = TRUE)) {
    stop("Bitte 'rstudioapi' installieren.")
  }

  # Geladene Pakete holen (nur otherPkgs)
  pkgs <- sessionInfo()$otherPkgs

  # Abbruch, wenn keine Pakete geladen sind
  if (is.null(pkgs) || length(pkgs) == 0) {
    message("Keine Pakete in sessionInfo()$otherPkgs gefunden.")
    return(invisible(FALSE))
  }

  # Default Zielordner ist das aktuelle Working Directory
  target_dir <- getwd()

  # Wenn RStudio verfügbar ist, Ordner der aktiven Datei nehmen
  if (rstudioapi::isAvailable()) {

    # Aktiven Editor-Kontext holen
    ctx <- rstudioapi::getSourceEditorContext()

    # Wenn eine Datei offen ist, deren Ordner nehmen
    if (!is.null(ctx$path) && nzchar(ctx$path)) {
      target_dir <- dirname(normalizePath(ctx$path))
    } else if (rstudioapi::hasActiveProject()) {
      target_dir <- rstudioapi::getActiveProject()
    }
  }

  # Installer-Ordner anlegen
  installer_dir <- file.path(target_dir, "installer")
  dir.create(installer_dir, showWarnings = FALSE, recursive = TRUE)

  # Dataframe mit Paket und Version bauen
  df <- data.frame(
    Paket   = names(pkgs),
    Version = vapply(pkgs, function(x) as.character(x$Version), character(1)),
    stringsAsFactors = FALSE
  )

  # requirements.txt IM installer-Ordner (immer überschreiben)
  req_file <- file.path(installer_dir, "requirements.txt")

  write.table(
    df,
    file      = req_file,
    sep       = "=",
    quote     = FALSE,
    col.names = FALSE,
    row.names = FALSE
  )

  # requirements_install.R nur anlegen, wenn noch nicht vorhanden
  install_r <- file.path(installer_dir, "requirements_install.R")

  if (!file.exists(install_r)) {

    writeLines(
      c(
        "",
        "# ------------------------------------------------------------",
        "# Pfad dieses Skripts ermitteln (Rscript + RStudio kompatibel)",
        "# ------------------------------------------------------------",
        "this_file <- function() {",
        "  cmdArgs <- commandArgs(trailingOnly = FALSE)",
        "  m <- grep(\"^--file=\", cmdArgs)",
        "  if (length(m) > 0) {",
        "    return(normalizePath(sub(\"^--file=\", \"\", cmdArgs[m])))",
        "  } else if (\"rstudioapi\" %in% installed.packages()[, \"Package\"]) {",
        "    return(normalizePath(rstudioapi::getSourceEditorContext()$path))",
        "  }",
        "  stop(\"Kann Skriptpfad nicht bestimmen.\")",
        "}",
        "",
        "# ------------------------------------------------------------",
        "# Skriptpfad und requirements.txt bestimmen",
        "# ------------------------------------------------------------",
        "skript_pfad <- this_file()",
        "skript_ordner <- dirname(skript_pfad)",
        "req_file <- file.path(skript_ordner, \"requirements.txt\")",
        "",
        "# ------------------------------------------------------------",
        "# remotes installieren, falls nicht vorhanden",
        "# ------------------------------------------------------------",
        "if (!requireNamespace(\"remotes\", quietly = TRUE)) {",
        "  install.packages(\"remotes\", repos = \"https://cran.r-project.org\")",
        "}",
        "",
        "# ------------------------------------------------------------",
        "# requirements.txt einlesen (Format: Paket=Version)",
        "# ------------------------------------------------------------",
        "req <- read.table(",
        "  req_file,",
        "  sep = \"=\",",
        "  stringsAsFactors = FALSE,",
        "  col.names = c(\"Paket\", \"Version\")",
        ")",
        "",
        "# ------------------------------------------------------------",
        "# Aktuelle R-Version für Built-Abgleich bestimmen",
        "# ------------------------------------------------------------",
        "current_r <- paste(R.version$major, R.version$minor, sep = \".\")",
        "",
        "# ------------------------------------------------------------",
        "# Ergebnis-Tabelle vorbereiten",
        "# ------------------------------------------------------------",
        "ergebnis <- data.frame(",
        "  Paket = req$Paket,",
        "  Version = req$Version,",
        "  Aktion = character(nrow(req)),",
        "  stringsAsFactors = FALSE",
        ")",
        "",
        "# ------------------------------------------------------------",
        "# Pakete installieren / prüfen",
        "# ------------------------------------------------------------",
        "for (i in seq_len(nrow(req))) {",
        "  ",
        "  # Paketname speichern",
        "  p <- req$Paket[i]",
        "  ",
        "  # Zielversion speichern",
        "  v_needed <- req$Version[i]",
        "  ",
        "  # ----------------------------------------------------------",
        "  # Sonderfall RDCOMClient → GitHub (nur Windows)",
        "  # ----------------------------------------------------------",
        "  if (identical(p, \"RDCOMClient\")) {",
        "    ",
        "    # Linux/Mac überspringen",
        "    if (.Platform$OS.type != \"windows\") {",
        "      ergebnis$Aktion[i] <- \"Übersprungen (nur Windows/COM)\"",
        "      next",
        "    }",
        "    ",
        "    # devtools installieren falls nötig",
        "    if (!requireNamespace(\"devtools\", quietly = TRUE)) {",
        "      install.packages(\"devtools\", repos = \"https://cran.r-project.org\")",
        "    }",
        "    ",
        "    # Statusmeldung sofort anzeigen",
        "    message(\"→ Installiere RDCOMClient via GitHub\")",
        "    flush.console()",
        "    ",
        "    # GitHub Installation mit sichtbarem Output",
        "    devtools::install_github(",
        "      \"omegahat/RDCOMClient\",",
        "      quiet = FALSE",
        "    )",
        "    ",
        "    ergebnis$Aktion[i] <- \"Installiert via GitHub\"",
        "    next",
        "  }",
        "  ",
        "  # ----------------------------------------------------------",
        "  # Prüfen ob Paket bereits passend installiert ist",
        "  # ----------------------------------------------------------",
        "  if (p %in% rownames(installed.packages())) {",
        "    ",
        "    v_installed <- as.character(packageVersion(p))",
        "    built <- installed.packages()[p, \"Built\"]",
        "    ",
        "    if (v_installed == v_needed && startsWith(built, current_r)) {",
        "      ergebnis$Aktion[i] <- \"Bereits passend\"",
        "      next",
        "    }",
        "  }",
        "  ",
        "  # ----------------------------------------------------------",
        "  # Installation mit sichtbarem Fortschritt starten",
        "  # ----------------------------------------------------------",
        "  message(sprintf(\"→ Installiere %s (%s) ...\", p, v_needed))",
        "  flush.console()",
        "  ",
        "  remotes::install_version(",
        "    package = p,",
        "    version = v_needed,",
        "    repos = \"https://cran.r-project.org\",",
        "    quiet = FALSE,",
        "    dependencies = FALSE,",
        "    upgrade = \"never\"",
        "  )",
        "  ",
        "  ergebnis$Aktion[i] <- \"Installiert / neu kompiliert\"",
        "}",
        "",
        "# ------------------------------------------------------------",
        "# Zusammenfassung ausgeben",
        "# ------------------------------------------------------------",
        "cat(\"\\n✅ Installations-Status:\\n\")",
        "print(ergebnis, row.names = FALSE)",
        "cat(\"\\nFertig.\\n\")"
      ),
      con = install_r,
      useBytes = TRUE
    )
  }

  # PACKAGE_INSTALLER.bat nur anlegen, wenn noch nicht vorhanden
  bat_file <- file.path(installer_dir, "PACKAGE_INSTALLER.bat")

  if (!file.exists(bat_file)) {

    writeLines(
      c(
        "@echo off",
        "setlocal enabledelayedexpansion",
        "",
        "REM --- Optional: Zielversion festlegen (maximal zulässige Version) ---",
        "set \"TARGETVERSION=R-4.5.1\"",
        "",
        "if defined TARGETVERSION (",
        "    for /f \"tokens=2 delims=-\" %%T in (\"%TARGETVERSION%\") do (",
        "        set \"targetVer=%%T\"",
        "    )",
        "    for /f \"tokens=1-3 delims=.\" %%x in (\"!targetVer!\") do (",
        "        set \"targetMajor=%%x\"",
        "        set \"targetMinor=%%y\"",
        "        set \"targetPatch=%%z\"",
        "    )",
        "    set /a targetNum=targetMajor*10000 + targetMinor*100 + targetPatch",
        ")",
        "",
        "REM --- In das Verzeichnis der BAT-Datei wechseln ---",
        "pushd %~dp0",
        "echo Aktuelles Verzeichnis: %CD%",
        "",
        "REM --- Pfad zur R-Script-Datei (relativ zum aktuellen Ordner) ---",
        "set \"RScriptPath=requirements_install.R\"",
        "",
        "REM --- Standardpfad für R durchsuchen ---",
        "set \"RBasePath=C:\\Program Files\\R\"",
        "set \"RScriptExe=\"",
        "set \"RVersion=\"",
        "set \"maxNum=0\"",
        "for /d %%V in (\"%RBasePath%\\R-*\") do (",
        "    if exist \"%%V\\bin\\Rscript.exe\" (",
        "         for /f \"tokens=2 delims=-\" %%A in (\"%%~nxV\") do (",
        "             for /f \"tokens=1-3 delims=.\" %%x in (\"%%A\") do (",
        "                 set \"major=%%x\"",
        "                 set \"minor=%%y\"",
        "                 set \"patch=%%z\"",
        "             )",
        "             set /a currentNum=major*10000 + minor*100 + patch",
        "             if defined TARGETVERSION (",
        "                 if !currentNum! leq !targetNum! if !currentNum! gtr !maxNum! (",
        "                     set \"maxNum=!currentNum!\"",
        "                     set \"RScriptExe=%%V\\bin\\Rscript.exe\"",
        "                     set \"RVersion=%%~nxV\"",
        "                 )",
        "             ) else (",
        "                 if !currentNum! gtr !maxNum! (",
        "                     set \"maxNum=!currentNum!\"",
        "                     set \"RScriptExe=%%V\\bin\\Rscript.exe\"",
        "                     set \"RVersion=%%~nxV\"",
        "                 )",
        "             )",
        "         )",
        "    )",
        ")",
        "",
        "REM --- Falls im Standardpfad nichts gefunden wurde, alternative Suche im Benutzerpfad ---",
        "if \"!RScriptExe!\"==\"\" (",
        "    set \"AltPath=C:\\Users\\%USERNAME%\\AppData\\Local\\Programs\\R\"",
        "    set \"maxNum=0\"",
        "    for /d %%V in (\"!AltPath!\\R-*\") do (",
        "        if exist \"%%V\\bin\\Rscript.exe\" (",
        "             for /f \"tokens=2 delims=-\" %%A in (\"%%~nxV\") do (",
        "                 for /f \"tokens=1-3 delims=.\" %%x in (\"%%A\") do (",
        "                     set \"major=%%x\"",
        "                     set \"minor=%%y\"",
        "                     set \"patch=%%z\"",
        "                 )",
        "                 set /a currentNum=major*10000 + minor*100 + patch",
        "                 if defined TARGETVERSION (",
        "                     if !currentNum! leq !targetNum! if !currentNum! gtr !maxNum! (",
        "                         set \"maxNum=!currentNum!\"",
        "                         set \"RScriptExe=%%V\\bin\\Rscript.exe\"",
        "                         set \"RVersion=%%~nxV\"",
        "                     )",
        "                 ) else (",
        "                     if !currentNum! gtr !maxNum! (",
        "                         set \"maxNum=!currentNum!\"",
        "                         set \"RScriptExe=%%V\\bin\\Rscript.exe\"",
        "                         set \"RVersion=%%~nxV\"",
        "                     )",
        "                 )",
        "             )",
        "        )",
        "    )",
        ")",
        "",
        ":found",
        "if \"!RScriptExe!\"==\"\" (",
        "    echo Fehler: Keine passende Rscript.exe gefunden! Stelle sicher, dass R installiert ist.",
        "    pause",
        "    popd",
        "    exit /b 1",
        ")",
        "",
        "echo Gefundene R-Version: !RVersion!",
        "echo Verwendeter Rscript-Pfad: !RScriptExe!",
        "",
        "REM --- R-Script ausführen ---",
        "\"!RScriptExe!\" \"!RScriptPath!\"",
        "pause",
        "popd",
        "endlocal"
      ),
      con = bat_file,
      useBytes = TRUE
    )
  }

  message("requirements.txt gespeichert: ", req_file)
  invisible(TRUE)
}
