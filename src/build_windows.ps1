# =====================================================
#  HOLE2 Windows Build Script (PowerShell + MinGW-w64)
#  Compiles HOLE2 using gfortran/gcc from MinGW-w64
#  Run from the src directory
#
#  .\build_windows.ps1                  build, executables in ..\exe
#  .\build_windows.ps1 -Prefix C:\hole2  build and install in C:\hole2
#
#  The environment variables FC, CC, AR and RANLIB are used for the
#  compiler tools if they are set; otherwise gfortran/gcc from MSYS2
#  (UCRT64) in C:\msys64 are used.
# =====================================================

param([string]$Prefix = "")

$ErrorActionPreference = "Continue"

# --- Configuration ---
if (-not $env:FC -and (Test-Path "C:\msys64\ucrt64\bin")) {
    $env:PATH = "C:\msys64\ucrt64\bin;$env:PATH"
}
$FC = if ($env:FC) { $env:FC } else { "gfortran" }
$CC = if ($env:CC) { $env:CC } else { "gcc" }
$AR = if ($env:AR) { $env:AR } else { "ar" }
$RANLIB = if ($env:RANLIB) { $env:RANLIB } else { "ranlib" }
$FFLAGS = @("-fd-lines-as-comments", "-fbackslash", "-std=legacy", "-static-libgfortran", "-O2")
$CFLAGS = @("-O2")
$LFLAGS = @("-static")
$EXE_DIR = "..\exe"
$LIB_NAME = "hole.a"

foreach ($tool in @($FC, $CC, $AR, $RANLIB)) {
    if (-not (Get-Command $tool -ErrorAction SilentlyContinue)) {
        Write-Host "ERROR: cannot find '$tool'. Install gfortran (see INSTALL.md) or set FC/CC." -ForegroundColor Red
        exit 1
    }
}

Write-Host "==================================================="
Write-Host " HOLE2 Windows Build (MinGW-w64 gfortran)"
$ver = & $FC --version 2>&1 | Select-Object -First 1
Write-Host " Using: $ver"
Write-Host "==================================================="
Write-Host ""

# --- Create exe directory if needed ---
if (!(Test-Path $EXE_DIR)) { New-Item -ItemType Directory -Path $EXE_DIR | Out-Null }
if (!(Test-Path "$EXE_DIR\2dmap")) { New-Item -ItemType Directory -Path "$EXE_DIR\2dmap" | Out-Null }

# --- Step 1: Copy machine_dep for Windows ---
Write-Host "[1/6] Setting up machine_dep.f for Windows..."
Copy-Item -Force "machine_dep.win64" "machine_dep.f"

# --- Step 2: Generate vertim.f (version info) ---
Write-Host "[2/6] Generating vertim.f (version info)..."
# version info is taken from ..\source.apache (same as the Linux/macOS build)
$info = @{}
Get-Content "..\source.apache" | ForEach-Object {
    if ($_ -match '^export\s+(\w+)="(.*)"') { $info[$Matches[1]] = $Matches[2] }
}
@"
      SUBROUTINE VERTIM( RESOUT)
      IMPLICIT NONE
C s/r which gives the date of linking written for Windows build
      INTEGER RESOUT
      WRITE(RESOUT, '(A)') 
     &' ',
     &' For help on HOLE suite see'//
     &'  http://www.holeprogram.org/',
     &' ',
     &' HOLE release $($info.HoleVersion) ($($info.HoleDate)) ',
     &' ',
     &' $($info.HoleBuildDetail) ',
     &' $($info.HoleRestrict) '
      RETURN
      END
"@ | Set-Content -Path "vertim.f" -Encoding ASCII

# --- Step 3: Compile all Fortran source files ---
Write-Host "[3/6] Compiling Fortran sources..."
$FORTRAN_FILES = @(
    "addend", "calper", "cguess", "cirova", "coarea", "concal", "freda",
    "get_rec_commands", "h2dmap", "hcapen", "hcapgr", "helefi", "hocapd",
    "hocapr", "hodotb", "hodotc", "hodotu", "hograp", "holcal", "holeen",
    "hole", "hollin", "holset", "homulf", "honewp", "honewv", "hopegg",
    "horadr", "horchr", "hosetg", "hsbxen", "hsbxmi", "hsurfp", "hydasc",
    "labqpt", "lastf", "linter", "lpause", "machine_dep", "make_pmap",
    "newop", "peg_writeall_header", "ptgen", "qgetbi", "qhsp", "qplot",
    "qpspic", "qpswr", "qpt_conv", "qptdot", "qptins", "qptkin", "qpto",
    "qptras", "qptspl", "qptsyb", "qptvmd", "qptvrm", "qreadi", "qusemx",
    "ratcal", "raten", "ratesc", "rcontr", "readse", "sbdclo", "sbgen",
    "sbgrow", "sphpeg", "sph_process", "sph_process_read", "sphqpc",
    "sphqpu", "sphtri", "ssafn2", "textat", "trisphere", "tsatr", "tsradr",
    "ut_strings", "ut_vector", "vdrcon", "vdset", "vdwdot",
    "vmd_triangles_to_lines", "whatu", "wmolqp", "wpdbsp", "vertim"
)

$failCount = 0
$successCount = 0
foreach ($f in $FORTRAN_FILES) {
    $src = "${f}.f"
    $obj = "${f}.o"
    $output = & $FC $FFLAGS -c $src -o $obj 2>&1
    if ($LASTEXITCODE -ne 0) {
        Write-Host "  FAILED: ${src}" -ForegroundColor Red
        if ($output) { Write-Host "    $output" -ForegroundColor Yellow }
        $failCount++
    } else {
        $successCount++
    }
}
Write-Host "  Compiled: $successCount OK, $failCount FAILED (out of $($FORTRAN_FILES.Count))"

if ($failCount -gt 0) {
    Write-Host ""
    Write-Host "WARNING: $failCount files failed to compile!" -ForegroundColor Yellow
    Write-Host ""
}

# --- Step 4: Compile C sources ---
Write-Host "[4/6] Compiling C sources..."
$output = & $CC $CFLAGS -c hp_flush.c -o hp_flush.o 2>&1
if ($LASTEXITCODE -ne 0) {
    Write-Host "  FAILED: hp_flush.c" -ForegroundColor Red
    if ($output) { Write-Host "    $output" -ForegroundColor Yellow }
    $failCount++
} else {
    Write-Host "  OK: hp_flush.c"
}

# --- Step 5: Create static library ---
Write-Host "[5/6] Creating static library ${LIB_NAME}..."
if (Test-Path $LIB_NAME) { Remove-Item -Force $LIB_NAME }

$objFiles = @()
foreach ($f in $FORTRAN_FILES) {
    if (Test-Path "${f}.o") { $objFiles += "${f}.o" }
}
if (Test-Path "hp_flush.o") { $objFiles += "hp_flush.o" }

& $AR rcv $LIB_NAME $objFiles 2>&1 | Out-Null
if ($LASTEXITCODE -ne 0) { $failCount++ }
& $RANLIB $LIB_NAME 2>&1 | Out-Null
if ($LASTEXITCODE -ne 0) { $failCount++ }
Write-Host "  Created ${LIB_NAME} ($($objFiles.Count) objects)"

# --- Step 6: Link executables ---
Write-Host "[6/6] Linking executables..."

function Link-Program {
    param([string]$Name, [string]$ObjFile, [string]$OutputDir = $EXE_DIR, [switch]$IsC)
    
    $outPath = "$OutputDir\${Name}.exe"
    if ($IsC) {
        $output = & $CC $CFLAGS $LFLAGS sos_triangle.c -O2 -o $outPath -lm 2>&1
    } else {
        $output = & $FC $FFLAGS $LFLAGS $ObjFile $LIB_NAME -o $outPath 2>&1
    }
    if ($LASTEXITCODE -ne 0) {
        Write-Host "  FAILED: ${Name}.exe" -ForegroundColor Red
        if ($output) { Write-Host "    $output" -ForegroundColor Yellow }
        $script:failCount++
    } else {
        $size = (Get-Item $outPath).Length / 1MB
        Write-Host ("  OK: ${Name}.exe ({0:N1} MB)" -f $size)
    }
}

# Core programs
Write-Host "  --- Core Programs ---"
Link-Program "hole" "hole.o"
Link-Program "sph_process" "sph_process.o"
Link-Program "qpt_conv" "qpt_conv.o"
Link-Program "sos_triangle" "" -IsC

# Optional programs
Write-Host "  --- Optional Programs ---"
Link-Program "labqpt" "labqpt.o"
Link-Program "qplot" "qplot.o"
Link-Program "vdwdot" "vdwdot.o"
Link-Program "vmd_triangles_to_lines" "vmd_triangles_to_lines.o"

# 2D map programs
Write-Host "  --- 2D Map Programs ---"
Link-Program "make_post_map" "make_pmap.o" "$EXE_DIR\2dmap"

foreach ($prog in @("bln2gnu", "make_post2gnu", "capost2gnu", "grd2gnu")) {
    $output = & $FC $FFLAGS $LFLAGS "2dmap_with_gnuplot\${prog}.f" $LIB_NAME -o "$EXE_DIR\2dmap\${prog}.exe" 2>&1
    if ($LASTEXITCODE -ne 0) {
        Write-Host "  FAILED: ${prog}.exe" -ForegroundColor Red
        if ($output) { Write-Host "    $output" -ForegroundColor Yellow }
        $failCount++
    } else {
        $size = (Get-Item "$EXE_DIR\2dmap\${prog}.exe").Length / 1MB
        Write-Host ("  OK: ${prog}.exe ({0:N1} MB)" -f $size)
    }
}

if ($failCount -gt 0) {
    Write-Host ""
    Write-Host "Build FAILED: $failCount step(s) failed, see above." -ForegroundColor Red
    exit 1
}

# --- Optional: install under $Prefix (same layout as 'make install-all') ---
if ($Prefix) {
    Write-Host ""
    Write-Host "Installing in $Prefix ..."
    $binDir = Join-Path $Prefix "bin"
    $dataDir = Join-Path $Prefix "share\hole2"
    New-Item -ItemType Directory -Force -Path $binDir, $dataDir | Out-Null
    Copy-Item -Force "$EXE_DIR\*.exe", "$EXE_DIR\2dmap\*.exe" $binDir
    Copy-Item -Recurse -Force "..\rad" $dataDir
    Write-Host "  executables:  $binDir"
    Write-Host "  radius files: $dataDir\rad"
}

Write-Host ""
Write-Host "==================================================="
Write-Host " Build complete!"
Write-Host " Executables are in: $EXE_DIR"
Write-Host "==================================================="
Write-Host ""
Write-Host "Built executables:"
Get-ChildItem "$EXE_DIR\*.exe" 2>$null | ForEach-Object { Write-Host ("  {0} ({1:N1} MB)" -f $_.Name, ($_.Length / 1MB)) }
Write-Host ""
Write-Host "2D map executables:"
Get-ChildItem "$EXE_DIR\2dmap\*.exe" 2>$null | ForEach-Object { Write-Host ("  {0} ({1:N1} MB)" -f $_.Name, ($_.Length / 1MB)) }
