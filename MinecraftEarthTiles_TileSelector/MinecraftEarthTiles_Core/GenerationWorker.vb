Imports System.Collections.Concurrent
Imports System.Collections.ObjectModel
Imports System.ComponentModel
Imports System.DirectoryServices.AccountManagement
Imports System.Globalization
Imports System.IO
Imports System.Net.Mail
Imports System.Threading

Public Class GenerationWorker
    Implements INotifyPropertyChanged

    Private overpassSemaphore As SemaphoreSlim = New SemaphoreSlim(1, 1)
    Private qgisSemaphore As SemaphoreSlim
    Private qgisWorkerSlots As ConcurrentQueue(Of Integer) = New ConcurrentQueue(Of Integer)()
    Private maxParallelQgisCount As Integer = 1
    Private maxParallelWpCount As Integer = 1
    Private worldPainterSemaphore As SemaphoreSlim
    Private ReadOnly gdalHqSemaphore As SemaphoreSlim = New SemaphoreSlim(1, 1)
    Private ReadOnly qgisWorkspaceInitLock As New Object()
    Private ReadOnly fastVoronoiScriptLock As New Object()
    Private spatialIndexesChecked As Boolean = False
    Private ReadOnly stateSaveLock As New Object()
    Private pendingSelection As Selection = Nothing
    Private qgisBatchCompletedTiles As ConcurrentDictionary(Of String, Boolean) = New ConcurrentDictionary(Of String, Boolean)()
    Private gdalBatchCompletedTiles As ConcurrentDictionary(Of String, Boolean) = New ConcurrentDictionary(Of String, Boolean)()
    Private magickBatchCompletedTiles As ConcurrentDictionary(Of String, Boolean) = New ConcurrentDictionary(Of String, Boolean)()
    Private wpBatchCompletedTiles As ConcurrentDictionary(Of String, Boolean) = New ConcurrentDictionary(Of String, Boolean)()
    Public keepRunning As Boolean = True
    Public IsResuming As Boolean = False

    Public pause As Boolean = False

    Public neuerthread As Thread
    Public cts As CancellationTokenSource = New CancellationTokenSource
    Private myOptions As ParallelOptions = New ParallelOptions()

    Public processList As List(Of Process) = New List(Of Process)

    Public tilesReady As Int32 = 0
    Public maxTiles As Int32 = (ClassWorker.MySelection.TilesList.Count + 3) - ClassWorker.MySelection.VoidTiles

    Public startTime As DateTime = DateTime.Now

    Private Enum BatchFileName
        OsmbatGenerationPrepare
        OsmbatGeneration
        QgisRepairGeneration
        QgisGeneration
        TartoolGeneration
        GdalGeneration
        ImageMagickGeneration
        WpScriptGeneration
        VoidScriptGeneration
        MinutorGeneration
        CleanupGeneration
        CombineGeneration
        MinutorFinalGeneration
        CleanupFinalGeneration
    End Enum

    Public Property hoursLeft As Int32 = 0
    Public Property minutesLeft As Int32 = 0
    Public Property hoursDone As Int32 = 0
    Public Property minutesDone As Int32 = 0

    Private _LatestTile As String = ""
    Public Property LatestTile As String
        Get
            Return _LatestTile
        End Get
        Set(ByVal value As String)
            If Not _LatestTile = value Then
                _LatestTile = value
                OnPropertyChanged("LatestTile")
            End If
        End Set
    End Property

    Private _LatestMessage As String = ""
    Public Property LatestMessage As String
        Get
            Return _LatestMessage
        End Get
        Set(ByVal value As String)
            If Not _LatestMessage = value Then
                _LatestMessage = value
                OnPropertyChanged("LatestMessage")
            End If
        End Set
    End Property

    Private _RefreshPreview As String = ""
    Public Property RefreshPreview As String
        Get
            Return _RefreshPreview
        End Get
        Set(ByVal value As String)
            _RefreshPreview = value
            OnPropertyChanged("RefreshPreview")
        End Set
    End Property

    Private _GenerationComplete = False
    Public Property GenerationComplete As Boolean
        Get
            Return _GenerationComplete
        End Get
        Set(ByVal value As Boolean)
            _GenerationComplete = value
            OnPropertyChanged("GenerationComplete")
        End Set
    End Property

    Public Event PropertyChanged As PropertyChangedEventHandler Implements INotifyPropertyChanged.PropertyChanged

    Protected Sub OnPropertyChanged(ByVal propName As String)
        RaiseEvent PropertyChanged(Me, New PropertyChangedEventArgs(propName))
    End Sub

    Public Property MyGeneration As New List(Of Generation)

    Public Sub New()
        Dim maxCores As Integer = 2
        If Not Int32.TryParse(ClassWorker.MyTilesSettings.NumberOfCores, maxCores) OrElse maxCores < 1 Then
            maxCores = 2
        End If
        myOptions.MaxDegreeOfParallelism = maxCores
        myOptions.CancellationToken = cts.Token

        Dim reqQgis As Integer = 2
        If Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.MaxParallelQGIS) AndAlso Int32.TryParse(ClassWorker.MyTilesSettings.MaxParallelQGIS, reqQgis) Then
            maxParallelQgisCount = Math.Max(1, Math.Min(reqQgis, maxCores))
        Else
            maxParallelQgisCount = Math.Max(1, Math.Min(2, maxCores))
        End If

        qgisSemaphore = New SemaphoreSlim(maxParallelQgisCount, maxParallelQgisCount)
        For slotIdx As Integer = 0 To maxParallelQgisCount - 1
            qgisWorkerSlots.Enqueue(slotIdx)
        Next

        If ClassWorker.MyTilesSettings.ParallelWorldPainterGenerations Then
            Dim reqWp As Integer = maxCores
            If Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.MaxParallelWorldPainter) AndAlso Int32.TryParse(ClassWorker.MyTilesSettings.MaxParallelWorldPainter, reqWp) Then
                maxParallelWpCount = Math.Max(1, Math.Min(reqWp, 16))
            Else
                maxParallelWpCount = Math.Max(1, maxCores)
            End If
        Else
            maxParallelWpCount = 1
        End If
        worldPainterSemaphore = New SemaphoreSlim(maxParallelWpCount, maxParallelWpCount)

        keepRunning = True
        CreateFilesAndFolders()
    End Sub

    Private Sub WaitIfPaused(Tile As Generation)
        While pause = True AndAlso keepRunning
            Tile.Comment = "Pause"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            Threading.Thread.Sleep(2000)
        End While
    End Sub

    Private Function AcquireSemaphoreWithWait(sem As SemaphoreSlim, Tile As Generation, waitMessage As String) As Boolean
        WaitIfPaused(Tile)
        If Not keepRunning Then Return False
        If sem.Wait(0) Then Return True

        Tile.Comment = waitMessage
        WriteLog(Tile.Comment, Tile.TileName)
        LatestMessage = Tile.TileName & ": " & Tile.Comment

        While keepRunning
            WaitIfPaused(Tile)
            If Not keepRunning Then Return False
            If sem.Wait(500) Then Return True
        End While
        Return False
    End Function

    Private Function AcquireQgisSlot(Tile As Generation, ByRef slotId As Integer) As Boolean
        slotId = -1
        If Not AcquireSemaphoreWithWait(qgisSemaphore, Tile, "Waiting for QGIS") Then
            Return False
        End If
        If Not qgisWorkerSlots.TryDequeue(slotId) Then
            slotId = 0
        End If
        Return True
    End Function

    Private Sub ReleaseQgisSlot(slotId As Integer)
        If slotId >= 0 Then
            qgisWorkerSlots.Enqueue(slotId)
        End If
        qgisSemaphore.Release()
    End Sub

    Private Function HasOgr2Ogr() As Boolean
        If String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToQGIS) Then Return False
        Return File.Exists(Path.Combine(ClassWorker.MyTilesSettings.PathToQGIS, "bin", "ogr2ogr.exe"))
    End Function

    Private Sub EnsureShapefileSpatialIndexes()
        If String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToQGIS) Then Return
        Dim ogrInfoExe As String = Path.Combine(ClassWorker.MyTilesSettings.PathToQGIS, "bin", "ogrinfo.exe")
        If Not File.Exists(ogrInfoExe) Then Return

        Dim o4wEnv As String = Path.Combine(ClassWorker.MyTilesSettings.PathToQGIS, "bin", "o4w_env.bat")
        Dim roots As New List(Of String)()
        If Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToQGISProject) Then
            Dim sf = Path.Combine(ClassWorker.MyTilesSettings.PathToQGISProject, "ShapeFiles")
            If Directory.Exists(sf) Then roots.Add(sf)
        End If
        If Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToQGISProjectBathymetryAddon) AndAlso Directory.Exists(ClassWorker.MyTilesSettings.PathToQGISProjectBathymetryAddon) Then
            roots.Add(ClassWorker.MyTilesSettings.PathToQGISProjectBathymetryAddon)
        End If

        For Each rootDir In roots
            IndexShapefilesInDirectory(rootDir, 10L * 1024L * 1024L, ogrInfoExe, o4wEnv)
        Next

        ' In Full Earth mode, also index osm\all shapefiles (>= 1 MB) and build indexed _idx_*.shp + .qix for large .osm files (e.g. multi-GB river.osm)
        If ClassWorker.MyWorldSettings.generateFullEarth AndAlso Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToTempOSM) Then
            Dim allOsmDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToTempOSM, "osm", "all")
            If Directory.Exists(allOsmDir) Then
                IndexShapefilesInDirectory(allOsmDir, 1L * 1024L * 1024L, ogrInfoExe, o4wEnv)
                EnsureOsmAllIndexedShapefiles(allOsmDir, o4wEnv)
            End If
        End If
    End Sub

    Private Sub IndexShapefilesInDirectory(rootDir As String, minBytes As Long, ogrInfoExe As String, o4wEnv As String)
        Try
            For Each shpPath In Directory.GetFiles(rootDir, "*.shp", SearchOption.AllDirectories)
                Try
                    Dim fi As New FileInfo(shpPath)
                    If fi.Length < minBytes Then Continue For
                    Dim qixPath As String = Path.ChangeExtension(shpPath, ".qix")
                    If File.Exists(qixPath) AndAlso File.GetLastWriteTimeUtc(qixPath) >= fi.LastWriteTimeUtc Then Continue For

                    Dim layerName As String = Path.GetFileNameWithoutExtension(shpPath)
                    WriteLog($"Creating spatial index (.qix) for {fi.Name}...")
                    LatestMessage = $"Creating spatial index (.qix) for {fi.Name}..."
                    Dim cmdLine As String = If(File.Exists(o4wEnv),
                        $"/c call ""{o4wEnv}"" && ""{ogrInfoExe}"" -sql ""CREATE SPATIAL INDEX ON \""{layerName}\"""" ""{shpPath}""",
                        $"/c ""{ogrInfoExe}"" -sql ""CREATE SPATIAL INDEX ON \""{layerName}\"""" ""{shpPath}""")
                    Dim psi As New ProcessStartInfo("cmd.exe", cmdLine) With {
                        .CreateNoWindow = True,
                        .WindowStyle = ProcessWindowStyle.Hidden,
                        .UseShellExecute = False
                    }
                    Using p As Process = Process.Start(psi)
                        p.WaitForExit()
                    End Using
                Catch ex As Exception
                    WriteLog($"Spatial index error for {shpPath}: {ex.Message}")
                End Try
            Next
        Catch
        End Try
    End Sub

    Private Function GetOsmLinePointIndexSpecs() As List(Of Tuple(Of String, String, String))
        Return New List(Of Tuple(Of String, String, String)) From {
            Tuple.Create("river", "SELECT osm_id FROM lines WHERE \""other_tags\"" != '%\""intermittent\""=>\""yes\""%' AND \""name\"" != ''", "LINESTRING"),
            Tuple.Create("stream", "SELECT osm_id FROM lines", "LINESTRING"),
            Tuple.Create("highway", "SELECT osm_id FROM lines", "LINESTRING"),
            Tuple.Create("big_road", "SELECT osm_id FROM lines", "LINESTRING"),
            Tuple.Create("middle_road", "SELECT osm_id FROM lines", "LINESTRING"),
            Tuple.Create("small_road", "SELECT osm_id FROM lines", "LINESTRING"),
            Tuple.Create("border", "SELECT osm_id FROM lines", "LINESTRING"),
            Tuple.Create("stateborder", "SELECT osm_id FROM lines", "LINESTRING"),
            Tuple.Create("aerodrome", "SELECT osm_id FROM points", "POINT"),
            Tuple.Create("volcano", "SELECT osm_id FROM points", "POINT")
        }
    End Function

    Private Sub EnsureOsmAllIndexedShapefiles(allOsmDir As String, o4wEnv As String)
        If Not HasOgr2Ogr() Then Return
        Dim ogr2ogrExe As String = Path.Combine(ClassWorker.MyTilesSettings.PathToQGIS, "bin", "ogr2ogr.exe")

        For Each spec In GetOsmLinePointIndexSpecs()
            Dim stem As String = spec.Item1
            Dim sqlExpr As String = spec.Item2
            Dim geomType As String = spec.Item3
            Dim srcOsm As String = Path.Combine(allOsmDir, $"{stem}.osm")
            If Not File.Exists(srcOsm) Then Continue For

            Try
                Dim osmInfo As New FileInfo(srcOsm)
                ' Skip empty.osm (~97 bytes) or tiny files (< 512 KB) where direct .osm read is already instant
                If osmInfo.Length < 512L * 1024L Then Continue For

                Dim outShp As String = Path.Combine(allOsmDir, $"_idx_{stem}.shp")
                Dim outQix As String = Path.Combine(allOsmDir, $"_idx_{stem}.qix")
                If File.Exists(outShp) AndAlso File.Exists(outQix) AndAlso File.GetLastWriteTimeUtc(outShp) >= osmInfo.LastWriteTimeUtc Then
                    Continue For
                End If

                Dim mbSize As Double = Math.Round(osmInfo.Length / (1024.0 * 1024.0), 1)
                WriteLog($"Indexing {stem}.osm ({mbSize} MB) -> _idx_{stem}.shp + .qix...")
                LatestMessage = $"Indexing {stem}.osm ({mbSize} MB) for fast QGIS queries..."

                Dim ogrArgs As String = $"""{ogr2ogrExe}"" -overwrite -f ""ESRI Shapefile"" -lco SPATIAL_INDEX=YES ""{outShp}"" ""{srcOsm}"" -sql ""{sqlExpr}"" -nlt {geomType}"
                Dim cmdLine As String = If(File.Exists(o4wEnv),
                    $"/c call ""{o4wEnv}"" && set GDAL_CACHEMAX=512 && {ogrArgs}",
                    $"/c set GDAL_CACHEMAX=512 && {ogrArgs}")
                Dim psi As New ProcessStartInfo("cmd.exe", cmdLine) With {
                    .CreateNoWindow = True,
                    .WindowStyle = ProcessWindowStyle.Hidden,
                    .UseShellExecute = False
                }
                Using p As Process = Process.Start(psi)
                    p.WaitForExit()
                End Using

                Dim outDbf As String = Path.Combine(allOsmDir, $"_idx_{stem}.dbf")
                If File.Exists(outDbf) Then
                    Try
                        File.Delete(outDbf)
                    Catch
                    End Try
                End If
            Catch ex As Exception
                WriteLog($"Error indexing {srcOsm}: {ex.Message}")
            End Try
        Next
    End Sub

    Private Function GetQgisWorkersRoot() As String
        If Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToTempOSM) Then
            Return Path.Combine(ClassWorker.MyTilesSettings.PathToTempOSM, "qgis_workers")
        End If
        Return Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "qgis_workers")
    End Function

    Private Sub CleanupQgisWorkers()
        If ClassWorker.MyTilesSettings.keepQgisWorkers Then Return
        Dim workersRoot As String = GetQgisWorkersRoot()
        If Not Directory.Exists(workersRoot) Then Return
        Try
            For Each workerDir In Directory.GetDirectories(workersRoot)
                ' Safely remove junctions (ReparsePoint) first without touching target data folders
                For Each subDir In Directory.GetDirectories(workerDir)
                    Try
                        Dim attrs = File.GetAttributes(subDir)
                        If (attrs And FileAttributes.ReparsePoint) <> 0 Then
                            Directory.Delete(subDir, False)
                        Else
                            Directory.Delete(subDir, True)
                        End If
                    Catch ex As Exception
                        WriteLog($"CleanupQgisWorkers subDir {subDir}: {ex.Message}")
                    End Try
                Next
                For Each f In Directory.GetFiles(workerDir)
                    Try
                        File.Delete(f)
                    Catch ex As Exception
                        WriteLog($"CleanupQgisWorkers file {f}: {ex.Message}")
                    End Try
                Next
                Try
                    Directory.Delete(workerDir, False)
                Catch ex As Exception
                    WriteLog($"CleanupQgisWorkers dir {workerDir}: {ex.Message}")
                End Try
            Next
            Try
                If Directory.GetFileSystemEntries(workersRoot).Length = 0 Then
                    Directory.Delete(workersRoot, False)
                End If
            Catch
            End Try
            WriteLog($"Cleaned up temporary QGIS worker folders in {workersRoot}")
        Catch ex As Exception
            WriteLog($"CleanupQgisWorkers error: {ex.Message}")
        End Try
    End Sub

    Private Function PrepareIsolatedQgisWorkspace(slotId As Integer) As String
        Dim baseDir As String = ClassWorker.MyTilesSettings.PathToQGISProject
        If String.IsNullOrEmpty(baseDir) OrElse Not Directory.Exists(baseDir) Then
            Return baseDir
        End If

        SyncLock qgisWorkspaceInitLock
            If Not spatialIndexesChecked Then
                EnsureShapefileSpatialIndexes()
                spatialIndexesChecked = True
            End If
        End SyncLock

        Dim useFullEarthJunction As Boolean = ClassWorker.MyWorldSettings.generateFullEarth AndAlso
            Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToTempOSM) AndAlso
            Directory.Exists(Path.Combine(ClassWorker.MyTilesSettings.PathToTempOSM, "osm", "all"))

        If maxParallelQgisCount <= 1 AndAlso Not useFullEarthJunction Then
            Return baseDir
        End If

        Dim workersRoot As String = GetQgisWorkersRoot()
        Dim workerDir As String = Path.Combine(workersRoot, $"QGIS_worker_{slotId}")
        SyncLock qgisWorkspaceInitLock
            Directory.CreateDirectory(workerDir)

            Dim osmDataDir As String = Path.Combine(workerDir, "OsmData")
            If useFullEarthJunction Then
                Dim allOsmDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToTempOSM, "osm", "all")
                If Directory.Exists(osmDataDir) Then
                    Dim attrs = File.GetAttributes(osmDataDir)
                    If (attrs And FileAttributes.ReparsePoint) = 0 Then
                        Directory.Delete(osmDataDir, True)
                    End If
                End If
                If Not Directory.Exists(osmDataDir) Then
                    Dim psiOsm As New ProcessStartInfo("cmd.exe", $"/c mklink /J ""{osmDataDir}"" ""{allOsmDir}""") With {
                        .CreateNoWindow = True,
                        .WindowStyle = ProcessWindowStyle.Hidden,
                        .UseShellExecute = False
                    }
                    Using p As Process = Process.Start(psiOsm)
                        p.WaitForExit()
                    End Using
                End If
            Else
                If Directory.Exists(osmDataDir) Then
                    Dim attrs = File.GetAttributes(osmDataDir)
                    If (attrs And FileAttributes.ReparsePoint) <> 0 Then
                        Directory.Delete(osmDataDir)
                    End If
                End If
                Directory.CreateDirectory(osmDataDir)
            End If

            ' Junction read-only data directories (TifFiles, ShapeFiles, borders, etc.) to avoid duplicating GBs
            For Each subDir In Directory.GetDirectories(baseDir)
                Dim dirName As String = Path.GetFileName(subDir)
                If String.Equals(dirName, "OsmData", StringComparison.OrdinalIgnoreCase) Then
                    Continue For
                End If
                Dim targetDir As String = Path.Combine(workerDir, dirName)
                If Not Directory.Exists(targetDir) Then
                    Dim psi As New ProcessStartInfo("cmd.exe", $"/c mklink /J ""{targetDir}"" ""{subDir}""") With {
                        .CreateNoWindow = True,
                        .WindowStyle = ProcessWindowStyle.Hidden,
                        .UseShellExecute = False
                    }
                    Using p As Process = Process.Start(psi)
                        p.WaitForExit()
                    End Using
                End If
            Next

            ' Copy lightweight project files (.qgz, empty.osm, etc.)
            For Each srcFile In Directory.GetFiles(baseDir)
                Dim fileName As String = Path.GetFileName(srcFile)
                Dim dstFile As String = Path.Combine(workerDir, fileName)
                If Not File.Exists(dstFile) OrElse File.GetLastWriteTimeUtc(srcFile) > File.GetLastWriteTimeUtc(dstFile) Then
                    File.Copy(srcFile, dstFile, True)
                End If
            Next
        End SyncLock

        Return workerDir
    End Function

    Private Function GetQgisExecutableName() As String
        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToQGIS}\bin\qgis-bin.exe") Then
            Return "qgis-bin.exe"
        ElseIf My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToQGIS}\bin\qgis-ltr-bin.exe") Then
            Return "qgis-ltr-bin.exe"
        End If
        Return "qgis-bin.exe"
    End Function

    Private Function HasOfflineHqHeightmap() As Boolean
        If Not ClassWorker.MyWorldSettings.offlineHeightmap Then Return False
        If String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToQGISProjectHeightmapAddon) Then Return False
        Return File.Exists(Path.Combine(ClassWorker.MyTilesSettings.PathToQGISProjectHeightmapAddon, "TifFiles", "HQheightmap.tif"))
    End Function

    Private Function IsTileWithinOfflineHqBounds(tileName As String) As Boolean
        If String.IsNullOrEmpty(tileName) OrElse tileName.Length < 7 OrElse tileName.Contains("x") Then Return False
        Dim latiDir As String = tileName.Substring(0, 1)
        Dim latiNum As Integer = 0
        If Not Int32.TryParse(tileName.Substring(1, 2), latiNum) Then Return False
        Dim tilesPerMap As Integer = CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16)
        Dim borderS As Double
        Dim borderN As Double
        If latiDir = "N" Then
            borderS = latiNum - tilesPerMap + 1
            borderN = latiNum + 1
        Else
            borderS = (-1 * latiNum) - tilesPerMap + 1
            borderN = (-1 * latiNum) + 1
        End If
        Return (borderN <= 84.0 AndAlso borderS >= -84.0)
    End Function

    Private Function IsFullEarthOsmAllReady() As Boolean
        If String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToTempOSM) Then Return False
        Dim allDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToTempOSM, "osm", "all")
        If Not Directory.Exists(allDir) Then Return False
        Return File.Exists(Path.Combine(allDir, "river.osm")) AndAlso
               File.Exists(Path.Combine(allDir, "volcano.osm")) AndAlso
               File.Exists(Path.Combine(allDir, "water.shp"))
    End Function

    ' NOTE: Checks whether all QGIS export stages (basescript.txt + optional bathymetry/terrain/heightmap addons)
    ' already completed for a tile. Relies on '_zirconium.png' and '{Tile}.png' being the final outputs of
    ' basescript.txt, followed sequentially by '_bathymetry.png', '_terrain.png', and '{Tile}.png' in addon scripts.
    Private Function AreTileQgisImagesReady(tileName As String) As Boolean
        Try
            Dim tileDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "image_exports", tileName)
            If Not Directory.Exists(tileDir) Then Return False

            Dim zirconiumPng As String = Path.Combine(tileDir, $"{tileName}_zirconium.png")
            Dim terrainPng As String = Path.Combine(tileDir, $"{tileName}_terrain.png")
            Dim previewPng As String = Path.Combine(tileDir, $"{tileName}.png")

            If Not File.Exists(zirconiumPng) OrElse (New FileInfo(zirconiumPng)).Length = 0 Then Return False
            If Not File.Exists(terrainPng) OrElse (New FileInfo(terrainPng)).Length = 0 Then Return False
            If Not File.Exists(previewPng) OrElse (New FileInfo(previewPng)).Length = 0 Then Return False

            Dim bathyPng As String = Path.Combine(tileDir, $"{tileName}_bathymetry.png")
            If ClassWorker.MyWorldSettings.bathymetry Then
                If Not File.Exists(bathyPng) OrElse (New FileInfo(bathyPng)).Length = 0 Then Return False
            End If

            Dim zircTime As DateTime = File.GetLastWriteTimeUtc(zirconiumPng)
            Dim useHqTerrain As Boolean = (ClassWorker.MyWorldSettings.TerrainSource = "High Quality Offline Terrain (Addon)")
            If useHqTerrain Then
                If File.GetLastWriteTimeUtc(terrainPng) < zircTime Then Return False
            End If

            If ClassWorker.MyWorldSettings.offlineHeightmap Then
                Dim prevStageTime As DateTime = zircTime
                If useHqTerrain Then
                    prevStageTime = File.GetLastWriteTimeUtc(terrainPng)
                ElseIf ClassWorker.MyWorldSettings.bathymetry Then
                    prevStageTime = File.GetLastWriteTimeUtc(bathyPng)
                End If
                If File.GetLastWriteTimeUtc(previewPng) < prevStageTime Then Return False
            End If

            Return True
        Catch
            Return False
        End Try
    End Function

    ' NOTE: Checks whether QGIS + GDAL (4-gdal.bat) + ImageMagick (5-magick.bat) all completed for a tile.
    ' Relies on '{Tile}_terrain_reduced_colors.png' being the LAST output of 5-magick.bat, plus
    ' 'heightmap\{Tile}_slope.png' when TilesPerMap = 1 with offline HQheightmap.tif.
    Private Function AreTileProcessedImagesReady(tileName As String) As Boolean
        Try
            Dim tileDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "image_exports", tileName)
            Dim reducedPng As String = Path.Combine(tileDir, $"{tileName}_terrain_reduced_colors.png")
            Dim heightPng As String = Path.Combine(tileDir, "heightmap", $"{tileName}.png")
            If Not File.Exists(reducedPng) OrElse (New FileInfo(reducedPng)).Length = 0 Then Return False
            If Not File.Exists(heightPng) OrElse (New FileInfo(heightPng)).Length = 0 Then Return False

            If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 AndAlso HasOfflineHqHeightmap() AndAlso IsTileWithinOfflineHqBounds(tileName) Then
                Dim slopePng As String = Path.Combine(tileDir, "heightmap", $"{tileName}_slope.png")
                If Not File.Exists(slopePng) OrElse (New FileInfo(slopePng)).Length = 0 Then Return False
            End If

            Return True
        Catch
            Return False
        End Try
    End Function

    Private Function GetQgisPythonBatPath() As String
        If String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToQGIS) Then Return ""
        Dim ltrBat As String = Path.Combine(ClassWorker.MyTilesSettings.PathToQGIS, "bin", "python-qgis-ltr.bat")
        If File.Exists(ltrBat) Then Return ltrBat
        Dim stdBat As String = Path.Combine(ClassWorker.MyTilesSettings.PathToQGIS, "bin", "python-qgis.bat")
        If File.Exists(stdBat) Then Return stdBat
        Return ""
    End Function

    ' Writes a small scipy.ndimage-based O(W*H) Euclidean Voronoi + Gaussian heightmap script
    ' that replaces ImageMagick's brute-force O(W*H*N) `-sparse-color Voronoi` (~700x faster on large tiles,
    ' 0 temp files / 0 vf.txt disk writes). Falls back to ImageMagick automatically if scipy/PIL is unavailable.
    Private Function EnsureFastHeightmapVoronoiScript() As String
        Dim pyDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "python")
        Dim pyPath As String = Path.Combine(pyDir, "fast_heightmap_voronoi.py")
        SyncLock fastVoronoiScriptLock
            Directory.CreateDirectory(pyDir)
            If Not File.Exists(pyPath) Then
                Dim script As String =
                    "import os, sys" & vbLf &
                    "import numpy as np" & vbLf &
                    "from PIL import Image" & vbLf &
                    "from scipy import ndimage" & vbLf &
                    vbLf &
                    "def main():" & vbLf &
                    "    if len(sys.argv) < 5:" & vbLf &
                    "        sys.exit(2)" & vbLf &
                    "    exp_png, water_png, river_png, out_png = sys.argv[1:5]" & vbLf &
                    "    im_hm = Image.open(exp_png)" & vbLf &
                    "    hm = np.array(im_hm, dtype=np.uint16)" & vbLf &
                    "    if hm.ndim == 3:" & vbLf &
                    "        hm = hm[:, :, 0]" & vbLf &
                    "    h, w = hm.shape" & vbLf &
                    vbLf &
                    "    # 1) Fill nodata (0) pixels via exact Euclidean nearest valid pixel" & vbLf &
                    "    invalid = (hm == 0)" & vbLf &
                    "    if invalid.any() and not invalid.all():" & vbLf &
                    "        idx = ndimage.distance_transform_edt(invalid, return_distances=False, return_indices=True)" & vbLf &
                    "        hm_filled = hm[idx[0], idx[1]]" & vbLf &
                    "    else:" & vbLf &
                    "        hm_filled = hm" & vbLf &
                    vbLf &
                    "    # 2) Build combined water + river mask (matches IM '-negate -threshold 1%')" & vbLf &
                    "    water_mask = np.zeros((h, w), dtype=bool)" & vbLf &
                    "    for mpath in (water_png, river_png):" & vbLf &
                    "        if os.path.isfile(mpath):" & vbLf &
                    "            im_m = Image.open(mpath).convert('L')" & vbLf &
                    "            if im_m.size != (w, h):" & vbLf &
                    "                im_m = im_m.resize((w, h), Image.NEAREST)" & vbLf &
                    "            water_mask |= (np.array(im_m) < 253)" & vbLf &
                    vbLf &
                    "    # 3) Exact O(W*H) Euclidean Voronoi fill over water/river holes + -level 0.002%,100.002% shift" & vbLf &
                    "    hole_mask = water_mask | (hm_filled == 65535)" & vbLf &
                    "    if hole_mask.any() and not hole_mask.all():" & vbLf &
                    "        idx2 = ndimage.distance_transform_edt(hole_mask, return_distances=False, return_indices=True)" & vbLf &
                    "        vor = hm_filled[idx2[0], idx2[1]]" & vbLf &
                    "        vor = np.where(vor > 1, vor - 1, 0).astype(np.uint16)" & vbLf &
                    "        hm_out = np.where(hole_mask, vor, hm_filled)" & vbLf &
                    "    else:" & vbLf &
                    "        hm_out = hm_filled" & vbLf &
                    vbLf &
                    "    # 4) Gaussian smooth (sigma=2.0, matches IM '-morphology Convolve Gaussian:0x2')" & vbLf &
                    "    hm_smooth = np.clip(np.rint(ndimage.gaussian_filter(hm_out.astype(np.float32), sigma=2.0, mode='nearest')), 0, 65535).astype(np.uint16)" & vbLf &
                    "    Image.fromarray(hm_smooth).save(out_png)" & vbLf &
                    vbLf &
                    "if __name__ == '__main__':" & vbLf &
                    "    main()" & vbLf
                File.WriteAllText(pyPath, script, System.Text.Encoding.ASCII)
            End If
        End SyncLock
        Return pyPath
    End Function

    ' NOTE: WorldPainter (wpscript.exe) writes 'wpscript\exports\{folderName}\level.dat' BEFORE it finishes
    ' writing the Anvil region file(s) 'wpscript\exports\{folderName}\region\r.X.Z.mca'. If generation is
    ' stopped or crashes mid-export, 'level.dat' can exist while 'region\*.mca' is missing or empty.
    ' Always use this helper (never check level.dat alone!) for Resume and post-export validation.
    Private Function IsTileWorldPainterExportReady(folderName As String) As Boolean
        Try
            Dim exportDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "wpscript", "exports", folderName)
            Dim levelDat As String = Path.Combine(exportDir, "level.dat")
            If Not File.Exists(levelDat) OrElse (New FileInfo(levelDat)).Length = 0 Then Return False

            Dim regionDir As String = Path.Combine(exportDir, "region")
            If Not Directory.Exists(regionDir) Then Return False

            Dim mcaFiles As String() = Directory.GetFiles(regionDir, "*.mca")
            Dim blocksPerTile As Integer = 512
            Int32.TryParse(ClassWorker.MyWorldSettings.BlocksPerTile, blocksPerTile)
            Dim regionsPerSide As Integer = Math.Max(1, blocksPerTile \ 512)
            Dim expectedMinMca As Integer = regionsPerSide * regionsPerSide
            If mcaFiles.Length < expectedMinMca Then Return False

            ' An Anvil .mca header alone is 8192 bytes (4 KB locations + 4 KB timestamps); any valid exported region is > 8192 bytes.
            For Each mcaPath In mcaFiles
                If (New FileInfo(mcaPath)).Length <= 8192 Then Return False
            Next

            Return True
        Catch
            Return False
        End Try
    End Function

    Private Sub CleanIncompleteWorldPainterExport(folderName As String)
        Try
            Dim exportDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "wpscript", "exports", folderName)
            If Directory.Exists(exportDir) AndAlso Not IsTileWorldPainterExportReady(folderName) Then
                Directory.Delete(exportDir, True)
            End If
        Catch ex As Exception
            WriteLog($"Could not clean incomplete WorldPainter export '{folderName}': {ex.Message}")
        End Try
    End Sub

    Private Function AreTileGdalHeightmapsReady(tileName As String) As Boolean
        Try
            Dim hmDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "image_exports", tileName, "heightmap")
            Dim expPng As String = Path.Combine(hmDir, $"{tileName}_exported.png")
            If Not File.Exists(expPng) OrElse (New FileInfo(expPng)).Length = 0 Then Return False
            If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 AndAlso HasOfflineHqHeightmap() AndAlso IsTileWithinOfflineHqBounds(tileName) Then
                Dim slpPng As String = Path.Combine(hmDir, $"{tileName}_slope.png")
                If Not File.Exists(slpPng) OrElse (New FileInfo(slpPng)).Length = 0 Then Return False
            End If
            Return True
        Catch
            Return False
        End Try
    End Function

    ' Reads HQheightmap.tif once per latitude band into RAM (/vsimem/) and slices all tiles in that band
    ' without writing temporary .tif files to SSD or HDD.
    Private Sub RunOfflineHqGdalBatchExport()
        gdalBatchCompletedTiles.Clear()
        If Not keepRunning Then Return
        If Not HasOfflineHqHeightmap() Then Return
        If ClassWorker.MyTilesSettings.reUseImageFiles Then Return

        Dim pyBat As String = GetQgisPythonBatPath()
        If String.IsNullOrEmpty(pyBat) Then Return

        Dim tilesPerMap As Integer = CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16)
        Dim blocksPerTile As Integer = CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int16)
        Dim scriptsDir As String = ClassWorker.MyTilesSettings.PathToScriptsFolder
        Dim hqTifPath As String = Path.Combine(ClassWorker.MyTilesSettings.PathToQGISProjectHeightmapAddon, "TifFiles", "HQheightmap.tif")

        Dim targetTiles As New List(Of Tuple(Of Generation, Double, Double, Double, Double))()
        For Each t In MyGeneration
            If t.TileName = "Convert pbf" OrElse t.TileName = "Combining" OrElse t.TileName = "Cleanup" OrElse t.TileName.Contains("x") Then
                Continue For
            End If
            If Not IsTileWithinOfflineHqBounds(t.TileName) Then Continue For

            If IsResuming AndAlso (AreTileProcessedImagesReady(t.TileName) OrElse AreTileGdalHeightmapsReady(t.TileName)) Then
                gdalBatchCompletedTiles(t.TileName) = True
                Continue For
            End If

            Dim latiDir = t.TileName.Substring(0, 1)
            Dim latiNum As Integer = 0
            Int32.TryParse(t.TileName.Substring(1, 2), latiNum)
            Dim longDir = t.TileName.Substring(3, 1)
            Dim longNum As Integer = 0
            Int32.TryParse(t.TileName.Substring(4, 3), longNum)

            Dim bS As Double = If(latiDir = "N", latiNum - tilesPerMap + 1, (-1 * latiNum) - tilesPerMap + 1)
            Dim bN As Double = If(latiDir = "N", latiNum + 1, (-1 * latiNum) + 1)
            Dim bW As Double = If(longDir = "E", longNum, -1 * longNum)
            Dim bE As Double = bW + tilesPerMap
            targetTiles.Add(Tuple.Create(t, bW, bN, bE, bS))
        Next

        If targetTiles.Count < 2 Then Return

        Try
            Dim batchDir As String = Path.Combine(scriptsDir, "batchfiles", "hq_gdal_batch")
            Directory.CreateDirectory(batchDir)
            Directory.CreateDirectory(Path.Combine(scriptsDir, "python"))
            Directory.CreateDirectory(Path.Combine(scriptsDir, "logs"))

            Dim inv = CultureInfo.InvariantCulture
            Dim manifestPath As String = Path.Combine(scriptsDir, "python", "hq_gdal_manifest.txt")
            Using mw As New StreamWriter(manifestPath, False, New System.Text.UTF8Encoding(False))
                For Each item In targetTiles
                    Dim tn As String = item.Item1.TileName
                    Directory.CreateDirectory(Path.Combine(scriptsDir, "image_exports", tn, "heightmap"))
                    mw.WriteLine($"{tn}|{item.Item2.ToString(inv)}|{item.Item3.ToString(inv)}|{item.Item4.ToString(inv)}|{item.Item5.ToString(inv)}")
                    item.Item1.Comment = "Processing heightmap (RAM band batch)"
                    LatestMessage = tn & ": " & item.Item1.Comment
                Next
            End Using

            Dim pyPath As String = Path.Combine(scriptsDir, "python", "hq_gdal_batch.py")
            Dim pyCode As String =
                "import os, sys" & Environment.NewLine &
                "from collections import defaultdict" & Environment.NewLine &
                "from osgeo import gdal" & Environment.NewLine &
                Environment.NewLine &
                "gdal.UseExceptions()" & Environment.NewLine &
                "gdal.SetConfigOption('GDAL_PAM_ENABLED', 'NO')" & Environment.NewLine &
                "gdal.SetConfigOption('GDAL_NUM_THREADS', '1')" & Environment.NewLine &
                Environment.NewLine &
                "hq_path = sys.argv[1]" & Environment.NewLine &
                "manifest_path = sys.argv[2]" & Environment.NewLine &
                "exports_dir = sys.argv[3]" & Environment.NewLine &
                "blocks = int(sys.argv[4])" & Environment.NewLine &
                "make_slope = (int(sys.argv[5]) == 1)" & Environment.NewLine &
                Environment.NewLine &
                "bands = defaultdict(list)" & Environment.NewLine &
                "with open(manifest_path, 'r', encoding='utf-8-sig') as f:" & Environment.NewLine &
                "    for line in f:" & Environment.NewLine &
                "        line = line.strip()" & Environment.NewLine &
                "        if not line: continue" & Environment.NewLine &
                "        tn, w, n, e, s = line.split('|')" & Environment.NewLine &
                "        bands[(float(n), float(s))].append((tn, float(w), float(n), float(e), float(s)))" & Environment.NewLine &
                Environment.NewLine &
                "ds = gdal.Open(hq_path, gdal.GA_ReadOnly)" & Environment.NewLine &
                "gt = ds.GetGeoTransform()" & Environment.NewLine &
                "srs_wkt = ds.GetProjection()" & Environment.NewLine &
                "mem_drv = gdal.GetDriverByName('MEM')" & Environment.NewLine &
                "raster_band = ds.GetRasterBand(1)" & Environment.NewLine &
                Environment.NewLine &
                "def geo_to_px(lon, lat):" & Environment.NewLine &
                "    return int(round((lon - gt[0]) / gt[1])), int(round((lat - gt[3]) / gt[5]))" & Environment.NewLine &
                Environment.NewLine &
                "for (b_n, b_s), row_tiles in sorted(bands.items(), key=lambda kv: -kv[0][0]):" & Environment.NewLine &
                "    row_tiles.sort(key=lambda t: t[1])" & Environment.NewLine &
                "    chunks = []" & Environment.NewLine &
                "    cur = []" & Environment.NewLine &
                "    for t in row_tiles:" & Environment.NewLine &
                "        if cur and (t[3] - cur[0][1]) > 60.0:" & Environment.NewLine &
                "            chunks.append(cur)" & Environment.NewLine &
                "            cur = [t]" & Environment.NewLine &
                "        else:" & Environment.NewLine &
                "            cur.append(t)" & Environment.NewLine &
                "    if cur: chunks.append(cur)" & Environment.NewLine &
                Environment.NewLine &
                "    for chunk in chunks:" & Environment.NewLine &
                "        min_w = min(t[1] for t in chunk)" & Environment.NewLine &
                "        max_e = max(t[3] for t in chunk)" & Environment.NewLine &
                "        x0, y0 = geo_to_px(min_w, b_n)" & Environment.NewLine &
                "        x1, y1 = geo_to_px(max_e, b_s)" & Environment.NewLine &
                "        x0 = max(0, x0); y0 = max(0, y0)" & Environment.NewLine &
                "        x1 = min(ds.RasterXSize, x1); y1 = min(ds.RasterYSize, y1)" & Environment.NewLine &
                "        bw, bh = x1 - x0, y1 - y0" & Environment.NewLine &
                "        if bw <= 0 or bh <= 0: continue" & Environment.NewLine &
                "        band_arr = raster_band.ReadAsArray(x0, y0, bw, bh)" & Environment.NewLine &
                "        for tn, tw, tn_lat, te, ts_lat in chunk:" & Environment.NewLine &
                "            tx0, ty0 = geo_to_px(tw, tn_lat)" & Environment.NewLine &
                "            tx1, ty1 = geo_to_px(te, ts_lat)" & Environment.NewLine &
                "            sx0 = max(0, tx0 - x0); sx1 = min(bw, tx1 - x0)" & Environment.NewLine &
                "            sy0 = max(0, ty0 - y0); sy1 = min(bh, ty1 - y0)" & Environment.NewLine &
                "            if sx1 <= sx0 or sy1 <= sy0: continue" & Environment.NewLine &
                "            sub = band_arr[sy0:sy1, sx0:sx1]" & Environment.NewLine &
                "            sh, sw = sub.shape" & Environment.NewLine &
                "            tile_mem = mem_drv.Create('', sw, sh, 1, gdal.GDT_Int16)" & Environment.NewLine &
                "            tile_mem.SetProjection(srs_wkt)" & Environment.NewLine &
                "            tile_mem.SetGeoTransform((gt[0] + (x0 + sx0) * gt[1], gt[1], 0.0, gt[3] + (y0 + sy0) * gt[5], 0.0, gt[5]))" & Environment.NewLine &
                "            tile_mem.GetRasterBand(1).WriteArray(sub)" & Environment.NewLine &
                "            hm_dir = os.path.join(exports_dir, tn, 'heightmap')" & Environment.NewLine &
                "            os.makedirs(hm_dir, exist_ok=True)" & Environment.NewLine &
                "            out_exp = os.path.join(hm_dir, tn + '_exported.png')" & Environment.NewLine &
                "            gdal.Translate(out_exp, tile_mem, format='PNG', outputType=gdal.GDT_UInt16, width=blocks, height=blocks, scaleParams=[[-1152, 8848, 0, 65535]], noData='none')" & Environment.NewLine &
                "            if make_slope:" & Environment.NewLine &
                "                vsi_slope = '/vsimem/' + tn + '_slope.tif'" & Environment.NewLine &
                "                out_slp = os.path.join(hm_dir, tn + '_slope.png')" & Environment.NewLine &
                "                gdal.DEMProcessing(vsi_slope, tile_mem, 'slope', scale=111120, computeEdges=True)" & Environment.NewLine &
                "                gdal.Translate(out_slp, vsi_slope, format='PNG', outputType=gdal.GDT_UInt16, width=blocks, height=blocks, scaleParams=[[0, 90, 0, 65535]], noData='none')" & Environment.NewLine &
                "                gdal.Unlink(vsi_slope)" & Environment.NewLine &
                "            tile_mem = None" & Environment.NewLine &
                "        band_arr = None" & Environment.NewLine &
                "ds = None" & Environment.NewLine
            File.WriteAllText(pyPath, pyCode, System.Text.Encoding.ASCII)

            Dim batPath As String = Path.Combine(batchDir, "4-gdal-batch.bat")
            Using bw As New StreamWriter(batPath, False, System.Text.Encoding.ASCII)
                bw.WriteLine("set GDAL_NUM_THREADS=1")
                bw.WriteLine("set GDAL_PAM_ENABLED=NO")
                bw.WriteLine("set GDAL_DISABLE_READDIR_ON_OPEN=EMPTY_DIR")
                bw.WriteLine($"call ""{pyBat}"" ""{pyPath}"" ""{hqTifPath}"" ""{manifestPath}"" ""{Path.Combine(scriptsDir, "image_exports")}"" {blocksPerTile} {tilesPerMap}")
            End Using

            Dim logBatPath As String = Path.Combine(batchDir, "4-log-gdal-batch.bat")
            Using lbw As New StreamWriter(logBatPath, False, System.Text.Encoding.ASCII)
                lbw.WriteLine($"CALL ""{batPath}"" >> ""{Path.Combine(scriptsDir, "logs", "log-general.txt")}"" 2>&1")
            End Using

            WriteLog($"Offline HQheightmap RAM Band Batch: extracting {targetTiles.Count} tiles by latitude band (0 SSD writes).")

            Dim proc As New Process()
            Dim psi As New ProcessStartInfo(logBatPath) With {
                .WindowStyle = ProcessWindowStyle.Minimized
            }
            If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                psi.CreateNoWindow = True
                psi.WindowStyle = ProcessWindowStyle.Hidden
                psi.UseShellExecute = False
            End If
            proc.StartInfo = psi
            processList.Add(proc)
            proc.Start()
            proc.WaitForExit()
            processList.Remove(proc)
            proc.Close()

            For Each item In targetTiles
                Dim t = item.Item1
                If AreTileGdalHeightmapsReady(t.TileName) Then
                    gdalBatchCompletedTiles(t.TileName) = True
                    If t.GenerationProgress < 60 Then t.GenerationProgress = 60
                    t.Comment = "Heightmap ready (RAM band batch)"
                    WriteLog("Heightmap ready (RAM band batch)", t.TileName)
                    LatestMessage = t.TileName & ": " & t.Comment
                End If
            Next
        Catch ex As Exception
            WriteLog($"RunOfflineHqGdalBatchExport error (falling back to per-tile GDAL): {ex.Message}")
        End Try
    End Sub

    Private Sub RunImageMagickBatchPass()
        magickBatchCompletedTiles.Clear()
        If Not keepRunning Then Return
        If ClassWorker.MyTilesSettings.reUseImageFiles Then Return

        Dim readyTiles As New List(Of Generation)()
        For Each t In MyGeneration
            If t.TileName = "Convert pbf" OrElse t.TileName = "Combining" OrElse t.TileName = "Cleanup" OrElse t.TileName.Contains("x") Then
                Continue For
            End If
            If IsResuming AndAlso AreTileProcessedImagesReady(t.TileName) Then
                magickBatchCompletedTiles(t.TileName) = True
                Continue For
            End If
            Dim qgisReady As Boolean = qgisBatchCompletedTiles.ContainsKey(t.TileName) OrElse (IsResuming AndAlso AreTileQgisImagesReady(t.TileName))
            Dim gdalReady As Boolean = gdalBatchCompletedTiles.ContainsKey(t.TileName) OrElse (IsResuming AndAlso AreTileGdalHeightmapsReady(t.TileName))
            If qgisReady AndAlso gdalReady Then
                readyTiles.Add(t)
            End If
        Next
        If readyTiles.Count < 2 Then Return

        WriteLog($"ImageMagick Batch Pass: processing {readyTiles.Count} ready tiles in parallel.")
        Parallel.ForEach(readyTiles, myOptions,
            Sub(Tile)
                If Not keepRunning Then Return
                Dim keepRunningLocal As Boolean = True
                Dim p As New Process()
                Dim psi As New ProcessStartInfo() With {
                    .WindowStyle = ProcessWindowStyle.Minimized
                }
                If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                    psi.CreateNoWindow = True
                    psi.WindowStyle = ProcessWindowStyle.Hidden
                    psi.UseShellExecute = False
                End If
                WaitIfPaused(Tile)
                If keepRunning AndAlso keepRunningLocal Then
                    ImageMagickBatchExport(Tile.TileName)
                    ImageMagickGeneration(Tile, keepRunningLocal, p, psi)
                    If keepRunning AndAlso keepRunningLocal AndAlso AreTileProcessedImagesReady(Tile.TileName) Then
                        magickBatchCompletedTiles(Tile.TileName) = True
                    End If
                End If
            End Sub)
    End Sub

    Private Function EnqueueWorldPainterJob(queueDir As String, ByRef jobSeq As Integer, t As Generation) As Boolean
        Try
            Dim scriptsDir As String = ClassWorker.MyTilesSettings.PathToScriptsFolder
            Dim tn As String = t.TileName
            Dim latiDir = tn.Substring(0, 1)
            Dim latiNum As Integer = 0
            Int32.TryParse(tn.Substring(1, 2), latiNum)
            Dim longDir = tn.Substring(3, 1)
            Dim longNum As Integer = 0
            Int32.TryParse(tn.Substring(4, 3), longNum)
            Dim exportName As String = If(tn = ClassWorker.MySelection.SpawnTile, ClassWorker.MyWorldSettings.WorldName, tn)

            If tn = ClassWorker.MySelection.SpawnTile Then
                Try
                    Dim src1 = Path.Combine(scriptsDir, "image_exports", tn, $"{tn}.png")
                    Dim dst1 = Path.Combine(scriptsDir, "image_exports", tn, $"{exportName}.png")
                    If File.Exists(src1) Then File.Copy(src1, dst1, True)
                    Dim src2 = Path.Combine(scriptsDir, "image_exports", tn, "heightmap", $"{tn}.png")
                    Dim dst2 = Path.Combine(scriptsDir, "image_exports", tn, "heightmap", $"{exportName}.png")
                    If File.Exists(src2) Then File.Copy(src2, dst2, True)
                Catch ex As Exception
                    WriteLog($"SpawnTile copy error in WP queue: {ex.Message}", tn)
                End Try
            End If

            Dim seq As Integer = Interlocked.Increment(jobSeq)
            Dim tmpPath As String = Path.Combine(queueDir, $"{seq:D5}_{tn}.tmp")
            Dim jobPath As String = Path.Combine(queueDir, $"{seq:D5}_{tn}.job")
            File.WriteAllText(tmpPath, $"{latiDir}|{latiNum}|{longDir}|{longNum}|{exportName}|{tn}" & Environment.NewLine, System.Text.Encoding.ASCII)
            File.Move(tmpPath, jobPath)
            t.Comment = "Queued for WorldPainter (dynamic batch)"
            LatestMessage = tn & ": " & t.Comment
            Return True
        Catch ex As Exception
            WriteLog($"EnqueueWorldPainterJob error for {t.TileName}: {ex.Message}", t.TileName)
            Return False
        End Try
    End Function

    Private Sub LaunchWorldPainterQueueWorkers(queueDir As String, workerCount As Integer, sampleTileName As String)
        Dim scriptsDir As String = ClassWorker.MyTilesSettings.PathToScriptsFolder
        Dim mapVersionShort As String = "1-19"
        Select Case ClassWorker.MyWorldSettings.MapVersion
            Case "1.12" : mapVersionShort = "1-12"
            Case "1.16" : mapVersionShort = "1-16"
            Case "1.17" : mapVersionShort = "1-17"
            Case "1.18" : mapVersionShort = "1-18"
            Case "1.19" : mapVersionShort = "1-19"
            Case "1.20" : mapVersionShort = "1-20"
        End Select
        Dim newBiomeSource As String = If(ClassWorker.MyWorldSettings.biomeSource = "Terrestrial Ecoregions (WWF)", "ecoregions", "koeppen")
        Dim bathyMult As String = If(String.IsNullOrWhiteSpace(ClassWorker.MyWorldSettings.bathymetryScaleMultiplier), "1.0", ClassWorker.MyWorldSettings.bathymetryScaleMultiplier.Trim().Replace(",", "."))

        Directory.CreateDirectory(Path.Combine(scriptsDir, "wpscript", "backups"))
        Directory.CreateDirectory(Path.Combine(scriptsDir, "wpscript", "exports"))
        Directory.CreateDirectory(Path.Combine(scriptsDir, "wpscript", "worldpainter_files"))

        WriteLog($"WorldPainter Dynamic Queue Mode: launching {workerCount} persistent work-stealing JVM worker(s).")

        Dim wpOpts As New ParallelOptions() With {
            .MaxDegreeOfParallelism = Math.Max(1, workerCount),
            .CancellationToken = cts.Token
        }

        Dim tileLookup As New Dictionary(Of String, Generation)(StringComparer.OrdinalIgnoreCase)
        For Each genItem In MyGeneration
            If Not String.IsNullOrEmpty(genItem.TileName) AndAlso Not tileLookup.ContainsKey(genItem.TileName) Then
                tileLookup(genItem.TileName) = genItem
            End If
        Next

        Parallel.For(0, workerCount, wpOpts,
            Sub(workerIdx)
                If Not keepRunning Then Return
                Dim workerNum As Integer = workerIdx + 1
                Dim batchTag As String = $"wp_batch_{workerIdx}"
                Dim batchDir As String = Path.Combine(scriptsDir, "batchfiles", batchTag)
                Directory.CreateDirectory(batchDir)

                Dim batPath As String = Path.Combine(batchDir, "6-wpscript-batch.bat")
                Using bw As New StreamWriter(batPath, False, System.Text.Encoding.ASCII)
                    WriteTilesVariablesToBatch(bw, sampleTileName)
                    bw.WriteLine($"""{ClassWorker.MyTilesSettings.PathToWorldPainterFolder}"" ""%PathToScriptsFolder%\wpscript.js"" ""{scriptsDir.Replace("\", "/")}/"" N 0 E 0 {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.TilesPerMap} {ClassWorker.MyWorldSettings.VerticalScale} {ClassWorker.MyWorldSettings.bordersBoolean} {ClassWorker.MyWorldSettings.stateBorders} {ClassWorker.MyWorldSettings.highways} {ClassWorker.MyWorldSettings.streets} {ClassWorker.MyWorldSettings.small_streets} {ClassWorker.MyWorldSettings.buildings} {ClassWorker.MyWorldSettings.ores} {ClassWorker.MyWorldSettings.netherite} {ClassWorker.MyWorldSettings.farms} {ClassWorker.MyWorldSettings.meadows} {ClassWorker.MyWorldSettings.quarrys} {ClassWorker.MyWorldSettings.aerodrome} {ClassWorker.MyWorldSettings.mobSpawner} {ClassWorker.MyWorldSettings.animalSpawner} {ClassWorker.MyWorldSettings.riversBoolean} {ClassWorker.MyWorldSettings.streams} {ClassWorker.MyWorldSettings.volcanos} {ClassWorker.MyWorldSettings.shrubs} {ClassWorker.MyWorldSettings.crops} {mapVersionShort} {ClassWorker.MyWorldSettings.mapOffset} ""{ClassWorker.MyWorldSettings.lowerBuildLimit}"" ""{ClassWorker.MyWorldSettings.upperBuildLimit}"" {ClassWorker.MyWorldSettings.vanillaPopulation} placeholder {newBiomeSource} {ClassWorker.MyWorldSettings.oreModifier} {ClassWorker.MyWorldSettings.mod_BOP} {ClassWorker.MyWorldSettings.mod_BYG} {ClassWorker.MyWorldSettings.mod_Terralith} {ClassWorker.MyWorldSettings.mod_WilliamWythers} {ClassWorker.MyWorldSettings.mod_Create} {ClassWorker.MyTilesSettings.keepWorldPainterFiles} ""{queueDir.Replace("\", "/")}"" {bathyMult} {ClassWorker.MyTilesSettings.subTileSplitting}")
                End Using

                Dim logFilePath As String = Path.Combine(scriptsDir, "logs", $"log-{batchTag}.txt")
                Dim logStartPos As Long = 0
                Try
                    If File.Exists(logFilePath) Then logStartPos = New FileInfo(logFilePath).Length
                Catch
                End Try

                Dim logBatPath As String = Path.Combine(batchDir, "6-log-wpscript-batch.bat")
                Using lbw As New StreamWriter(logBatPath, False, System.Text.Encoding.ASCII)
                    lbw.WriteLine($"set PathToScriptsFolder={scriptsDir}")
                    lbw.WriteLine($"CALL ""{batPath}"" >> ""{logFilePath}"" 2>&1")
                End Using

                Dim proc As New Process()
                Dim psi As New ProcessStartInfo(logBatPath) With {
                    .WindowStyle = ProcessWindowStyle.Minimized
                }
                If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                    psi.CreateNoWindow = True
                    psi.WindowStyle = ProcessWindowStyle.Hidden
                    psi.UseShellExecute = False
                End If
                proc.StartInfo = psi
                SyncLock stateSaveLock
                    processList.Add(proc)
                End SyncLock
                proc.Start()

                Dim pollLog As Action = Sub()
                                            Try
                                                If Not File.Exists(logFilePath) Then Return
                                                Using fs As New FileStream(logFilePath, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)
                                                    If fs.Length <= logStartPos Then Return
                                                    fs.Seek(logStartPos, SeekOrigin.Begin)
                                                    Using sr As New StreamReader(fs)
                                                        Dim ln As String = sr.ReadLine()
                                                        While ln IsNot Nothing
                                                            Dim tLine As String = ln.Trim()
                                                            If tLine.StartsWith("BATCH_TILE_START:") Then
                                                                Dim tid As String = tLine.Substring("BATCH_TILE_START:".Length).Trim()
                                                                Dim gt As Generation = Nothing
                                                                If tileLookup.TryGetValue(tid, gt) Then
                                                                    gt.Comment = $"WorldPainter (Worker {workerNum})"
                                                                    LatestMessage = $"{tid}: {gt.Comment}"
                                                                End If
                                                            ElseIf tLine.StartsWith("BATCH_SUBTILE:") Then
                                                                Dim rest As String = tLine.Substring("BATCH_SUBTILE:".Length).Trim()
                                                                Dim sepIdx As Integer = rest.IndexOf(":"c)
                                                                If sepIdx > 0 Then
                                                                    Dim tid As String = rest.Substring(0, sepIdx).Trim()
                                                                    Dim subProg As String = rest.Substring(sepIdx + 1).Trim()
                                                                    Dim gt As Generation = Nothing
                                                                    If tileLookup.TryGetValue(tid, gt) Then
                                                                        gt.Comment = $"WorldPainter (Worker {workerNum} - sub-tile {subProg})"
                                                                        LatestMessage = $"{tid}: {gt.Comment}"
                                                                    End If
                                                                End If
                                                            ElseIf tLine.StartsWith("BATCH_TILE_DONE:") Then
                                                                Dim tid As String = tLine.Substring("BATCH_TILE_DONE:".Length).Trim()
                                                                Dim gt As Generation = Nothing
                                                                If tileLookup.TryGetValue(tid, gt) Then
                                                                    gt.Comment = $"WorldPainter finished (Worker {workerNum})"
                                                                    LatestMessage = $"{tid}: {gt.Comment}"
                                                                End If
                                                            ElseIf tLine.StartsWith("BATCH_TILE_ERR:") Then
                                                                Dim rest As String = tLine.Substring("BATCH_TILE_ERR:".Length).Trim()
                                                                Dim sepIdx As Integer = rest.IndexOf(":"c)
                                                                Dim tid As String = If(sepIdx > 0, rest.Substring(0, sepIdx).Trim(), rest)
                                                                Dim gt As Generation = Nothing
                                                                If tileLookup.TryGetValue(tid, gt) Then
                                                                    gt.Comment = $"WorldPainter error (Worker {workerNum})"
                                                                    LatestMessage = $"{tid}: {gt.Comment}"
                                                                End If
                                                            End If
                                                            ln = sr.ReadLine()
                                                        End While
                                                        logStartPos = fs.Position
                                                    End Using
                                                End Using
                                            Catch
                                            End Try
                                        End Sub

                While Not proc.WaitForExit(1000)
                    pollLog()
                    If Not keepRunning Then
                        Try
                            File.WriteAllText(Path.Combine(queueDir, "_STOP.flag"), "1", System.Text.Encoding.ASCII)
                        Catch
                        End Try
                        Try
                            Using tk As Process = Process.Start(New ProcessStartInfo("taskkill", $"/PID {proc.Id} /T /F") With {.CreateNoWindow = True, .UseShellExecute = False})
                                If tk IsNot Nothing Then tk.WaitForExit(3000)
                            End Using
                        Catch
                        End Try
                        Exit While
                    End If
                End While
                pollLog()

                SyncLock stateSaveLock
                    processList.Remove(proc)
                End SyncLock
                proc.Close()
            End Sub)
    End Sub

    ' Streaming Producer-Consumer pipeline:
    ' ImageMagick/Python workers enqueue each completed tile into batchfiles\wp_queue\ immediately.
    ' Persistent WorldPainter JVMs start as soon as the first ready tiles land (so 1 slow image tile never blocks ready tiles)
    ' and use atomic work-stealing across JVMs so fast ocean tiles never leave a JVM idle waiting on heavy land tiles.
    Private Sub RunStreamingImageMagickAndWorldPainterPipeline()
        magickBatchCompletedTiles.Clear()
        wpBatchCompletedTiles.Clear()
        If Not keepRunning Then Return

        Dim scriptsDir As String = ClassWorker.MyTilesSettings.PathToScriptsFolder
        Dim queueDir As String = Path.Combine(scriptsDir, "batchfiles", "wp_queue")
        Try
            If Directory.Exists(queueDir) Then Directory.Delete(queueDir, True)
            Directory.CreateDirectory(queueDir)
        Catch ex As Exception
            WriteLog($"Could not prepare wp_queue directory (falling back to sequential batches): {ex.Message}")
            RunImageMagickBatchPass()
            RunWorldPainterBatchExport()
            Return
        End Try

        Dim allowDiskImages As Boolean = ClassWorker.MyTilesSettings.reUseImageFiles OrElse IsResuming
        Dim preReadyForWp As New List(Of Generation)()
        Dim magickTiles As New List(Of Generation)()

        For Each t In MyGeneration
            If t.TileName = "Convert pbf" OrElse t.TileName = "Combining" OrElse t.TileName = "Cleanup" OrElse t.TileName.Contains("x") Then
                Continue For
            End If

            Dim folderName As String = If(ClassWorker.MySelection.SpawnTile = t.TileName, ClassWorker.MyWorldSettings.WorldName, t.TileName)
            If IsResuming Then
                If IsTileWorldPainterExportReady(folderName) Then
                    magickBatchCompletedTiles(t.TileName) = True
                    wpBatchCompletedTiles(t.TileName) = True
                    t.GenerationProgress = 90
                    Continue For
                Else
                    CleanIncompleteWorldPainterExport(folderName)
                End If
            End If

            If allowDiskImages Then
                Dim reducedPng As String = Path.Combine(scriptsDir, "image_exports", t.TileName, $"{t.TileName}_terrain_reduced_colors.png")
                Dim hmPng As String = Path.Combine(scriptsDir, "image_exports", t.TileName, "heightmap", $"{t.TileName}.png")
                If File.Exists(reducedPng) AndAlso (New FileInfo(reducedPng)).Length > 0 AndAlso File.Exists(hmPng) AndAlso (New FileInfo(hmPng)).Length > 0 Then
                    magickBatchCompletedTiles(t.TileName) = True
                    preReadyForWp.Add(t)
                    Continue For
                End If
            End If

            If Not ClassWorker.MyTilesSettings.reUseImageFiles Then
                Dim qgisReady As Boolean = qgisBatchCompletedTiles.ContainsKey(t.TileName) OrElse (IsResuming AndAlso AreTileQgisImagesReady(t.TileName))
                Dim gdalReady As Boolean = gdalBatchCompletedTiles.ContainsKey(t.TileName) OrElse (IsResuming AndAlso AreTileGdalHeightmapsReady(t.TileName))
                If qgisReady AndAlso gdalReady Then
                    magickTiles.Add(t)
                End If
            End If
        Next

        Dim totalPotentialWp As Integer = preReadyForWp.Count + magickTiles.Count
        If totalPotentialWp < 2 Then
            ' Fall back cleanly to single-tile Parallel.ForEach if fewer than 2 tiles are eligible
            If magickTiles.Count > 0 Then RunImageMagickBatchPass()
            Return
        End If

        Dim maxWpWorkers As Integer = If(ClassWorker.MyTilesSettings.ParallelWorldPainterGenerations, Math.Max(1, maxParallelWpCount), 1)
        Dim workerCount As Integer = Math.Max(1, Math.Min(maxWpWorkers, totalPotentialWp))
        Dim sampleTileName As String = If(preReadyForWp.Count > 0, preReadyForWp(0).TileName, magickTiles(0).TileName)

        Dim jobSeq As Integer = 0
        Dim enqueuedTiles As New ConcurrentBag(Of Generation)()
        Dim enqueuedCount As Integer = 0
        Dim producerFinished As Boolean = False
        Dim queueSignal As New ManualResetEventSlim(False)

        For Each t In preReadyForWp
            If EnqueueWorldPainterJob(queueDir, jobSeq, t) Then
                enqueuedTiles.Add(t)
                Interlocked.Increment(enqueuedCount)
            End If
        Next

        ' Start WorldPainter JVMs as soon as enough ready tiles exist (or producer finishes), without waiting on slow stragglers
        Dim startThreshold As Integer = Math.Min(totalPotentialWp, Math.Max(2, workerCount))
        Dim consumerTask As Task = Task.Run(
            Sub()
                While keepRunning AndAlso Volatile.Read(enqueuedCount) < startThreshold AndAlso Not Volatile.Read(producerFinished)
                    queueSignal.Wait(300)
                    queueSignal.Reset()
                End While
                Dim readyNow As Integer = Volatile.Read(enqueuedCount)
                If keepRunning AndAlso readyNow > 0 Then
                    Dim actualWorkers As Integer = Math.Max(1, Math.Min(workerCount, If(Volatile.Read(producerFinished), readyNow, totalPotentialWp)))
                    LaunchWorldPainterQueueWorkers(queueDir, actualWorkers, sampleTileName)
                End If
            End Sub)

        If magickTiles.Count > 0 Then
            WriteLog($"Streaming ImageMagick -> WorldPainter Pipeline: processing {magickTiles.Count} image tile(s) while pre-feeding {workerCount} WorldPainter JVM(s).")
            Parallel.ForEach(magickTiles, myOptions,
                Sub(Tile)
                    If Not keepRunning Then Return
                    Dim keepRunningLocal As Boolean = True
                    Dim p As New Process()
                    Dim psi As New ProcessStartInfo() With {
                        .WindowStyle = ProcessWindowStyle.Minimized
                    }
                    If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                        psi.CreateNoWindow = True
                        psi.WindowStyle = ProcessWindowStyle.Hidden
                        psi.UseShellExecute = False
                    End If
                    WaitIfPaused(Tile)
                    If keepRunning AndAlso keepRunningLocal Then
                        ImageMagickBatchExport(Tile.TileName)
                        ImageMagickGeneration(Tile, keepRunningLocal, p, psi)
                        If keepRunning AndAlso keepRunningLocal AndAlso AreTileProcessedImagesReady(Tile.TileName) Then
                            magickBatchCompletedTiles(Tile.TileName) = True
                            If EnqueueWorldPainterJob(queueDir, jobSeq, Tile) Then
                                enqueuedTiles.Add(Tile)
                                Interlocked.Increment(enqueuedCount)
                                queueSignal.Set()
                            End If
                        End If
                    End If
                End Sub)
        End If

        Volatile.Write(producerFinished, True)
        Try
            File.WriteAllText(Path.Combine(queueDir, If(keepRunning, "_DONE.flag", "_STOP.flag")), "1", System.Text.Encoding.ASCII)
        Catch
        End Try
        queueSignal.Set()

        Try
            consumerTask.Wait()
        Catch ex As Exception
            WriteLog($"WorldPainter streaming consumer error: {ex.Message}")
        Finally
            queueSignal.Dispose()
        End Try

        For Each t In enqueuedTiles
            Dim folderName As String = If(ClassWorker.MySelection.SpawnTile = t.TileName, ClassWorker.MyWorldSettings.WorldName, t.TileName)
            If IsTileWorldPainterExportReady(folderName) Then
                wpBatchCompletedTiles(t.TileName) = True
                t.GenerationProgress = 90
                t.Comment = "WorldPainter batch complete"
                WriteLog("WorldPainter batch complete", t.TileName)
                LatestMessage = t.TileName & ": " & t.Comment
            Else
                CleanIncompleteWorldPainterExport(folderName)
            End If
        Next
    End Sub

    Private Sub RunWorldPainterBatchExport(Optional isWorldPainterOnly As Boolean = False)
        wpBatchCompletedTiles.Clear()
        If Not keepRunning Then Return

        Dim scriptsDir As String = ClassWorker.MyTilesSettings.PathToScriptsFolder
        Dim allowDiskImages As Boolean = isWorldPainterOnly OrElse ClassWorker.MyTilesSettings.reUseImageFiles OrElse IsResuming
        Dim targetTiles As New List(Of Generation)()
        For Each t In MyGeneration
            If t.TileName = "Convert pbf" OrElse t.TileName = "Combining" OrElse t.TileName = "Cleanup" OrElse t.TileName.Contains("x") Then
                Continue For
            End If
            Dim folderName As String = If(ClassWorker.MySelection.SpawnTile = t.TileName, ClassWorker.MyWorldSettings.WorldName, t.TileName)
            If IsResuming Then
                If IsTileWorldPainterExportReady(folderName) Then
                    wpBatchCompletedTiles(t.TileName) = True
                    t.GenerationProgress = 90
                    Continue For
                Else
                    CleanIncompleteWorldPainterExport(folderName)
                End If
            End If

            Dim imagesReadyForWp As Boolean = False
            If magickBatchCompletedTiles.ContainsKey(t.TileName) Then
                imagesReadyForWp = True
            ElseIf allowDiskImages Then
                Dim reducedPng As String = Path.Combine(scriptsDir, "image_exports", t.TileName, $"{t.TileName}_terrain_reduced_colors.png")
                Dim hmPng As String = Path.Combine(scriptsDir, "image_exports", t.TileName, "heightmap", $"{t.TileName}.png")
                imagesReadyForWp = File.Exists(reducedPng) AndAlso (New FileInfo(reducedPng)).Length > 0 AndAlso File.Exists(hmPng) AndAlso (New FileInfo(hmPng)).Length > 0
            End If

            If imagesReadyForWp Then
                targetTiles.Add(t)
            End If
        Next
        If targetTiles.Count < 2 Then Return

        Dim queueDir As String = Path.Combine(scriptsDir, "batchfiles", "wp_queue")
        If Directory.Exists(queueDir) Then Directory.Delete(queueDir, True)
        Directory.CreateDirectory(queueDir)

        Dim jobSeq As Integer = 0
        For Each t In targetTiles
            EnqueueWorldPainterJob(queueDir, jobSeq, t)
        Next
        File.WriteAllText(Path.Combine(queueDir, "_DONE.flag"), "1", System.Text.Encoding.ASCII)

        Dim maxWorkers As Integer = If(ClassWorker.MyTilesSettings.ParallelWorldPainterGenerations, Math.Max(1, maxParallelWpCount), 1)
        Dim workerCount As Integer = Math.Max(1, Math.Min(maxWorkers, targetTiles.Count))
        LaunchWorldPainterQueueWorkers(queueDir, workerCount, targetTiles(0).TileName)

        For Each t In targetTiles
            Dim folderName As String = If(ClassWorker.MySelection.SpawnTile = t.TileName, ClassWorker.MyWorldSettings.WorldName, t.TileName)
            If IsTileWorldPainterExportReady(folderName) Then
                wpBatchCompletedTiles(t.TileName) = True
                t.GenerationProgress = 90
                t.Comment = "WorldPainter batch complete"
                WriteLog("WorldPainter batch complete", t.TileName)
                LatestMessage = t.TileName & ": " & t.Comment
            Else
                CleanIncompleteWorldPainterExport(folderName)
            End If
        Next
    End Sub

    Private Sub RunFullEarthQgisBatchExport()
        qgisBatchCompletedTiles.Clear()
        If Not keepRunning Then Return
        If Not ClassWorker.MyWorldSettings.generateFullEarth Then Return
        If ClassWorker.MyTilesSettings.reUseImageFiles Then Return

        Dim targetTiles As New List(Of Generation)()
        For Each t In MyGeneration
            If t.TileName <> "Convert pbf" AndAlso t.TileName <> "Combining" AndAlso t.TileName <> "Cleanup" AndAlso Not t.TileName.Contains("x") Then
                If IsResuming Then
                    If AreTileProcessedImagesReady(t.TileName) Then
                        qgisBatchCompletedTiles(t.TileName) = True
                        t.GenerationProgress = 75
                        t.Comment = "Resumed (images ready)"
                        WriteLog("Resuming: reusing processed QGIS/GDAL/ImageMagick images", t.TileName)
                        Continue For
                    ElseIf AreTileQgisImagesReady(t.TileName) Then
                        qgisBatchCompletedTiles(t.TileName) = True
                        t.GenerationProgress = 40
                        t.Comment = "Resumed (QGIS images ready)"
                        WriteLog("Resuming: reusing existing QGIS images", t.TileName)
                        Continue For
                    End If
                End If
                targetTiles.Add(t)
            End If
        Next
        If targetTiles.Count < 2 Then Return

        Dim workerCount As Integer = Math.Max(1, Math.Min(maxParallelQgisCount, targetTiles.Count))
        Dim buckets(workerCount - 1) As List(Of Generation)
        For i As Integer = 0 To workerCount - 1
            buckets(i) = New List(Of Generation)()
        Next
        For i As Integer = 0 To targetTiles.Count - 1
            buckets(i Mod workerCount).Add(targetTiles(i))
        Next

        WriteLog($"FullEarth QGIS Batch Mode: exporting {targetTiles.Count} tiles across {workerCount} persistent QGIS worker(s).")

        Dim qgisExeName As String = GetQgisExecutableName()
        Dim batchOpts As New ParallelOptions() With {
            .MaxDegreeOfParallelism = workerCount,
            .CancellationToken = cts.Token
        }

        Parallel.For(0, workerCount, batchOpts,
            Sub(slotId)
                Dim bucket = buckets(slotId)
                If bucket.Count = 0 OrElse Not keepRunning Then Return

                Dim tileNames As List(Of String) = bucket.Select(Function(g) g.TileName).ToList()
                Dim tileLookup As New Dictionary(Of String, Generation)(StringComparer.OrdinalIgnoreCase)
                For Each t In bucket
                    tileLookup(t.TileName) = t
                    t.Comment = $"Queued in QGIS worker {slotId + 1} ({bucket.Count} tiles)"
                    LatestMessage = t.TileName & ": " & t.Comment
                Next

                Dim workerQgisDir As String = PrepareIsolatedQgisWorkspace(slotId)
                Dim batchTag As String = $"batch_worker_{slotId}"
                Dim statusFilePath As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "batchfiles", batchTag, "progress.txt")
                Try
                    If File.Exists(statusFilePath) Then File.Delete(statusFilePath)
                Catch
                End Try
                WriteQgisBatchScripts(batchTag, tileNames, workerQgisDir, qgisExeName)

                Dim proc As New Process()
                Dim psi As New ProcessStartInfo($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{batchTag}\2-2-log-qgis.bat") With {
                    .WindowStyle = ProcessWindowStyle.Minimized
                }
                If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                    psi.CreateNoWindow = True
                    psi.WindowStyle = ProcessWindowStyle.Hidden
                    psi.UseShellExecute = False
                End If
                proc.StartInfo = psi
                processList.Add(proc)
                proc.Start()

                Dim lastStatus As String = ""
                Dim pollQgis As Action = Sub()
                                             Try
                                                 If Not File.Exists(statusFilePath) Then Return
                                                 Dim content As String = File.ReadAllText(statusFilePath).Trim()
                                                 If content = "" OrElse content = lastStatus Then Return
                                                 lastStatus = content
                                                 Dim parts() As String = content.Split("|"c)
                                                 If parts.Length >= 4 Then
                                                     Dim stage As String = parts(0)
                                                     Dim curTile As String = parts(1)
                                                     Dim idxStr As String = parts(2)
                                                     Dim totalStr As String = parts(3)
                                                     Dim gt As Generation = Nothing
                                                     If tileLookup.TryGetValue(curTile, gt) Then
                                                         gt.Comment = $"QGIS worker {slotId + 1}: {idxStr}/{totalStr} ({stage})"
                                                         LatestMessage = $"{curTile}: {gt.Comment}"
                                                     End If
                                                 End If
                                             Catch
                                             End Try
                                         End Sub

                While Not proc.WaitForExit(1000)
                    pollQgis()
                End While
                pollQgis()
                processList.Remove(proc)

                For Each t In bucket
                    Dim expectedPng As String = $"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\image_exports\{t.TileName}\{t.TileName}_terrain.png"
                    If File.Exists(expectedPng) Then
                        qgisBatchCompletedTiles(t.TileName) = True
                        t.GenerationProgress = 40
                        t.Comment = "QGIS batch complete"
                        WriteLog("QGIS batch complete", t.TileName)
                        LatestMessage = t.TileName & ": " & t.Comment
                    End If
                Next
            End Sub)
    End Sub

    Private Sub WriteQgisBatchScripts(batchTag As String, tileNames As List(Of String), workerQgisDir As String, qgisExecutableName As String)
        Dim scriptsDir As String = ClassWorker.MyTilesSettings.PathToScriptsFolder
        Directory.CreateDirectory($"{scriptsDir}\batchfiles\{batchTag}")
        Directory.CreateDirectory($"{scriptsDir}\python")
        Directory.CreateDirectory($"{scriptsDir}\logs")

        Dim citySize As String = "villages_5-000-000"
        If CalcScale() > 1000 Then
            citySize = "villages_5-000-000"
        ElseIf CalcScale() > 750 Then
            citySize = "villages_2-500-000"
        ElseIf CalcScale() > 500 Then
            citySize = "villages_1-500-000"
        Else
            citySize = "villages_500-000"
        End If

        Dim terrainSource As String = "backupterrain"
        If ClassWorker.MyWorldSettings.TerrainSource = "Low Quality Offline Terrain" Then
            terrainSource = "backupterrain"
        ElseIf ClassWorker.MyWorldSettings.TerrainSource = "Arcgis" Then
            terrainSource = "terrain_arcgis"
        ElseIf ClassWorker.MyWorldSettings.TerrainSource = "Google" Then
            terrainSource = "terrain_google"
        ElseIf ClassWorker.MyWorldSettings.TerrainSource = "Bing" Then
            terrainSource = "terrain_bing"
        End If
        If CalcScale() > 6000 Then terrainSource = "backupterrain"

        Dim rivers As String = "majorFew"
        Select Case ClassWorker.MyWorldSettings.rivers
            Case "All (small)" : rivers = "small"
            Case "All (medium)" : rivers = "medium"
            Case "All (large)" : rivers = "large"
            Case "Major" : rivers = "majorFew"
            Case "Major + Minor" : rivers = "majorMany"
        End Select
        Dim waterBodies As String = If(ClassWorker.MyWorldSettings.waterBodies = "All", "water", "water_lakes")

        Dim customLayerString As String = "["
        ClassWorker.MyWorldSettings.custom_layers = Trim(ClassWorker.MyWorldSettings.custom_layers)
        Dim customLayers As List(Of String) = ClassWorker.MyWorldSettings.custom_layers.Split(New Char() {" "c}).ToList
        For Each customLayer In customLayers
            If Not customLayer = "" Then
                If customLayer = customLayers.Last Then
                    customLayerString &= "'" & Trim(customLayer) & "'"
                Else
                    customLayerString &= "'" & Trim(customLayer) & "', "
                End If
            End If
        Next
        customLayerString &= "]"

        Dim tilesPyList As String = "[" & String.Join(", ", tileNames.Select(Function(n) $"'{n}'")) & "]"
        Dim useRoads As Boolean = ClassWorker.MyWorldSettings.highways OrElse ClassWorker.MyWorldSettings.streets OrElse ClassWorker.MyWorldSettings.small_streets

        Dim header As String = "try:" & Environment.NewLine &
            vbTab & "import os" & Environment.NewLine &
            vbTab & "from PyQt5.QtCore import *" & Environment.NewLine &
            vbTab & Environment.NewLine &
            vbTab & "path = '" & scriptsDir.Replace("\", "/") & "/'" & Environment.NewLine &
            vbTab & "statusFile = '" & Path.Combine(scriptsDir, "batchfiles", batchTag, "progress.txt").Replace("\", "/") & "'" & Environment.NewLine &
            vbTab & "tiles = " & tilesPyList & Environment.NewLine &
            vbTab & "tile = '" & tileNames(0) & "'" & Environment.NewLine &
            vbTab & "spawntile = '" & ClassWorker.MySelection.SpawnTile & "'" & Environment.NewLine &
            vbTab & "scale = " & ClassWorker.MyWorldSettings.BlocksPerTile & Environment.NewLine &
            vbTab & "verticleScale = " & ClassWorker.MyWorldSettings.VerticalScale & Environment.NewLine &
            vbTab & "TilesPerMap = " & ClassWorker.MyWorldSettings.TilesPerMap & Environment.NewLine &
            vbTab & "rivers = '" & rivers & "'" & Environment.NewLine &
            vbTab & "waterBodies = '" & waterBodies & "'" & Environment.NewLine &
            vbTab & "TerrainSource = '" & terrainSource & "'" & Environment.NewLine &
            vbTab & "citySize = '" & citySize & "'" & Environment.NewLine &
            vbTab & "borders = '" & ClassWorker.MyWorldSettings.bordersBoolean & "'" & Environment.NewLine &
            vbTab & "borderyear = '" & ClassWorker.MyWorldSettings.borders & "'" & Environment.NewLine &
            vbTab & "vanillaGeneration = '" & ClassWorker.MyWorldSettings.vanillaPopulation & "'" & Environment.NewLine &
            vbTab & "useBathymetry = '" & ClassWorker.MyWorldSettings.bathymetry & "'" & Environment.NewLine &
            vbTab & "useOres = '" & ClassWorker.MyWorldSettings.ores & "'" & Environment.NewLine &
            vbTab & "useStateBorders = '" & ClassWorker.MyWorldSettings.stateBorders & "'" & Environment.NewLine &
            vbTab & "useStreams = '" & ClassWorker.MyWorldSettings.streams & "'" & Environment.NewLine &
            vbTab & "useAerodrome = '" & ClassWorker.MyWorldSettings.aerodrome & "'" & Environment.NewLine &
            vbTab & "useRoads = '" & useRoads & "'" & Environment.NewLine &
            vbTab & "customLayers = " & customLayerString

        Dim footer As String = vbTab & "os.kill(os.getpid(), 9)" & Environment.NewLine &
            "except:" & Environment.NewLine &
            vbTab & "with open(os.path.join(os.getenv('APPDATA') + '/', 'EarthTilesPythonError'), 'w') as fp:" & Environment.NewLine &
            vbTab & vbTab & "pass" & Environment.NewLine &
            vbTab & "os.kill(os.getpid(), 9)" & Environment.NewLine

        Dim writePy = Sub(suffix As String, resName As String)
                          Using pyFile = My.Computer.FileSystem.OpenTextFileWriter($"{scriptsDir}\python\{batchTag}{suffix}.py", False, System.Text.Encoding.ASCII)
                              pyFile.WriteLine(header)
                              pyFile.WriteLine(My.Resources.ResourceManager.GetString(resName))
                              pyFile.WriteLine(footer)
                          End Using
                      End Sub

        writePy("", "basescript")
        If ClassWorker.MyWorldSettings.bathymetry Then writePy("_bathymetry", "basescript_bathymetry")
        If ClassWorker.MyWorldSettings.TerrainSource = "High Quality Offline Terrain (Addon)" Then writePy("_terrain", "basescript_terrain")
        If ClassWorker.MyWorldSettings.offlineHeightmap Then writePy("_heightmap", "basescript_heightmap")

        Using logBat = My.Computer.FileSystem.OpenTextFileWriter($"{scriptsDir}\batchfiles\{batchTag}\2-2-log-qgis.bat", False, System.Text.Encoding.ASCII)
            logBat.WriteLine($"set PathToScriptsFolder={scriptsDir}")
            logBat.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\{batchTag}\2-2-qgis.bat"" >> ""%PathToScriptsFolder%\logs\log-{batchTag}.txt""")
        End Using

        Using bat = My.Computer.FileSystem.OpenTextFileWriter($"{scriptsDir}\batchfiles\{batchTag}\2-2-qgis.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(bat, tileNames(0))
            bat.WriteLine($"set PathToQGISProject={workerQgisDir}")
            bat.WriteLine("set GDAL_NUM_THREADS=1")
            bat.WriteLine("set GDAL_CACHEMAX=256")
            bat.WriteLine("set GDAL_DISABLE_READDIR_ON_OPEN=EMPTY_DIR")
            For Each tn In tileNames
                bat.WriteLine($"if Not exist ""%PathToScriptsFolder%\image_exports\{tn}\heightmap"" mkdir ""%PathToScriptsFolder%\image_exports\{tn}\heightmap""")
            Next
            bat.WriteLine($"if Not exist ""%PathToQGISProject%\qgis_profile"" mkdir ""%PathToQGISProject%\qgis_profile""")
            bat.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --profiles-path ""%PathToQGISProject%\qgis_profile"" --project ""%PathToQGISProject%\MinecraftEarthTiles.qgz"" --code ""{scriptsDir}\python\{batchTag}.py""")
            If ClassWorker.MyWorldSettings.bathymetry Then
                bat.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --profiles-path ""%PathToQGISProject%\qgis_profile"" --project ""%PathToQGISBathymetry%\MinecraftEarthTiles_Bathymetry.qgz"" --code ""{scriptsDir}\python\{batchTag}_bathymetry.py""")
            End If
            If ClassWorker.MyWorldSettings.TerrainSource = "High Quality Offline Terrain (Addon)" Then
                bat.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --profiles-path ""%PathToQGISProject%\qgis_profile"" --project ""%PathToQGISTerrain%\MinecraftEarthTiles_Terrain.qgz"" --code ""{scriptsDir}\python\{batchTag}_terrain.py""")
            End If
            If ClassWorker.MyWorldSettings.offlineHeightmap Then
                bat.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --profiles-path ""%PathToQGISProject%\qgis_profile"" --project ""%PathToQGISHeightmap%\MinecraftEarthTiles_Heightmap.qgz"" --code ""{scriptsDir}\python\{batchTag}_heightmap.py""")
            End If
        End Using
    End Sub

    Private Function ComputeSelectionBboxCoords() As String
        If ClassWorker.MyWorldSettings.generateFullEarth Then Return ""
        Dim tiles = ClassWorker.MySelection.TilesList
        If tiles Is Nothing OrElse tiles.Count = 0 Then Return ""

        Dim tilesPerMap As Integer = 1
        If Not Int32.TryParse(ClassWorker.MyWorldSettings.TilesPerMap, tilesPerMap) OrElse tilesPerMap < 1 Then
            Return ""
        End If

        Dim minW As Double = Double.MaxValue
        Dim minS As Double = Double.MaxValue
        Dim maxE As Double = Double.MinValue
        Dim maxN As Double = Double.MinValue
        Dim foundAny As Boolean = False

        For Each tile In tiles
            If String.IsNullOrEmpty(tile) OrElse tile.Contains("x") OrElse tile.Length < 7 Then Continue For
            Dim latiDir As String = tile.Substring(0, 1)
            Dim longDir As String = tile.Substring(3, 1)
            Dim latiNum As Integer = 0
            Dim longNum As Integer = 0
            If Not Int32.TryParse(tile.Substring(1, 2), latiNum) OrElse Not Int32.TryParse(tile.Substring(4, 3), longNum) Then
                Continue For
            End If

            Dim bS As Double
            Dim bN As Double
            If latiDir = "N" Then
                bS = latiNum - tilesPerMap + 1
                bN = latiNum + 1
            Else
                bS = (-1 * latiNum) - tilesPerMap + 1
                bN = (-1 * latiNum) + 1
            End If

            Dim bW As Double
            Dim bE As Double
            If longDir = "E" Then
                bW = longNum
                bE = longNum + tilesPerMap
            Else
                bW = (-1 * longNum)
                bE = (-1 * longNum) + tilesPerMap
            End If

            minW = Math.Min(minW, bW)
            minS = Math.Min(minS, bS)
            maxE = Math.Max(maxE, bE)
            maxN = Math.Max(maxN, bN)
            foundAny = True
        Next

        If Not foundAny Then Return ""
        If (maxE - minW) >= 350 OrElse (maxN - minS) >= 170 Then Return ""

        minW = Math.Max(-180.0, minW - 0.25)
        minS = Math.Max(-90.0, minS - 0.25)
        maxE = Math.Min(180.0, maxE + 0.25)
        maxN = Math.Min(90.0, maxN + 0.25)

        Dim inv = CultureInfo.InvariantCulture
        Return $"{minW.ToString("0.##", inv)},{minS.ToString("0.##", inv)},{maxE.ToString("0.##", inv)},{maxN.ToString("0.##", inv)}"
    End Function

    Private Function ComputeSelectionBboxArg() As String
        Dim coords = ComputeSelectionBboxCoords()
        If String.IsNullOrEmpty(coords) Then Return ""
        Return $" -b={coords}"
    End Function

    Private Function ResolveOsmiumPath() As String
        If Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToOsmium) AndAlso File.Exists(ClassWorker.MyTilesSettings.PathToOsmium) Then
            Return ClassWorker.MyTilesSettings.PathToOsmium
        End If

        If Not String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToScriptsFolder) Then
            Dim local1 = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "osmium.exe")
            If File.Exists(local1) Then Return local1
            Dim local2 = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "osmium", "osmium.exe")
            If File.Exists(local2) Then Return local2
        End If

        Dim userProfile = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile)
        Dim mmCandidate = Path.Combine(userProfile, "tools", "micromamba", "root", "envs", "osmium", "Library", "bin", "osmium.exe")
        If File.Exists(mmCandidate) Then Return mmCandidate

        Dim pathEnv = Environment.GetEnvironmentVariable("PATH")
        If Not String.IsNullOrEmpty(pathEnv) Then
            For Each dirEntry In pathEnv.Split(";"c)
                Dim trimmed = dirEntry.Trim()
                If trimmed = "" Then Continue For
                Try
                    Dim cand = Path.Combine(trimmed, "osmium.exe")
                    If File.Exists(cand) Then Return cand
                Catch
                End Try
            Next
        End If

        Return ""
    End Function

    Private Function HasOsmium() As Boolean
        Return Not String.IsNullOrEmpty(ResolveOsmiumPath())
    End Function

    Private Function GetFilteredOsmFilePath() As String
        Dim pbfOut = $"{ClassWorker.MyTilesSettings.PathToTempOSM}\osm\output.osm.pbf"
        Dim o5mOut = $"{ClassWorker.MyTilesSettings.PathToTempOSM}\osm\output.o5m"
        If HasOsmium() Then
            If File.Exists(pbfOut) Then Return pbfOut
            If File.Exists(o5mOut) Then Return o5mOut
            Return pbfOut
        End If
        Return o5mOut
    End Function

    Private Function FilteredOsmExists() As Boolean
        Dim pbfOut = $"{ClassWorker.MyTilesSettings.PathToTempOSM}\osm\output.osm.pbf"
        Dim o5mOut = $"{ClassWorker.MyTilesSettings.PathToTempOSM}\osm\output.o5m"
        If HasOsmium() Then
            Return File.Exists(pbfOut) OrElse File.Exists(o5mOut)
        End If
        Return File.Exists(o5mOut)
    End Function

    Private Function BuildOsmiumGlobalTags() As String
        Dim tags As New List(Of String) From {
            "natural=glacier", "natural=volcano", "natural=beach",
            "landuse=grass", "natural=grassland", "natural=fell", "natural=heath", "natural=scrub",
            "landuse=forest", "landuse=bare_rock", "natural=scree", "natural=shingle", "natural=wetland"
        }
        If ClassWorker.MyWorldSettings.waterBodies = "All" Then
            tags.AddRange({"water=lake,reservoir", "natural=water", "landuse=reservoir"})
        End If
        If ClassWorker.MyWorldSettings.highways Then
            tags.Add("w/highway=motorway,trunk")
        End If
        If ClassWorker.MyWorldSettings.streets Then
            tags.Add("w/highway=primary,secondary,tertiary")
        End If
        If ClassWorker.MyWorldSettings.small_streets Then
            tags.Add("w/highway=residential")
        End If
        If ClassWorker.MyWorldSettings.riversBoolean And Not (ClassWorker.MyWorldSettings.rivers = "Major" Or ClassWorker.MyWorldSettings.rivers = "Major + Minor") Then
            tags.AddRange({"wr/waterway=river,canal,riverbank", "w/water=river"})
        End If
        If ClassWorker.MyWorldSettings.streams Then
            tags.AddRange({"wr/waterway=river,stream", "w/water=river"})
        End If
        If ClassWorker.MyWorldSettings.farms Then
            tags.Add("wr/landuse=farmland,vineyard")
        End If
        If ClassWorker.MyWorldSettings.meadows Then
            tags.Add("wr/landuse=meadow")
        End If
        If ClassWorker.MyWorldSettings.quarrys Then
            tags.Add("wr/landuse=quarry")
        End If
        If ClassWorker.MyWorldSettings.aerodrome Then
            If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 And CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int16) >= 1024 Then
                tags.Add("aeroway=aerodrome")
            Else
                tags.Add("aeroway=launchpad")
            End If
        End If
        If ClassWorker.MyWorldSettings.buildings Then
            tags.Add("wr/landuse=commercial,construction,industrial,residential,retail")
        End If
        If (ClassWorker.MyWorldSettings.bordersBoolean = True And ClassWorker.MyWorldSettings.borders = "Current") OrElse ClassWorker.MyWorldSettings.stateBorders = True Then
            tags.Add("boundary=administrative")
        End If
        Return String.Join(" ", tags)
    End Function

    Private Sub WriteOsmiumLayerFilters(scriptBatchFile As StreamWriter, osmiumExe As String, srcFile As String, outDir As String)
        Dim emptyOsm As String = """%PathToQGISProject%\empty.osm"""

        If ClassWorker.MyWorldSettings.highways Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\highway.osm"" -f osm ""{srcFile}"" w/highway=motorway,trunk")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\highway.osm*""")
        End If

        If ClassWorker.MyWorldSettings.streets Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\big_road.osm"" -f osm ""{srcFile}"" w/highway=primary,secondary")
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\middle_road.osm"" -f osm ""{srcFile}"" w/highway=tertiary")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\big_road.osm*""")
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\middle_road.osm*""")
        End If

        If ClassWorker.MyWorldSettings.small_streets Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\small_road.osm"" -f osm ""{srcFile}"" w/highway=residential")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\small_road.osm*""")
        End If

        If ClassWorker.MyWorldSettings.waterBodies = "All" Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\water.osm"" -f osm ""{srcFile}"" water=lake,reservoir natural=water wr/landuse=reservoir")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\water.osm*""")
        End If

        scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\wetland.osm"" -f osm ""{srcFile}"" natural=wetland")
        scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\_swamp_tmp.osm.pbf"" ""{srcFile}"" natural=wetland")
        scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\swamp.osm"" -f osm ""{outDir}\_swamp_tmp.osm.pbf"" wetland=swamp")
        scriptBatchFile.WriteLine($"del ""{outDir}\_swamp_tmp.osm.pbf""")

        If ClassWorker.MyWorldSettings.riversBoolean And Not (ClassWorker.MyWorldSettings.rivers = "Major" Or ClassWorker.MyWorldSettings.rivers = "Major + Minor") Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\river.osm"" -f osm ""{srcFile}"" wr/waterway=river,riverbank,canal w/water=river")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\river.osm*""")
        End If

        If ClassWorker.MyWorldSettings.streams Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\stream.osm"" -f osm ""{srcFile}"" wr/waterway=river,stream w/water=river")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\stream.osm*""")
        End If

        scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\glacier.osm"" -f osm ""{srcFile}"" natural=glacier")
        scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\_volcano_tmp.osm.pbf"" ""{srcFile}"" natural=volcano")
        scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\volcano.osm"" -f osm ""{outDir}\_volcano_tmp.osm.pbf"" volcano:status=active")
        scriptBatchFile.WriteLine($"del ""{outDir}\_volcano_tmp.osm.pbf""")
        scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\beach.osm"" -f osm ""{srcFile}"" natural=beach")

        If ClassWorker.MyWorldSettings.forests Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\forest.osm"" -f osm ""{srcFile}"" wr/landuse=forest")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\forest.osm*""")
        End If

        If ClassWorker.MyWorldSettings.farms Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\farmland.osm"" -f osm ""{srcFile}"" wr/landuse=farmland")
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\vineyard.osm"" -f osm ""{srcFile}"" wr/landuse=vineyard")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\farmland.osm*""")
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\vineyard.osm*""")
        End If

        If ClassWorker.MyWorldSettings.meadows Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\meadow.osm"" -f osm ""{srcFile}"" wr/landuse=meadow")
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\grass.osm"" -f osm ""{srcFile}"" wr/landuse=grass,fell,heath,scrub natural=grassland")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\meadow.osm*""")
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\grass.osm*""")
        End If

        If ClassWorker.MyWorldSettings.quarrys Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\quarry.osm"" -f osm ""{srcFile}"" wr/landuse=quarry")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\quarry.osm*""")
        End If

        If ClassWorker.MyWorldSettings.aerodrome Then
            If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 And CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int16) >= 1024 Then
                scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\_aero_tmp.osm.pbf"" ""{srcFile}"" aeroway=aerodrome")
                scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\aerodrome.osm"" -f osm ""{outDir}\_aero_tmp.osm.pbf"" iata")
                scriptBatchFile.WriteLine($"del ""{outDir}\_aero_tmp.osm.pbf""")
            Else
                scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\aerodrome.osm"" -f osm ""{srcFile}"" aeroway=launchpad")
            End If
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\aerodrome.osm*""")
        End If

        scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\bare_rock.osm"" -f osm ""{srcFile}"" wr/landuse=bare_rock wr/natural=scree,shingle")

        If ClassWorker.MyWorldSettings.buildings Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\urban.osm"" -f osm ""{srcFile}"" wr/landuse=commercial,construction,industrial,residential,retail")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\urban.osm*""")
        End If

        If ClassWorker.MyWorldSettings.bordersBoolean = True And ClassWorker.MyWorldSettings.borders = "Current" Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\_border_tmp.osm.pbf"" ""{srcFile}"" boundary=administrative")
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\border.osm"" -f osm ""{outDir}\_border_tmp.osm.pbf"" admin_level=2")
            scriptBatchFile.WriteLine($"del ""{outDir}\_border_tmp.osm.pbf""")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\border.osm*""")
        End If

        If ClassWorker.MyWorldSettings.stateBorders = True Then
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\_sborder_tmp.osm.pbf"" ""{srcFile}"" boundary=administrative")
            scriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""{outDir}\stateborder.osm"" -f osm ""{outDir}\_sborder_tmp.osm.pbf"" admin_level=3,4")
            scriptBatchFile.WriteLine($"del ""{outDir}\_sborder_tmp.osm.pbf""")
        Else
            scriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y {emptyOsm} ""{outDir}\stateborder.osm*""")
        End If
    End Sub

    Public Sub CreateGeneration()
        If ClassWorker.MySelection.TilesList.Count = 0 Then
            Throw New Exception($"No Tiles selected.")
        End If
        maxTiles = Math.Max(1, (ClassWorker.MySelection.TilesList.Count + 3) - ClassWorker.MySelection.VoidTiles)
        MyGeneration = New List(Of Generation)
        MyGeneration.Add(New Generation("Convert pbf"))
        For Each Tile In ClassWorker.MySelection.TilesList
            MyGeneration.Add(New Generation(Tile))
        Next
        MyGeneration.Add(New Generation("Combining"))
        MyGeneration.Add(New Generation("Cleanup"))
    End Sub

    Private Sub InitPendingSelectionState(mode As String)
        SyncLock stateSaveLock
            pendingSelection = New Selection() With {
                .SpawnTile = ClassWorker.MySelection.SpawnTile,
                .VoidTiles = ClassWorker.MySelection.VoidTiles,
                .TilesList = New List(Of String)(ClassWorker.MySelection.TilesList),
                .FullTileList = New List(Of String)(ClassWorker.MySelection.FullTileList)
            }
            Dim pendingCount As Integer = Math.Max(0, pendingSelection.TilesList.Count - pendingSelection.VoidTiles)
            Dim totalToRecord As Integer = pendingCount
            If IsResuming Then
                Dim prevRem As Integer = 0
                Dim prevTotal As Integer = 0
                Dim prevWorld As String = ""
                Dim prevMode As String = ""
                ClassWorker.GetUnfinishedGenerationInfo(prevRem, prevTotal, prevWorld, prevMode)
                If prevTotal > totalToRecord Then
                    totalToRecord = prevTotal
                End If
            End If
            ClassWorker.SaveUnfinishedState(mode, totalToRecord, pendingSelection)
        End SyncLock
    End Sub

    Private Sub MarkTileCompletedInState(tileName As String)
        SyncLock stateSaveLock
            If pendingSelection IsNot Nothing AndAlso pendingSelection.TilesList IsNot Nothing Then
                pendingSelection.TilesList.Remove(tileName)
            End If
            SaveCurrentState()
        End SyncLock
    End Sub

    Public Sub CombineOnly_Generation()

        WriteLog("Starting Combining Only.")

        keepRunning = True

        Dim currentProcess As New Process
        Dim currentProcessInfo As New ProcessStartInfo

        currentProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
        If ClassWorker.MyTilesSettings.cmdVisibility = False Then
            currentProcessInfo.CreateNoWindow = True
            currentProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
            currentProcessInfo.UseShellExecute = False
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Convert pbf" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        Parallel.ForEach(MyGeneration.AsParallel().AsOrdered(),
            myOptions,
            Sub(Tile)
                If Not Tile.TileName = "Convert pbf" And Not Tile.TileName = "Combining" And Not Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment, Tile.TileName)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            End Sub)

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Combining" Then
                    LatestTile = Tile.TileName
                    LatestTile = Tile.TileName
                    CombineBatchExport()
                    CombineGeneration(Tile, currentProcess, currentProcessInfo)
                    If Not ClassWorker.MyTilesSettings.PathToMinutor = "" And ClassWorker.MyTilesSettings.minutor = True Then
                        MinutorFinalRenderExort(Tile.TileName)
                        MinutorFinalGeneration(Tile, currentProcess, currentProcessInfo)
                    End If
                    Tile.GenerationProgress = 100
                    Tile.Comment = "Finished"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                    Finished()
                End If
            Next
        End If

    End Sub

    Public Sub CleanupOnly_Generation()

        WriteLog("Starting Cleanup Only.")

        keepRunning = True

        Dim currentProcess As New Process
        Dim currentProcessInfo As New ProcessStartInfo

        currentProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
        If ClassWorker.MyTilesSettings.cmdVisibility = False Then
            currentProcessInfo.CreateNoWindow = True
            currentProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
            currentProcessInfo.UseShellExecute = False
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Convert pbf" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        Parallel.ForEach(MyGeneration.AsParallel().AsOrdered(),
            myOptions,
            Sub(Tile)
                If Not Tile.TileName = "Convert pbf" And Not Tile.TileName = "Combining" And Not Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName

                    Dim keepRunningLocal As Boolean = True

                    Dim currentParallelProcess As New Process
                    Dim currentParallelProcessInfo As New ProcessStartInfo

                    If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                        currentParallelProcessInfo.CreateNoWindow = True
                        currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                        currentParallelProcessInfo.UseShellExecute = False
                    End If

                    If Not Tile.TileName.Contains("x") Then

                        Try
                            If keepRunning And keepRunningLocal Then
                                CleanupBatchExport(Tile.TileName)
                                CleanupGeneration(Tile, currentParallelProcess, currentParallelProcessInfo)
                            End If

                            If keepRunning And keepRunningLocal Then
                                SyncLock stateSaveLock
                                    tilesReady += 1
                                End SyncLock
                                Tile.GenerationProgress = 100
                                CalculateDuration()
                                Tile.Comment = "Finished"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                            End If

                        Catch ex As Exception
                            WriteLog(ex.Message)
                            Tile.Comment = ex.Message
                            WriteLog(Tile.Comment, Tile.TileName)
                            LatestMessage = Tile.TileName & ": " & Tile.Comment
                        End Try

                    End If

                End If

            End Sub)

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Combining" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName
                    CleanupFinalBatchExport()
                    CleanUpFinalGeneration(Tile, currentProcess, currentProcessInfo)
                    Finished()
                End If
            Next
        End If

    End Sub

    Public Sub OsmOnly_Generation()

        WriteLog("Starting OSM only generation.")

        keepRunning = True
        InitPendingSelectionState("OsmOnly")

        Dim currentProcess As New Process
        Dim currentProcessInfo As New ProcessStartInfo

        currentProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
        If ClassWorker.MyTilesSettings.cmdVisibility = False Then
            currentProcessInfo.CreateNoWindow = True
            currentProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
            currentProcessInfo.UseShellExecute = False
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                Try
                    If Tile.TileName = "Convert pbf" Then
                        LatestTile = Tile.TileName
                        OsmbatExportPrepare()
                        OsmbatGenerationPrepare(Tile, currentProcess, currentProcessInfo)
                    End If

                Catch ex As Exception
                    WriteLog(ex.Message)
                    Tile.Comment = ex.Message
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End Try
            Next
        End If

        Parallel.ForEach(MyGeneration.AsParallel().AsOrdered(),
            myOptions,
            Sub(Tile)
                If Not Tile.TileName = "Convert pbf" And Not Tile.TileName = "Combining" And Not Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName

                    Dim keepRunningLocal As Boolean = True

                    Dim currentParallelProcess As New Process
                    Dim currentParallelProcessInfo As New ProcessStartInfo

                    If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                        currentParallelProcessInfo.CreateNoWindow = True
                        currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                        currentParallelProcessInfo.UseShellExecute = False
                    End If

                    If Not Tile.TileName.Contains("x") Then

                        Try

                            If Not ClassWorker.MyWorldSettings.generateFullEarth Then

                                If ClassWorker.MyWorldSettings.geofabrik = True And ClassWorker.MyTilesSettings.reUseOsmFiles = False And ClassWorker.MyTilesSettings.reUseImageFiles = False Then
                                    If Not FilteredOsmExists() Then
                                        Tile.Comment = "Error: Could Not find filtered OSM file (output.osm.pbf / output.o5m)"
                                        WriteLog(Tile.Comment, Tile.TileName)
                                        LatestMessage = Tile.TileName & ": " & Tile.Comment
                                        keepRunning = False
                                    End If
                                End If

                                If ClassWorker.MyWorldSettings.geofabrik = False Then
                                    currentParallelProcessInfo.CreateNoWindow = False
                                    currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
                                    currentParallelProcessInfo.UseShellExecute = True
                                End If

                                WaitIfPaused(Tile)

                                If keepRunning And keepRunningLocal Then
                                    If ClassWorker.MyWorldSettings.geofabrik = False Then
                                        If AcquireSemaphoreWithWait(overpassSemaphore, Tile, "Waiting for Overpass-API") Then
                                            Try
                                                If keepRunning And keepRunningLocal Then
                                                    OsmbatBatchExport(Tile.TileName)
                                                    OsmbatGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                                End If
                                            Finally
                                                overpassSemaphore.Release()
                                            End Try
                                        End If
                                    Else
                                        OsmbatBatchExport(Tile.TileName)
                                        OsmbatGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                    End If
                                End If

                                If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                                    currentParallelProcessInfo.CreateNoWindow = True
                                    currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                                    currentParallelProcessInfo.UseShellExecute = False
                                End If

                                WaitIfPaused(Tile)

                                If keepRunning And keepRunningLocal Then
                                    If HasOgr2Ogr() Then
                                        QgisRepairBatchExport(Tile.TileName)
                                        QgisRepairGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                    Else
                                        Dim repairSlot As Integer = -1
                                        If AcquireQgisSlot(Tile, repairSlot) Then
                                            Try
                                                QgisRepairBatchExport(Tile.TileName)
                                                QgisRepairGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                            Finally
                                                ReleaseQgisSlot(repairSlot)
                                            End Try
                                        End If
                                    End If
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\beach.dbf") Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\beach.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\broadleaved.dbf") = True And My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\mixedforest.dbf") = True And My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\needleleaved.dbf") = True Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\forest.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\farmland.dbf") Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\farmland.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\glacier.dbf") Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\glacier.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\grass.dbf") Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\grass.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\meadow.dbf") Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\meadow.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\quarry.dbf") Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\quarry.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\urban.dbf") Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\urban.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\water.dbf") Then
                                    Try
                                        File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\water.osm")
                                    Catch ex As Exception
                                        WriteLog(ex.Message)
                                    End Try
                                End If

                                If keepRunning And keepRunningLocal Then
                                    SyncLock stateSaveLock
                                        tilesReady += 1
                                    End SyncLock
                                    MarkTileCompletedInState(Tile.TileName)
                                    Tile.GenerationProgress = 100
                                    CalculateDuration()
                                    Tile.Comment = "Finished"
                                    WriteLog(Tile.Comment, Tile.TileName)
                                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                                End If

                            Else

                                    Tile.GenerationProgress = 100
                                CalculateDuration()
                                Tile.Comment = "Skipped"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment

                            End If
                        Catch ex As Exception
                            WriteLog(ex.Message)
                            Tile.Comment = ex.Message
                            WriteLog(Tile.Comment, Tile.TileName)
                            LatestMessage = Tile.TileName & ": " & Tile.Comment
                        End Try

                    Else

                        Tile.GenerationProgress = 100
                        CalculateDuration()
                        Tile.Comment = "Skipped"
                        WriteLog(Tile.Comment, Tile.TileName)
                        LatestMessage = Tile.TileName & ": " & Tile.Comment

                    End If

                End If

            End Sub)

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Combining" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                    Finished()
                End If
            Next
        End If

    End Sub

    Public Sub ImagesOnly_Generation()

        WriteLog("Starting Images only generation.")

        keepRunning = True
        InitPendingSelectionState("ImagesOnly")

        Dim currentProcess As New Process
        Dim currentProcessInfo As New ProcessStartInfo

        currentProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
        If ClassWorker.MyTilesSettings.cmdVisibility = False Then
            currentProcessInfo.CreateNoWindow = True
            currentProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
            currentProcessInfo.UseShellExecute = False
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Convert pbf" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        RunFullEarthQgisBatchExport()
        RunOfflineHqGdalBatchExport()
        RunImageMagickBatchPass()

        Parallel.ForEach(MyGeneration.AsParallel().AsOrdered(),
            myOptions,
            Sub(Tile)
                If Not Tile.TileName = "Convert pbf" And Not Tile.TileName = "Combining" And Not Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName

                    Dim keepRunningLocal As Boolean = True

                    Dim currentParallelProcess As New Process
                    Dim currentParallelProcessInfo As New ProcessStartInfo

                    If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                        currentParallelProcessInfo.CreateNoWindow = True
                        currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                        currentParallelProcessInfo.UseShellExecute = False
                    End If

                    If Not Tile.TileName.Contains("x") Then

                        Try
                            Dim filesList As New List(Of String)
                            If ClassWorker.MyWorldSettings.generateFullEarth Then
                                filesList = New List(Of String) From {
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\aerodrome.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\bare_rock.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\big_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\border.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\stateborder.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\highway.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\middle_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\river.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\small_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\stream.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\vineyard.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\volcano.osm"
                                }
                            Else
                                filesList = New List(Of String) From {
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\aerodrome.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\bare_rock.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\big_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\border.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\stateborder.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\highway.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\middle_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\river.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\small_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\stream.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\vineyard.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\volcano.osm"
                                }
                            End If

                            Dim missingOSM As Integer = 0
                            For Each myFile In filesList
                                If keepRunning And keepRunningLocal And Not My.Computer.FileSystem.FileExists($"{myFile}") Then
                                    missingOSM += 1
                                End If
                            Next
                            If missingOSM > 1 Then
                                Tile.Comment = $"Error {missingOSM} osm files missing"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                                    keepRunning = False
                                End If
                                keepRunningLocal = False
                                Return
                            End If

                            If magickBatchCompletedTiles.ContainsKey(Tile.TileName) OrElse (IsResuming AndAlso AreTileProcessedImagesReady(Tile.TileName)) Then
                                SyncLock stateSaveLock
                                    tilesReady += 1
                                End SyncLock
                                MarkTileCompletedInState(Tile.TileName)
                                Tile.GenerationProgress = 100
                                CalculateDuration()
                                Tile.Comment = "Finished"
                                WriteLog(If(magickBatchCompletedTiles.ContainsKey(Tile.TileName), "Finished (batch pass)", "Resuming: processed images already complete"), Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Return
                            End If

                            If IsResuming AndAlso Not qgisBatchCompletedTiles.ContainsKey(Tile.TileName) AndAlso AreTileQgisImagesReady(Tile.TileName) Then
                                qgisBatchCompletedTiles(Tile.TileName) = True
                                Tile.GenerationProgress = 40
                                WriteLog("Resuming: reusing existing QGIS images", Tile.TileName)
                            End If

                            If Not qgisBatchCompletedTiles.ContainsKey(Tile.TileName) Then
                                Dim qgisSlotImg As Integer = -1
                                If AcquireQgisSlot(Tile, qgisSlotImg) Then
                                    Try
                                        Dim workerQgisDir = PrepareIsolatedQgisWorkspace(qgisSlotImg)
                                        QgisBatchExport(Tile.TileName, workerQgisDir)
                                        QgisGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo, qgisSlotImg)
                                    Finally
                                        ReleaseQgisSlot(qgisSlotImg)
                                    End Try
                                End If
                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 AndAlso Not HasOfflineHqHeightmap() Then

                                While pause = True
                                    Tile.Comment = "Pause"
                                    WriteLog(Tile.Comment, Tile.TileName)
                                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                                    Threading.Thread.Sleep(10000)
                                End While

                                If keepRunning And keepRunningLocal Then
                                    TartoolBatchExport(Tile.TileName)
                                    TartoolGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                End If

                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If keepRunning And keepRunningLocal AndAlso Not gdalBatchCompletedTiles.ContainsKey(Tile.TileName) Then
                                If IsResuming AndAlso AreTileGdalHeightmapsReady(Tile.TileName) Then
                                    Tile.GenerationProgress = 60
                                    WriteLog("Resuming: reusing existing GDAL heightmap", Tile.TileName)
                                Else
                                    GdalBatchExport(Tile.TileName)
                                    If HasOfflineHqHeightmap() Then
                                        If AcquireSemaphoreWithWait(gdalHqSemaphore, Tile, "Waiting for heightmap disk read") Then
                                            Try
                                                If keepRunning And keepRunningLocal Then
                                                    GdalGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                                End If
                                            Finally
                                                gdalHqSemaphore.Release()
                                            End Try
                                        End If
                                    Else
                                        GdalGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                    End If
                                End If
                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If keepRunning And keepRunningLocal And Not My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\image_exports\{Tile.TileName}\heightmap\{Tile.TileName}_exported.png") Then
                                Tile.Comment = "Error " & Tile.TileName & " Heightmap Not found"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                                    keepRunning = False
                                End If
                                keepRunningLocal = False
                                Return
                            End If

                            If keepRunning And keepRunningLocal Then
                                ImageMagickBatchExport(Tile.TileName)
                                ImageMagickGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                            End If

                            If keepRunning And keepRunningLocal Then
                                SyncLock stateSaveLock
                                    tilesReady += 1
                                End SyncLock
                                MarkTileCompletedInState(Tile.TileName)
                                Tile.GenerationProgress = 100
                                CalculateDuration()
                                Tile.Comment = "Finished"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                            End If

                        Catch ex As Exception
                            WriteLog(ex.Message)
                            Tile.Comment = ex.Message
                            WriteLog(Tile.Comment, Tile.TileName)
                            LatestMessage = Tile.TileName & ": " & Tile.Comment
                        End Try

                    Else

                        Tile.GenerationProgress = 100
                        CalculateDuration()
                        Tile.Comment = "Skipped"
                        WriteLog(Tile.Comment, Tile.TileName)
                        LatestMessage = Tile.TileName & ": " & Tile.Comment

                    End If

                End If

            End Sub)

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Combining" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                    Finished()
                End If
            Next
        End If

    End Sub

    Public Sub WorldPainterOnly_Generation()

        WriteLog("Starting WorldPainter only generation.")

        keepRunning = True
        InitPendingSelectionState("WorldPainterOnly")

        Dim currentProcess As New Process
        Dim currentProcessInfo As New ProcessStartInfo

        currentProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
        If ClassWorker.MyTilesSettings.cmdVisibility = False Then
            currentProcessInfo.CreateNoWindow = True
            currentProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
            currentProcessInfo.UseShellExecute = False
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Convert pbf" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        RunWorldPainterBatchExport(True)

        Parallel.ForEach(MyGeneration.AsParallel().AsOrdered(),
            myOptions,
            Sub(Tile)
                If Not Tile.TileName = "Convert pbf" And Not Tile.TileName = "Combining" And Not Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName

                    Dim keepRunningLocal As Boolean = True

                    Dim currentParallelProcess As New Process
                    Dim currentParallelProcessInfo As New ProcessStartInfo

                    If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                        currentParallelProcessInfo.CreateNoWindow = True
                        currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                        currentParallelProcessInfo.UseShellExecute = False
                    End If

                    If Tile.TileName.Contains("x") Then

                        Try

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If keepRunning And keepRunningLocal Then
                                VoidScriptBatchExport(Tile.TileName)
                                VoidScriptGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                            End If
                            Dim r As Random = New Random(Tile.TileName.GetHashCode())
                            Dim timer As Int32 = r.Next(1, 10000)
                            Threading.Thread.Sleep(timer)

                            If keepRunning And keepRunningLocal Then
                                MarkTileCompletedInState(Tile.TileName)
                                Tile.GenerationProgress = 100
                                CalculateDuration()
                                Tile.Comment = "Finished"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                            End If

                        Catch ex As Exception
                            WriteLog(ex.Message)
                            Tile.Comment = ex.Message
                            WriteLog(Tile.Comment, Tile.TileName)
                            LatestMessage = Tile.TileName & ": " & Tile.Comment
                        End Try

                    Else

                        Try

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If keepRunning And keepRunningLocal And Not My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\image_exports\{Tile.TileName}\{Tile.TileName}_terrain_reduced_colors.png") Then
                                Tile.Comment = "Error " & Tile.TileName & "_terrain_reduced_colors.png Not found"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                                    keepRunning = False
                                End If
                                keepRunningLocal = False
                                Return
                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            Dim Foldername As String = ""
                            If ClassWorker.MySelection.SpawnTile = Tile.TileName Then
                                Foldername = ClassWorker.MyWorldSettings.WorldName
                            Else
                                Foldername = Tile.TileName
                            End If

                            If keepRunning And keepRunningLocal Then
                                If wpBatchCompletedTiles.ContainsKey(Tile.TileName) Then
                                    Tile.GenerationProgress = 90
                                ElseIf IsResuming AndAlso IsTileWorldPainterExportReady(Foldername) Then
                                    Tile.GenerationProgress = 90
                                    WriteLog("Resuming: reusing existing WorldPainter export", Tile.TileName)
                                ElseIf AcquireSemaphoreWithWait(worldPainterSemaphore, Tile, "Waiting for WorldPainter") Then
                                    Try
                                        CleanIncompleteWorldPainterExport(Foldername)
                                        WpScriptBatchExport(Tile.TileName, False)
                                        WpScriptGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)

                                        If Not IsTileWorldPainterExportReady(Foldername) Then
                                            CleanIncompleteWorldPainterExport(Foldername)
                                            currentParallelProcessInfo.CreateNoWindow = False
                                            currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
                                            currentParallelProcessInfo.UseShellExecute = True
                                            WpScriptBatchExport(Tile.TileName, True)
                                            WpScriptDebugGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                            If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                                                currentParallelProcessInfo.CreateNoWindow = True
                                                currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                                                currentParallelProcessInfo.UseShellExecute = False
                                            End If
                                        End If
                                    Finally
                                        worldPainterSemaphore.Release()
                                    End Try
                                End If
                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If keepRunning And keepRunningLocal And Not IsTileWorldPainterExportReady(Foldername) Then
                                Tile.Comment = "Error " & Tile.TileName & " WorldPainter export (.mca/level.dat) incomplete or not found"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                                    keepRunning = False
                                End If
                                keepRunningLocal = False
                                Return
                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If Not ClassWorker.MyTilesSettings.PathToMinutor = "" Then
                                If keepRunning And keepRunningLocal Then
                                    MinutorRenderExort(Tile.TileName)
                                    MinutorGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                End If
                            End If

                            If keepRunning And keepRunningLocal Then
                                SyncLock stateSaveLock
                                    tilesReady += 1
                                End SyncLock
                                MarkTileCompletedInState(Tile.TileName)
                                Tile.GenerationProgress = 100
                                CalculateDuration()
                                Tile.Comment = "Finished"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                            End If

                        Catch ex As Exception
                            WriteLog(ex.Message)
                            Tile.Comment = ex.Message
                            WriteLog(Tile.Comment, Tile.TileName)
                            LatestMessage = Tile.TileName & ": " & Tile.Comment
                        End Try

                    End If

                End If

            End Sub)

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Combining" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName
                    Tile.GenerationProgress = 100
                    tilesReady += 1
                    CalculateDuration()
                    Tile.Comment = "Skipped"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                    Finished()
                End If
            Next
        End If

    End Sub

    Public Sub Tile_Generation()

        WriteLog(If(IsResuming, "Resuming Complete Generation.", "Starting Complete Generation."))

        keepRunning = True
        If Not IsResuming Then
            ' Ensure stale WorldPainter exports from an earlier aborted map cannot mix into a fresh generation
            Dim exportsDir As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "wpscript", "exports")
            Try
                If Directory.Exists(exportsDir) Then Directory.Delete(exportsDir, True)
                Directory.CreateDirectory(exportsDir)
            Catch ex As Exception
                WriteLog($"Could not pre-clean wpscript\exports: {ex.Message}")
            End Try
        End If
        InitPendingSelectionState("Complete")

        Dim currentProcess As New Process
        Dim currentProcessInfo As New ProcessStartInfo

        currentProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
        If ClassWorker.MyTilesSettings.cmdVisibility = False Then
            currentProcessInfo.CreateNoWindow = True
            currentProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
            currentProcessInfo.UseShellExecute = False
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                Try
                    If Tile.TileName = "Convert pbf" Then
                        LatestTile = Tile.TileName
                        OsmbatExportPrepare()
                        OsmbatGenerationPrepare(Tile, currentProcess, currentProcessInfo)
                    End If
                Catch ex As Exception
                    Tile.Comment = ex.Message
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End Try
            Next
        End If

        RunFullEarthQgisBatchExport()
        RunOfflineHqGdalBatchExport()
        RunStreamingImageMagickAndWorldPainterPipeline()

        Parallel.ForEach(MyGeneration.AsParallel().AsOrdered(),
            myOptions,
            Sub(Tile)
                If Not Tile.TileName = "Convert pbf" And Not Tile.TileName = "Combining" And Not Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName

                    Dim keepRunningLocal As Boolean = True

                    Dim currentParallelProcess As New Process
                    Dim currentParallelProcessInfo As New ProcessStartInfo

                    If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                        currentParallelProcessInfo.CreateNoWindow = True
                        currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                        currentParallelProcessInfo.UseShellExecute = False
                    End If

                    If Tile.TileName.Contains("x") Then

                        Try

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If keepRunning And keepRunningLocal Then
                                VoidScriptBatchExport(Tile.TileName)
                                VoidScriptGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                            End If
                            Dim r As Random = New Random(Tile.TileName.GetHashCode())
                            Dim timer As Int32 = r.Next(1, 10000)
                            Threading.Thread.Sleep(timer)

                            If keepRunning And keepRunningLocal Then
                                MarkTileCompletedInState(Tile.TileName)
                                Tile.GenerationProgress = 100
                                CalculateDuration()
                                Tile.Comment = "Finished"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                            End If

                        Catch ex As Exception
                            WriteLog(ex.Message)
                            Tile.Comment = ex.Message
                            WriteLog(Tile.Comment, Tile.TileName)
                            LatestMessage = Tile.TileName & ": " & Tile.Comment
                        End Try

                    Else

                        Try

                            If Not ClassWorker.MyWorldSettings.generateFullEarth Then

                                Dim reUseFilesList As New List(Of String) From {
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\aerodrome.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\bare_rock.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\big_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\border.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\stateborder.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\highway.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\middle_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\river.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\small_road.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\stream.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\vineyard.osm",
                                    ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\volcano.osm"
                                }

                                For Each myFile In reUseFilesList
                                    If keepRunning And keepRunningLocal And Not My.Computer.FileSystem.FileExists($"{myFile}") And ClassWorker.MyTilesSettings.reUseImageFiles = False Then
                                        ClassWorker.MyTilesSettings.reUseOsmFiles = False
                                    End If
                                Next

                                If ClassWorker.MyWorldSettings.geofabrik = True And ClassWorker.MyTilesSettings.reUseOsmFiles = False And ClassWorker.MyTilesSettings.reUseImageFiles = False Then
                                    If Not FilteredOsmExists() Then
                                        Tile.Comment = "Error Could Not find filtered OSM file (output.osm.pbf / output.o5m)"
                                        WriteLog(Tile.Comment, Tile.TileName)
                                        LatestMessage = Tile.TileName & ": " & Tile.Comment
                                        keepRunning = False
                                    End If
                                End If

                                If ClassWorker.MyTilesSettings.reUseOsmFiles = False And ClassWorker.MyTilesSettings.reUseImageFiles = False Then
                                    Dim skipTileOsm As Boolean = False
                                    If IsResuming Then
                                        Dim osmReadyCheck As Boolean = True
                                        For Each myFile In reUseFilesList
                                            If Not File.Exists(myFile) Then
                                                osmReadyCheck = False
                                                Exit For
                                            End If
                                        Next
                                        If osmReadyCheck AndAlso File.Exists($"{ClassWorker.MyTilesSettings.PathToTempOSM}\osm\{Tile.TileName}\water.shp") Then
                                            skipTileOsm = True
                                            WriteLog("Resuming: reusing existing OSM/repaired files", Tile.TileName)
                                        End If
                                    End If

                                    If Not skipTileOsm Then
                                    If ClassWorker.MyWorldSettings.geofabrik = False Then
                                        currentParallelProcessInfo.CreateNoWindow = False
                                        currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
                                        currentParallelProcessInfo.UseShellExecute = True
                                    End If

                                    WaitIfPaused(Tile)

                                    If keepRunning And keepRunningLocal Then
                                        If ClassWorker.MyWorldSettings.geofabrik = False Then
                                            If AcquireSemaphoreWithWait(overpassSemaphore, Tile, "Waiting for Overpass-API") Then
                                                Try
                                                    If keepRunning And keepRunningLocal Then
                                                        OsmbatBatchExport(Tile.TileName)
                                                        OsmbatGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                                    End If
                                                Finally
                                                    overpassSemaphore.Release()
                                                End Try
                                            End If
                                        Else
                                            OsmbatBatchExport(Tile.TileName)
                                            OsmbatGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                        End If
                                    End If

                                    If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                                        currentParallelProcessInfo.CreateNoWindow = True
                                        currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                                        currentParallelProcessInfo.UseShellExecute = False
                                    End If

                                    WaitIfPaused(Tile)

                                    If keepRunning And keepRunningLocal Then
                                        If HasOgr2Ogr() Then
                                            QgisRepairBatchExport(Tile.TileName)
                                            QgisRepairGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                        Else
                                            Dim repairSlotTile As Integer = -1
                                            If AcquireQgisSlot(Tile, repairSlotTile) Then
                                                Try
                                                    QgisRepairBatchExport(Tile.TileName)
                                                    QgisRepairGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                                Finally
                                                    ReleaseQgisSlot(repairSlotTile)
                                                End Try
                                            End If
                                        End If
                                    End If
                                    End If ' Not skipTileOsm

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\beach.dbf") Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\beach.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\broadleaved.dbf") = True And My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\mixedforest.dbf") = True And My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\needleleaved.dbf") = True Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\forest.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\farmland.dbf") Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\farmland.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\glacier.dbf") Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\glacier.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\grass.dbf") Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\grass.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\meadow.dbf") Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\meadow.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\quarry.dbf") Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\quarry.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\urban.dbf") Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\urban.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\water.dbf") Then
                                        Try
                                            File.Delete($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\osm\{Tile.TileName}\water.osm")
                                        Catch ex As Exception
                                            WriteLog(ex.Message)
                                        End Try
                                    End If

                                End If
                            End If

                            ' NOTE: Full image-stage resume checkpoint relies on AreTileProcessedImagesReady()
                            ' ('{Tile}_terrain_reduced_colors.png' as last output of 5-magick.bat + offline HQ slope check).
                            ' Granular QGIS-only resume relies on AreTileQgisImagesReady() so tiles whose QGIS PNGs are
                            ' already exported skip QGIS and proceed directly to GDAL (4-gdal.bat) + ImageMagick (5-magick.bat).
                            Dim skipTileImages As Boolean = False
                            If magickBatchCompletedTiles.ContainsKey(Tile.TileName) Then
                                skipTileImages = True
                                Tile.GenerationProgress = 75
                            ElseIf IsResuming AndAlso AreTileProcessedImagesReady(Tile.TileName) Then
                                skipTileImages = True
                                Tile.GenerationProgress = 75
                                WriteLog("Resuming: reusing existing exported images", Tile.TileName)
                            End If

                            If (ClassWorker.MyTilesSettings.reUseImageFiles = False) AndAlso Not skipTileImages Then

                                Dim filesList As New List(Of String)
                                If ClassWorker.MyWorldSettings.generateFullEarth Then
                                    filesList = New List(Of String) From {
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\aerodrome.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\bare_rock.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\big_road.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\border.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\stateborder.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\highway.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\middle_road.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\river.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\small_road.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\stream.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\vineyard.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\all\volcano.osm"
                                     }
                                Else
                                    filesList = New List(Of String) From {
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\aerodrome.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\bare_rock.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\big_road.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\border.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\stateborder.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\highway.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\middle_road.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\river.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\small_road.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\stream.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\vineyard.osm",
                                         ClassWorker.MyTilesSettings.PathToTempOSM & "\osm\" & Tile.TileName & "\volcano.osm"
                                     }
                                End If

                                If IsResuming AndAlso Not qgisBatchCompletedTiles.ContainsKey(Tile.TileName) AndAlso AreTileQgisImagesReady(Tile.TileName) Then
                                    qgisBatchCompletedTiles(Tile.TileName) = True
                                    Tile.GenerationProgress = 40
                                    WriteLog("Resuming: reusing existing QGIS images", Tile.TileName)
                                End If

                                If Not qgisBatchCompletedTiles.ContainsKey(Tile.TileName) Then
                                    Dim missingOSM As Integer = 0
                                    For Each myFile In filesList
                                        If keepRunning And keepRunningLocal And Not My.Computer.FileSystem.FileExists($"{myFile}") Then
                                            missingOSM += 1
                                        End If
                                    Next
                                    If missingOSM > 1 Then
                                        Tile.Comment = $"Error {missingOSM} osm files missing"
                                        WriteLog(Tile.Comment, Tile.TileName)
                                        LatestMessage = Tile.TileName & ": " & Tile.Comment
                                        If Not ClassWorker.MyTilesSettings.continueGeneration Then
                                            keepRunning = False
                                        End If
                                        keepRunningLocal = False
                                        Return
                                    End If

                                    Dim qgisSlotTile As Integer = -1
                                    If AcquireQgisSlot(Tile, qgisSlotTile) Then
                                        Try
                                            Dim workerQgisDir = PrepareIsolatedQgisWorkspace(qgisSlotTile)
                                            QgisBatchExport(Tile.TileName, workerQgisDir)
                                            QgisGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo, qgisSlotTile)
                                        Finally
                                            ReleaseQgisSlot(qgisSlotTile)
                                        End Try
                                    End If
                                End If

                                While pause = True
                                    Tile.Comment = "Pause"
                                    WriteLog(Tile.Comment, Tile.TileName)
                                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                                    Threading.Thread.Sleep(10000)
                                End While

                                If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 AndAlso Not HasOfflineHqHeightmap() Then

                                    While pause = True
                                        Tile.Comment = "Pause"
                                        WriteLog(Tile.Comment, Tile.TileName)
                                        LatestMessage = Tile.TileName & ": " & Tile.Comment
                                        Threading.Thread.Sleep(10000)
                                    End While

                                    If keepRunning And keepRunningLocal Then
                                        TartoolBatchExport(Tile.TileName)
                                        TartoolGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                    End If

                                End If

                                While pause = True
                                    Tile.Comment = "Pause"
                                    WriteLog(Tile.Comment, Tile.TileName)
                                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                                    Threading.Thread.Sleep(10000)
                                End While

                                If keepRunning And keepRunningLocal AndAlso Not gdalBatchCompletedTiles.ContainsKey(Tile.TileName) Then
                                    If IsResuming AndAlso AreTileGdalHeightmapsReady(Tile.TileName) Then
                                        Tile.GenerationProgress = 60
                                        WriteLog("Resuming: reusing existing GDAL heightmap", Tile.TileName)
                                    Else
                                        GdalBatchExport(Tile.TileName)
                                        If HasOfflineHqHeightmap() Then
                                            If AcquireSemaphoreWithWait(gdalHqSemaphore, Tile, "Waiting for heightmap disk read") Then
                                                Try
                                                    If keepRunning And keepRunningLocal Then
                                                        GdalGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                                    End If
                                                Finally
                                                    gdalHqSemaphore.Release()
                                                End Try
                                            End If
                                        Else
                                            GdalGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                        End If
                                    End If
                                End If

                                If keepRunning And keepRunningLocal And Not My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\image_exports\{Tile.TileName}\heightmap\{Tile.TileName}_exported.png") Then
                                    Tile.Comment = "Error " & Tile.TileName & " Heightmap Not found"
                                    WriteLog(Tile.Comment, Tile.TileName)
                                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                                    If Not ClassWorker.MyTilesSettings.continueGeneration Then
                                        keepRunning = False
                                    End If
                                    keepRunningLocal = False
                                    Return
                                End If

                                While pause = True
                                    Tile.Comment = "Pause"
                                    WriteLog(Tile.Comment, Tile.TileName)
                                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                                    Threading.Thread.Sleep(10000)
                                End While

                                If keepRunning And keepRunningLocal Then
                                    ImageMagickBatchExport(Tile.TileName)
                                    ImageMagickGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                End If

                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If keepRunning And keepRunningLocal And Not My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\image_exports\{Tile.TileName}\{Tile.TileName}_terrain_reduced_colors.png") Then
                                Tile.Comment = "Error " & Tile.TileName & "_terrain_reduced_colors.png Not found"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                                    keepRunning = False
                                End If
                                keepRunningLocal = False
                                Return
                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            Dim Foldername As String = ""
                            If ClassWorker.MySelection.SpawnTile = Tile.TileName Then
                                Foldername = ClassWorker.MyWorldSettings.WorldName
                            Else
                                Foldername = Tile.TileName
                            End If

                            If keepRunning And keepRunningLocal Then
                                If wpBatchCompletedTiles.ContainsKey(Tile.TileName) Then
                                    Tile.GenerationProgress = 90
                                ElseIf IsResuming AndAlso IsTileWorldPainterExportReady(Foldername) Then
                                    Tile.GenerationProgress = 90
                                    WriteLog("Resuming: reusing existing WorldPainter export", Tile.TileName)
                                ElseIf AcquireSemaphoreWithWait(worldPainterSemaphore, Tile, "Waiting for WorldPainter") Then
                                    Try
                                        CleanIncompleteWorldPainterExport(Foldername)
                                        WpScriptBatchExport(Tile.TileName, False)
                                        WpScriptGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)

                                        If Not IsTileWorldPainterExportReady(Foldername) Then
                                            CleanIncompleteWorldPainterExport(Foldername)
                                            currentParallelProcessInfo.CreateNoWindow = False
                                            currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Minimized
                                            currentParallelProcessInfo.UseShellExecute = True
                                            WpScriptBatchExport(Tile.TileName, True)
                                            WpScriptDebugGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                            If ClassWorker.MyTilesSettings.cmdVisibility = False Then
                                                currentParallelProcessInfo.CreateNoWindow = True
                                                currentParallelProcessInfo.WindowStyle = ProcessWindowStyle.Hidden
                                                currentParallelProcessInfo.UseShellExecute = False
                                            End If
                                        End If
                                    Finally
                                        worldPainterSemaphore.Release()
                                    End Try
                                End If
                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If keepRunning And keepRunningLocal And Not IsTileWorldPainterExportReady(Foldername) Then
                                Tile.Comment = "Error " & Tile.TileName & " WorldPainter export (.mca/level.dat) incomplete or not found"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                                    keepRunning = False
                                End If
                                keepRunningLocal = False
                                Return
                            End If

                            While pause = True
                                Tile.Comment = "Pause"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                                Threading.Thread.Sleep(10000)
                            End While

                            If Not ClassWorker.MyTilesSettings.PathToMinutor = "" And ClassWorker.MyTilesSettings.minutor = True Then
                                If keepRunning And keepRunningLocal Then
                                    MinutorRenderExort(Tile.TileName)
                                    MinutorGeneration(Tile, keepRunningLocal, currentParallelProcess, currentParallelProcessInfo)
                                End If
                            End If

                            If keepRunning And keepRunningLocal Then
                                CleanupBatchExport(Tile.TileName)
                                CleanupGeneration(Tile, currentParallelProcess, currentParallelProcessInfo)
                                RefreshPreview = Tile.TileName
                            End If

                            If keepRunning And keepRunningLocal Then
                                SyncLock stateSaveLock
                                    tilesReady += 1
                                End SyncLock
                                MarkTileCompletedInState(Tile.TileName)
                                Tile.GenerationProgress = 100
                                CalculateDuration()
                                Tile.Comment = "Finished"
                                WriteLog(Tile.Comment, Tile.TileName)
                                LatestMessage = Tile.TileName & ": " & Tile.Comment
                            End If

                        Catch ex As Exception
                            Tile.Comment = ex.Message
                            WriteLog(Tile.Comment, Tile.TileName)
                            LatestMessage = Tile.TileName & ": " & Tile.Comment
                        End Try

                    End If

                End If

            End Sub)

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Combining" Then
                    LatestTile = Tile.TileName
                    CombineBatchExport()
                    CombineGeneration(Tile, currentProcess, currentProcessInfo)
                    If Not ClassWorker.MyTilesSettings.PathToMinutor = "" And ClassWorker.MyTilesSettings.minutor = True Then
                        MinutorFinalRenderExort(Tile.TileName)
                        MinutorFinalGeneration(Tile, currentProcess, currentProcessInfo)
                    End If
                    Tile.GenerationProgress = 100
                    Tile.Comment = "Finished"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                End If
            Next
        End If

        If keepRunning Then
            For Each Tile In MyGeneration
                If Tile.TileName = "Cleanup" Then
                    LatestTile = Tile.TileName
                    CleanupFinalBatchExport()
                    CleanUpFinalGeneration(Tile, currentProcess, currentProcessInfo)
                    Tile.GenerationProgress = 100
                    Tile.Comment = "Finished"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                    Finished()
                End If
            Next
        End If

    End Sub

    Private Sub SaveCurrentState()
        ClassWorker.SaveUnfinishedState(customSelection:=pendingSelection)
    End Sub


#Region "Generate World"

    Public Sub OsmbatGenerationPrepare(ByRef Tile As Generation, ByRef currentProcess As Process, ByRef currentProcessInfo As ProcessStartInfo)

        CalculateDuration()

        Dim filesList As New List(Of String) From {
            ClassWorker.MyTilesSettings.PathToQGISProject & "\MinecraftEarthTiles.qgz",
            ClassWorker.MyTilesSettings.PathToScriptsFolder & "\osmconvert.exe",
            ClassWorker.MyTilesSettings.PathToScriptsFolder & "\osmfilter.exe",
            ClassWorker.MyTilesSettings.PathToQGISProject & "\empty.osm"
        }
        If ClassWorker.MyWorldSettings.bathymetry Then
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectBathymetryAddon}\TifFiles\bathymetry.tif")
        End If

        If ClassWorker.MyWorldSettings.TerrainSource = "High Quality Offline Terrain (Addon)" Then
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.A1.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.A2.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.A3.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.A4.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.B1.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.B2.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.B3.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.B4.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.C1.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.C2.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.C3.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.C4.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.D1.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.D2.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.D3.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.D4.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.E1.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.E2.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.E3.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.E4.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.F1.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.F2.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.F3.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.F4.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.G1.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.G2.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.G3.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.G4.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.H1.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.H2.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.H3.tif")
            filesList.Add($"{ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}\TifFiles\terrain\TrueMarble.250m.21600x21600.H4.tif")
        End If

        For Each myFile In filesList
            If Not My.Computer.FileSystem.FileExists($"{myFile}") Then
                Tile.Comment = $"Error '{myFile}' not found"
                WriteLog(Tile.Comment)
                LatestMessage = Tile.TileName & ": " & Tile.Comment
                keepRunning = False
            End If
        Next

        If keepRunning Then

            If ClassWorker.MyTilesSettings.reUseOsmFiles = True Or ClassWorker.MyTilesSettings.reUseImageFiles = True Or (IsResuming AndAlso (FilteredOsmExists() OrElse (ClassWorker.MyWorldSettings.generateFullEarth AndAlso IsFullEarthOsmAllReady()))) Then

                Tile.GenerationProgress = 100
                tilesReady += 1
                CalculateDuration()
                Tile.Comment = "Skipped"
                WriteLog(Tile.Comment)
                LatestMessage = Tile.TileName & ": " & Tile.Comment

            ElseIf (ClassWorker.MyTilesSettings.reUsePbfFile = False And ClassWorker.MyWorldSettings.geofabrik = True) Or (ClassWorker.MyTilesSettings.reUsePbfFile = True And ClassWorker.MyWorldSettings.geofabrik = True And Not FilteredOsmExists()) Then

                If Not My.Computer.FileSystem.FileExists($"{ClassWorker.MyWorldSettings.PathToPBF}") Then
                    Tile.Comment = "Error: *.pbf file Not found"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                    keepRunning = False
                End If

                While pause = True
                    Tile.Comment = "Pause"
                    WriteLog(Tile.Comment)
                    LatestMessage = Tile.TileName & ": " & Tile.Comment
                    Threading.Thread.Sleep(10000)
                End While

                If keepRunning Then

                    OsmbatExportPrepare()
                    If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\1-log-osmconvert.bat") Then
                        currentProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\1-log-osmconvert.bat"
                        currentProcess = Process.Start(currentProcessInfo)
                        Tile.Comment = "Converting OSM data"
                        WriteLog(Tile.Comment)
                        LatestMessage = Tile.TileName & ": " & Tile.Comment
                        processList.Add(currentProcess)
                        currentProcess.WaitForExit()
                        processList.Remove(currentProcess)
                        currentProcess.Close()
                        Tile.GenerationProgress = 100
                        tilesReady += 1
                        CalculateDuration()
                        Tile.Comment = "Finished"
                        WriteLog(Tile.Comment)
                        LatestMessage = Tile.TileName & ": " & Tile.Comment
                    Else
                        Tile.GenerationProgress = 100
                        Tile.Comment = "1-osmconvert.bat Not found"
                        WriteLog(Tile.Comment)
                        LatestMessage = Tile.TileName & ": " & Tile.Comment
                    End If

                    If Not FilteredOsmExists() Then
                        Tile.Comment = "Error Could Not create filtered OSM file (output.osm.pbf / output.o5m)"
                        WriteLog(Tile.Comment)
                        LatestMessage = Tile.TileName & ": " & Tile.Comment
                        keepRunning = False
                    End If

                End If

            Else

                Tile.GenerationProgress = 100
                tilesReady += 1
                CalculateDuration()
                Tile.Comment = "Skipped"
                WriteLog(Tile.Comment)
                LatestMessage = Tile.TileName & ": " & Tile.Comment

            End If

        End If
    End Sub

    Public Sub OsmbatGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If ClassWorker.MyWorldSettings.geofabrik = True Then
            If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\1-log-osmconvert.bat") Then
                Tile.Comment = "Converting OSM data"
                WriteLog(Tile.Comment, Tile.TileName)
                LatestMessage = Tile.TileName & ": " & Tile.Comment
                currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\1-log-osmconvert.bat"
                currentParallelProcess = Process.Start(currentParallelProcessInfo)
                processList.Add(currentParallelProcess)
                currentParallelProcess.WaitForExit()
                processList.Remove(currentParallelProcess)
                currentParallelProcess.Close()
                Tile.GenerationProgress = 15
            Else
                Tile.GenerationProgress = 15
                Tile.Comment = Tile.TileName & "\1-osmconvert.bat Not found"
                WriteLog(Tile.Comment, Tile.TileName)
                LatestMessage = Tile.TileName & ": " & Tile.Comment
                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                    keepRunning = False
                End If
                keepRunningLocal = False
            End If
        Else
            If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\1-osmconvert.bat") Then
                Tile.Comment = "Converting OSM data"
                WriteLog(Tile.Comment, Tile.TileName)
                LatestMessage = Tile.TileName & ": " & Tile.Comment
                currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\1-osmconvert.bat"
                currentParallelProcess = Process.Start(currentParallelProcessInfo)
                processList.Add(currentParallelProcess)
                currentParallelProcess.WaitForExit()
                processList.Remove(currentParallelProcess)
                currentParallelProcess.Close()
                Tile.GenerationProgress = 15
            Else
                Tile.GenerationProgress = 15
                Tile.Comment = Tile.TileName & "\1-osmconvert.bat Not found"
                WriteLog(Tile.Comment, Tile.TileName)
                LatestMessage = Tile.TileName & ": " & Tile.Comment
                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                    keepRunning = False
                End If
                keepRunningLocal = False
            End If
        End If
    End Sub

    Public Sub QgisRepairGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\2-1-log-qgis.bat") Then

            Tile.Comment = "Repairing OSM With QGIS"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\2-1-log-qgis.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            If My.Computer.FileSystem.FileExists($"{Environment.SpecialFolder.ApplicationData}\EarthTilesPythonError") Then
                Tile.GenerationProgress = 30
                Tile.Comment = "Error In the python environment"
                WriteLog(Tile.Comment, Tile.TileName)
                LatestMessage = Tile.TileName & ": " & Tile.Comment
                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                    keepRunning = False
                End If
                keepRunningLocal = False
                System.IO.File.Delete($"{Environment.SpecialFolder.ApplicationData}\EarthTilesPythonError")
            End If
            Tile.GenerationProgress = 33
        Else
            Tile.GenerationProgress = 33
            Tile.Comment = Tile.TileName & "\2-1-qgis.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If
    End Sub

    Public Sub QgisGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo, Optional workerSlot As Integer = -1)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\2-2-log-qgis.bat") Then

            Tile.Comment = If(workerSlot >= 0, $"Creating images With QGIS (worker {workerSlot + 1})", "Creating images With QGIS")
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\2-2-log-qgis.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            If My.Computer.FileSystem.FileExists($"{Environment.SpecialFolder.ApplicationData}\EarthTilesPythonError") Then
                Tile.GenerationProgress = 30
                Tile.Comment = "Error In the python environment"
                WriteLog(Tile.Comment, Tile.TileName)
                LatestMessage = Tile.TileName & ": " & Tile.Comment
                If Not ClassWorker.MyTilesSettings.continueGeneration Then
                    keepRunning = False
                End If
                keepRunningLocal = False
                System.IO.File.Delete($"{Environment.SpecialFolder.ApplicationData}\EarthTilesPythonError")
            End If
            Tile.GenerationProgress = 30
        Else
            Tile.GenerationProgress = 30
            Tile.Comment = Tile.TileName & "\2-qgis.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If

        If Directory.Exists(Path.GetTempPath) Then
            For Each _file As String In Directory.GetFiles(Path.GetTempPath, "*QGIS*")
                Try
                    System.IO.File.Delete($"{_file}")
                Catch ex As Exception
                    WriteLog(ex.Message)
                End Try
            Next
        End If

        If Directory.Exists(Path.GetTempPath) Then
            For Each _file As String In Directory.GetFiles(Path.GetTempPath, "*osm*")
                Try
                    System.IO.File.Delete($"{_file}")
                Catch ex As Exception
                    WriteLog(ex.Message)
                End Try
            Next
        End If

        'Try
        'My.Computer.FileSystem.WriteAllText(ClassWorker.MyTilesSettings.PathToQGIS}\apps\qgis\python\qgis\utils.py", My.Resources.utils_orig, False)
        'Catch ex As Exception 
        'WriteLog(ex.Message)
        '
        'End Try
    End Sub

    Public Sub TartoolGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\3-log-tartool.bat") Then
            Tile.Comment = "Downloading heightmap"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\3-log-tartool.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            Tile.GenerationProgress = 45
        Else
            Tile.GenerationProgress = 45
            Tile.Comment = Tile.TileName & "\3-tartool.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If
    End Sub

    Public Sub GdalGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\4-log-gdal.bat") Then
            Tile.Comment = "Processing heightmap"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\4-log-gdal.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            Tile.GenerationProgress = 60
        Else
            Tile.GenerationProgress = 60
            Tile.Comment = Tile.TileName & "\4-gdal.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If
    End Sub

    Public Sub ImageMagickGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\5-log-magick.bat") Then
            Tile.Comment = "Processing images"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\5-log-magick.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            Tile.GenerationProgress = 75
        Else
            Tile.GenerationProgress = 75
            Tile.Comment = Tile.TileName & "\5-magick.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If
    End Sub

    Public Sub WpScriptGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\6-log-wpscript.bat") Then
            Tile.Comment = "Creating world With WorldPainter"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\6-log-wpscript.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            Tile.GenerationProgress = 90
        Else
            Tile.GenerationProgress = 90
            Tile.Comment = Tile.TileName & "\6-wpscript.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If
    End Sub

    Public Sub WpScriptDebugGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\6-wpscript-debug.bat") Then
            Tile.Comment = "Debugging WorldPainter - Check the CMD output"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\6-wpscript-debug.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            Tile.GenerationProgress = 90
        Else
            Tile.GenerationProgress = 90
            Tile.Comment = Tile.TileName & "\6-wpscript-debug.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If
    End Sub

    Public Sub VoidScriptGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\6-log-voidscript.bat") Then
            Tile.Comment = "Creating world With WorldPainter"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\6-log-voidscript.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            Tile.GenerationProgress = 100
            Tile.Comment = "Finished"
        Else
            Tile.GenerationProgress = 100
            Tile.Comment = Tile.TileName & "\6-voidscript.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If
    End Sub

    Private Function IsWorldRegionSpanTooLargeForMinutor(worldDir As String, ByRef spanDesc As String) As Boolean
        spanDesc = ""
        Try
            Dim regionDir As String = Path.Combine(worldDir, "region")
            If Not Directory.Exists(regionDir) Then Return False
            Dim minRx As Integer = Integer.MaxValue
            Dim maxRx As Integer = Integer.MinValue
            Dim minRz As Integer = Integer.MaxValue
            Dim maxRz As Integer = Integer.MinValue
            Dim count As Integer = 0
            For Each mcaFile In Directory.GetFiles(regionDir, "r.*.*.mca")
                Dim parts = Path.GetFileNameWithoutExtension(mcaFile).Split("."c)
                If parts.Length = 3 Then
                    Dim rx As Integer, rz As Integer
                    If Integer.TryParse(parts(1), rx) AndAlso Integer.TryParse(parts(2), rz) Then
                        If rx < minRx Then minRx = rx
                        If rx > maxRx Then maxRx = rx
                        If rz < minRz Then minRz = rz
                        If rz > maxRz Then maxRz = rz
                        count += 1
                    End If
                End If
            Next
            If count = 0 Then Return False
            Dim widthBlocks As Long = (CLng(maxRx) - CLng(minRx) + 1L) * 512L
            Dim heightBlocks As Long = (CLng(maxRz) - CLng(minRz) + 1L) * 512L
            spanDesc = $"{widthBlocks}x{heightBlocks}"
            ' 32-bit Minutor runs out of address space / hangs on sparse or huge > ~8192x8192 block canvases
            Return (widthBlocks * heightBlocks) > 67108864L
        Catch
            Return False
        End Try
    End Function

    Private Sub KillProcessTreeSafe(pid As Integer)
        Try
            Dim psi As New ProcessStartInfo("taskkill.exe", $"/T /F /PID {pid}") With {
                .CreateNoWindow = True,
                .WindowStyle = ProcessWindowStyle.Hidden,
                .UseShellExecute = False
            }
            Using p As Process = Process.Start(psi)
                p.WaitForExit(5000)
            End Using
        Catch
        End Try
    End Sub

    Public Sub MinutorGeneration(ByRef Tile As Generation, ByRef keepRunningLocal As Boolean, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\6-1-log-minutors.bat") Then
            Tile.Comment = "Creating Preview Image"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\6-1-log-minutors.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            If Not currentParallelProcess.WaitForExit(60000) Then
                KillProcessTreeSafe(currentParallelProcess.Id)
                WriteLog("Minutor preview timed out after 60s — skipping tile preview.", Tile.TileName)
            End If
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            Tile.GenerationProgress = 95
        Else
            Tile.GenerationProgress = 95
            Tile.Comment = Tile.TileName & "\6-1-minutors.bat Not found"
            WriteLog(Tile.Comment, Tile.TileName)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            If Not ClassWorker.MyTilesSettings.continueGeneration Then
                keepRunning = False
            End If
            keepRunningLocal = False
        End If
    End Sub

    Public Sub CleanupGeneration(ByRef Tile As Generation, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile.TileName}\8-log-cleanup.bat") Then
            Tile.Comment = "Cleaning up my mess"
            WriteLog(Tile.Comment)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\" & Tile.TileName & "\8-log-cleanup.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            currentParallelProcess.WaitForExit()
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
        End If
    End Sub

    Public Sub CombineGeneration(ByRef Tile As Generation, ByRef currentProcess As Process, ByRef currentProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\7-log-combine.bat") Then
            Tile.Comment = "Combining world"
            WriteLog(Tile.Comment)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\7-log-combine.bat"
            currentProcess = Process.Start(currentProcessInfo)
            processList.Add(currentProcess)
            currentProcess.WaitForExit()
            processList.Remove(currentProcess)
            currentProcess.Close()
            Tile.GenerationProgress = 50
            tilesReady += 1
            CalculateDuration()
        Else
            Tile.GenerationProgress = 90
            Tile.Comment = "7-combine.bat Not found"
            WriteLog(Tile.Comment)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            keepRunning = False
        End If
    End Sub

    Public Sub MinutorFinalGeneration(ByRef Tile As Generation, ByRef currentParallelProcess As Process, ByRef currentParallelProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\7-1-log-minutors.bat") Then
            Dim exportPath As String = If(String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToExport), ClassWorker.MyTilesSettings.PathToScriptsFolder, ClassWorker.MyTilesSettings.PathToExport)
            Dim worldDir As String = Path.Combine(exportPath, ClassWorker.MyWorldSettings.WorldName)
            Dim spanDesc As String = ""
            If IsWorldRegionSpanTooLargeForMinutor(worldDir, spanDesc) Then
                WriteLog($"Skipping full-world Minutor preview ({spanDesc} blocks exceeds 32-bit Minutor limit; check old .mca files in region folder).")
                Tile.GenerationProgress = 100
                Return
            End If

            Tile.Comment = "Creating Preview Image"
            WriteLog(Tile.Comment)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentParallelProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\batchfiles\7-1-log-minutors.bat"
            currentParallelProcess = Process.Start(currentParallelProcessInfo)
            processList.Add(currentParallelProcess)
            If Not currentParallelProcess.WaitForExit(90000) Then
                KillProcessTreeSafe(currentParallelProcess.Id)
                WriteLog("Minutor final preview timed out after 90s — skipping preview image.")
            End If
            processList.Remove(currentParallelProcess)
            currentParallelProcess.Close()
            Tile.GenerationProgress = 100
        Else
            Tile.GenerationProgress = 90
            Tile.Comment = Tile.TileName & "\7-1-minutors.bat Not found"
            WriteLog(Tile.Comment)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            keepRunning = False
        End If
    End Sub

    Public Sub CleanUpFinalGeneration(ByRef Tile As Generation, ByRef currentProcess As Process, ByRef currentProcessInfo As ProcessStartInfo)

        If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\8-log-cleanup.bat") Then
            Tile.Comment = "Cleaning up my mess"
            WriteLog(Tile.Comment)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            currentProcessInfo.FileName = ClassWorker.MyTilesSettings.PathToScriptsFolder & "\8-log-cleanup.bat"
            currentProcess = Process.Start(currentProcessInfo)
            processList.Add(currentProcess)
            currentProcess.WaitForExit()
            processList.Remove(currentProcess)
            currentProcess.Close()
            CleanupQgisWorkers()
            Tile.GenerationProgress = 100
            tilesReady += 1
            CalculateDuration()
        Else
            Tile.GenerationProgress = 100
            Tile.Comment = "8-cleanup.bat Not found"
            WriteLog(Tile.Comment)
            LatestMessage = Tile.TileName & ": " & Tile.Comment
            keepRunning = False
        End If
    End Sub

    Public Sub Finished()
        ClassWorker.ClearUnfinishedGeneration()
        If ClassWorker.MyTilesSettings.alertAfterFinish Then
            Try
                Dim localMail As New MailAddress(ClassWorker.MyTilesSettings.alertMail)
                Dim Smtp_Server As New SmtpClient
                Dim e_mail As New MailMessage()
                Smtp_Server.UseDefaultCredentials = False
                Smtp_Server.Credentials = New Net.NetworkCredential("web132034p2", "M1n3Cr4ftT!l3s")
                Smtp_Server.Port = 25
                Smtp_Server.EnableSsl = True
                Smtp_Server.Host = "rex16.flatbooster.com"
                Smtp_Server.Timeout = 60000

                e_mail = New MailMessage()
                e_mail.From = New MailAddress("alert@earth.motfe.net", "Earth Tiles")
                e_mail.To.Add(localMail.Address)
                e_mail.Subject = $"Generation Of world ""{ClassWorker.MyWorldSettings.WorldName}"" complete"
                e_mail.IsBodyHtml = False

                Dim minutesDoneDiff As Double = DateDiff(DateInterval.Minute, DateTime.Now, startTime)
                Dim hoursDone As Int32 = CType(Fix(Math.Abs(minutesDoneDiff) / 60), Int32)
                Dim minutesDone As Int32 = CType(Math.Abs(minutesDoneDiff) Mod 60, Int32)

                e_mail.Body = $"The generation took ""{hoursDone} h And {minutesDone} min"" In total.
                        {vbNewLine}The message was sent from ""{Environment.MachineName}"" using the windows account ""{UserPrincipal.Current.Name} ({UserPrincipal.Current.EmailAddress})"".
                        {vbNewLine}This message was generated automatically using the Earth Tiles Software.
                        {vbNewLine}Please don't reply to this address."

                Smtp_Server.Send(e_mail)
            Catch ex As Exception
                WriteLog(ex.Message)
                MsgBox(ex.Message)
            End Try
        End If
        keepRunning = False
        GenerationComplete = True
    End Sub

#End Region

#Region "Create Batch Files"

    Public Sub OsmbatExportPrepare()
        Try
            CreateFilesAndFolders()

            Dim ScriptBatchFile As StreamWriter

            If ClassWorker.MyWorldSettings.geofabrik = True Then
                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\1-log-osmconvert.bat", False, System.Text.Encoding.ASCII)
                ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
                ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\1-osmconvert.bat"" > ""%PathToScriptsFolder%\logs\log-general.txt""")
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\1-osmconvert.bat", False, System.Text.Encoding.ASCII)
                WriteTilesVariablesToBatch(ScriptBatchFile, "Convert pbf")
                WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.OsmbatGenerationPrepare, "Before")

                ScriptBatchFile.WriteLine($"if Not exist ""%PathToTempOSM%\osm"" mkdir ""%PathToTempOSM%\osm""")
                ScriptBatchFile.WriteLine($"if Not exist ""%PathToScriptsFolder%\image_exports"" mkdir ""%PathToScriptsFolder%\image_exports""")

                Dim osmiumExe As String = ResolveOsmiumPath()
                If Not String.IsNullOrEmpty(osmiumExe) Then
                    ' Fast multi-threaded PBF filtering via osmium-tool (avoids giant unfiltered.o5m)
                    Dim bboxCoords As String = ComputeSelectionBboxCoords()
                    Dim globalTags As String = BuildOsmiumGlobalTags()
                    If Not String.IsNullOrEmpty(bboxCoords) Then
                        ScriptBatchFile.WriteLine($"""{osmiumExe}"" extract -b {bboxCoords} --strategy=complete_ways --overwrite -o ""%PathToTempOSM%\osm\cropped.osm.pbf"" ""%PathToPBF%""")
                        ScriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""%PathToTempOSM%\osm\output.osm.pbf"" ""%PathToTempOSM%\osm\cropped.osm.pbf"" {globalTags}")
                        ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\cropped.osm.pbf""")
                    Else
                        ScriptBatchFile.WriteLine($"""{osmiumExe}"" tags-filter --overwrite -o ""%PathToTempOSM%\osm\output.osm.pbf"" ""%PathToPBF%"" {globalTags}")
                    End If

                    If ClassWorker.MyWorldSettings.generateFullEarth Then
                        ScriptBatchFile.WriteLine($"if Not exist ""%PathToTempOSM%\osm\all"" mkdir ""%PathToTempOSM%\osm\all""")
                        WriteOsmiumLayerFilters(ScriptBatchFile, osmiumExe, "%PathToTempOSM%\osm\output.osm.pbf", "%PathToTempOSM%\osm\all")
                        WriteOsmAllRepairAndIndexBatch(ScriptBatchFile)
                    End If
                Else
                    Dim bboxArg As String = ComputeSelectionBboxArg()
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmconvert.exe"" ""%PathToPBF%""{bboxArg} -o=""%PathToTempOSM%\osm\unfiltered.o5m""")

                Dim filter As String = "natural=glacier Or natural=volcano Or natural=beach Or landuse=grass Or natural=grassland Or natural=fell Or natural=heath Or natural=scrub Or landuse=forest Or landuse=bare_rock Or natural=scree Or natural=shingle Or natural=wetland"

                If ClassWorker.MyWorldSettings.waterBodies = "All" Then
                    filter &= " Or water=lake Or water=reservoir Or natural=water Or landuse=reservoir"
                End If

                If ClassWorker.MyWorldSettings.highways Then
                    filter &= " Or highway=motorway Or highway=trunk"
                End If

                If ClassWorker.MyWorldSettings.streets Then
                    filter &= " Or highway=primary Or highway=secondary Or highway=tertiary"
                End If

                If ClassWorker.MyWorldSettings.small_streets Then
                    filter &= " Or highway=residential"
                End If

                If ClassWorker.MyWorldSettings.riversBoolean And Not (ClassWorker.MyWorldSettings.rivers = "Major" Or ClassWorker.MyWorldSettings.rivers = "Major + Minor") Then
                    filter &= " Or waterway=river Or waterway=canal Or water=river Or waterway=riverbank"
                End If

                If ClassWorker.MyWorldSettings.streams Then
                    filter &= " Or waterway=river Or water=river Or waterway=stream"
                End If

                If ClassWorker.MyWorldSettings.farms Then
                    filter &= " Or landuse=farmland Or landuse=vineyard"
                End If

                If ClassWorker.MyWorldSettings.meadows Then
                    filter &= " Or landuse=meadow"
                End If

                If ClassWorker.MyWorldSettings.quarrys Then
                    filter &= " Or landuse=quarry"
                End If

                If ClassWorker.MyWorldSettings.aerodrome Then
                    If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 And CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int16) >= 1024 Then
                        filter &= " Or aeroway=aerodrome And iata="
                    Else
                        filter &= " Or aeroway=launchpad"
                    End If
                End If

                If ClassWorker.MyWorldSettings.buildings Then
                    filter &= " Or landuse=commercial Or landuse=construction Or landuse=industrial Or landuse=residential Or landuse=retail"
                End If

                If ClassWorker.MyWorldSettings.bordersBoolean = True And ClassWorker.MyWorldSettings.borders = "Current" Then
                    filter &= " Or boundary=administrative And admin_level=2"
                End If

                If ClassWorker.MyWorldSettings.stateBorders = True Then
                    filter &= " Or boundary=administrative And admin_level=3 Or boundary=administrative And admin_level=4"
                End If

                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\unfiltered.o5m"" --verbose --keep=""{filter}"" -o=""%PathToTempOSM%\osm\output.o5m""")
                ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\unfiltered.o5m""")

                If ClassWorker.MyWorldSettings.generateFullEarth Then

                    ScriptBatchFile.WriteLine($"if Not exist ""%PathToTempOSM%\osm\all"" mkdir ""%PathToTempOSM%\osm\all""")

                    'OSM CONVERT

                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmconvert.exe""  ""%PathToTempOSM%\osm\output.o5m"" -o=""%PathToTempOSM%\osm\all\output.osm"" --drop-version --verbose")

                    If ClassWorker.MyWorldSettings.highways Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe""  ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""highway=motorway OR highway=trunk"" -o=""%PathToTempOSM%\osm\all\highway.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\highway.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.streets Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe""  ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""highway=primary OR highway=secondary"" -o=""%PathToTempOSM%\osm\all\big_road.osm""")
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe""  ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""highway=tertiary"" -o=""%PathToTempOSM%\osm\all\middle_road.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\big_road.osm*""")
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\middle_road.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.small_streets Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""highway=residential"" -o=""%PathToTempOSM%\osm\all\small_road.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\small_road.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.waterBodies = "All" Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""water=lake OR water=reservoir OR natural=water OR landuse=reservoir"" -o=""%PathToTempOSM%\osm\all\water.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\water.osm*""")
                    End If

                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""natural=wetland"" -o=""%PathToTempOSM%\osm\all\wetland.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""natural=wetland AND wetland=swamp"" -o=""%PathToTempOSM%\osm\all\swamp.osm""")

                    If ClassWorker.MyWorldSettings.riversBoolean And Not (ClassWorker.MyWorldSettings.rivers = "Major" Or ClassWorker.MyWorldSettings.rivers = "Major + Minor") Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""waterway=river OR water=river OR waterway=riverbank OR waterway=canal"" -o=""%PathToTempOSM%\osm\all\river.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\river.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.streams Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""waterway=river OR water=river OR waterway=stream"" -o=""%PathToTempOSM%\osm\all\stream.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\stream.osm*""")
                    End If

                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""natural=glacier"" -o=""%PathToTempOSM%\osm\all\glacier.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""natural=volcano AND volcano:status=active"" -o=""%PathToTempOSM%\osm\all\volcano.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""natural=beach"" -o=""%PathToTempOSM%\osm\all\beach.osm""")

                    If ClassWorker.MyWorldSettings.forests Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""landuse=forest"" -o=""%PathToTempOSM%\osm\all\forest.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\forest.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.farms Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""landuse=farmland"" -o=""%PathToTempOSM%\osm\all\farmland.osm""")
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""landuse=vineyard"" -o=""%PathToTempOSM%\osm\all\vineyard.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\farmland.osm*""")
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\vineyard.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.meadows Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""landuse=meadow"" -o=""%PathToTempOSM%\osm\all\meadow.osm""")
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""landuse=grass OR natural=grassland OR natural=fell OR natural=heath OR natural=scrub"" -o=""%PathToTempOSM%\osm\all\grass.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\meadow.osm*""")
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\grass.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.quarrys Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""landuse=quarry"" -o=""%PathToTempOSM%\osm\all\quarry.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\quarry.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.aerodrome Then
                        If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 And CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int16) >= 1024 Then
                            ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""aeroway=aerodrome AND iata="" -o=""%PathToTempOSM%\osm\all\aerodrome.osm""")
                        Else
                            ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""aeroway=launchpad"" -o=""%PathToTempOSM%\osm\all\aerodrome.osm""")
                        End If
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\aerodrome.osm*""")
                    End If

                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""landuse=bare_rock OR natural=scree OR natural=shingle"" -o=""%PathToTempOSM%\osm\all\bare_rock.osm""")
                    If ClassWorker.MyWorldSettings.buildings Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""landuse=commercial OR landuse=construction OR landuse=industrial OR landuse=residential OR landuse=retail"" -o=""%PathToTempOSM%\osm\all\urban.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\urban.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.bordersBoolean = True And ClassWorker.MyWorldSettings.borders = "Current" Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""boundary=administrative AND admin_level=2"" --drop=""natural=coastline OR admin_level=3 OR admin_level=4 OR admin_level=5 OR admin_level=6 OR admin_level=7 OR admin_level=8 OR admin_level=9 OR admin_level=10 OR admin_level=11"" -o=""%PathToTempOSM%\osm\all\border.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\border.osm*""")
                    End If

                    If ClassWorker.MyWorldSettings.stateBorders = True Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\all\output.osm"" --verbose --keep=""boundary=administrative AND admin_level=3 OR boundary=administrative AND admin_level=4"" --drop=""natural=coastline OR admin_level=2 OR admin_level=5 OR admin_level=6 OR admin_level=7 OR admin_level=8 OR admin_level=9 OR admin_level=10 OR admin_level=11"" -o=""%PathToTempOSM%\osm\all\stateborder.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\all\stateborder.osm*""")
                    End If

                    WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.OsmbatGeneration, "After")
                    ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\all\output.osm""")

                    'QGIS REPAIR + SPATIAL INDEXING
                    WriteOsmAllRepairAndIndexBatch(ScriptBatchFile)

                End If
                End If ' End Else (fallback osmconvert/osmfilter)

                If ClassWorker.MyTilesSettings.cmdPause Then
                    ScriptBatchFile.WriteLine($"PAUSE")
                End If
                ScriptBatchFile.Close()

            Else

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\1-log-osmconvert.bat", False, System.Text.Encoding.ASCII)
                ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
                ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\1-osmconvert.bat"" > ""%PathToScriptsFolder%\log.txt""")
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\1-osmconvert.bat", False, System.Text.Encoding.ASCII)
                WriteTilesVariablesToBatch(ScriptBatchFile, "Convert pbf")

                WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.OsmbatGenerationPrepare, "After")
                If ClassWorker.MyTilesSettings.cmdPause Then
                    ScriptBatchFile.WriteLine($"PAUSE")
                End If
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()

            End If

        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '1-osmconvert.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Private Sub WriteOsmAllRepairAndIndexBatch(ScriptBatchFile As StreamWriter)
        Dim osmDir As String = "%PathToTempOSM%\osm\all"
        If HasOgr2Ogr() Then
            ScriptBatchFile.WriteLine($"if exist ""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\o4w_env.bat"" call ""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\o4w_env.bat""")
            ScriptBatchFile.WriteLine("set GDAL_NUM_THREADS=1")
            ScriptBatchFile.WriteLine("set GDAL_CACHEMAX=512")
            ScriptBatchFile.WriteLine("set OGR_GEOMETRY_ACCEPT_UNCLOSED_RING=NO")
            Dim ogrExe As String = $"{ClassWorker.MyTilesSettings.PathToQGIS}\bin\ogr2ogr.exe"
            Dim ogrLayers As New List(Of Tuple(Of String, String, String)) From {
                Tuple.Create("urban", "urban", ""),
                Tuple.Create("broadleaved", "forest", "other_tags LIKE '%%\""leaf_type\""=>\""broadleaved\""%%'"),
                Tuple.Create("needleleaved", "forest", "other_tags LIKE '%%\""leaf_type\""=>\""needleleaved\""%%'"),
                Tuple.Create("mixedforest", "forest", ""),
                Tuple.Create("beach", "beach", ""),
                Tuple.Create("grass", "grass", ""),
                Tuple.Create("farmland", "farmland", ""),
                Tuple.Create("meadow", "meadow", ""),
                Tuple.Create("quarry", "quarry", ""),
                Tuple.Create("water", "water", "\""natural\"" = 'water'"),
                Tuple.Create("glacier", "glacier", ""),
                Tuple.Create("wetland", "wetland", ""),
                Tuple.Create("swamp", "swamp", "")
            }
            For Each layerSpec In ogrLayers
                Dim outName = layerSpec.Item1
                Dim srcName = layerSpec.Item2
                Dim whereClause = layerSpec.Item3
                Dim sql As String = If(String.IsNullOrEmpty(whereClause), "SELECT osm_id FROM multipolygons", $"SELECT osm_id FROM multipolygons WHERE {whereClause}")
                ScriptBatchFile.WriteLine($"if exist ""{osmDir}\{srcName}.osm"" ""{ogrExe}"" -overwrite -f ""ESRI Shapefile"" -lco SPATIAL_INDEX=YES ""{osmDir}\{outName}.shp"" ""{osmDir}\{srcName}.osm"" -sql ""{sql}"" -nln ""{outName}"" -makevalid -explodecollections -nlt MULTIPOLYGON")
            Next

            ' Also pre-index line/point .osm files (e.g. river.osm, road/border/stream .osm) into _idx_<stem>.shp + .qix
            For Each spec In GetOsmLinePointIndexSpecs()
                Dim stem As String = spec.Item1
                Dim sqlExpr As String = spec.Item2.Replace("%", "%%")
                Dim geomType As String = spec.Item3
                ScriptBatchFile.WriteLine($"if exist ""{osmDir}\{stem}.osm"" ""{ogrExe}"" -overwrite -f ""ESRI Shapefile"" -lco SPATIAL_INDEX=YES ""{osmDir}\_idx_{stem}.shp"" ""{osmDir}\{stem}.osm"" -sql ""{sqlExpr}"" -nlt {geomType}")
                ScriptBatchFile.WriteLine($"if exist ""{osmDir}\_idx_{stem}.dbf"" del ""{osmDir}\_idx_{stem}.dbf""")
            Next
        Else
            Dim pythonFile As StreamWriter = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\all_repair.py", False, System.Text.Encoding.ASCII)
            Dim PathReversedSlash = Replace(ClassWorker.MyTilesSettings.PathToTempOSM, "\", "/")
            pythonFile.WriteLine("try:" & Environment.NewLine &
                        vbTab & "import os" & Environment.NewLine &
                        vbTab & "from PyQt5.QtCore import *" & Environment.NewLine &
                        vbTab & "import processing" & Environment.NewLine)
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/urban.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/urban.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/forest.osm|layername=multipolygons|subset=\""other_tags\"" = \'\""leaf_type\""=>\""broadleaved\""\'','OUTPUT':'" & PathReversedSlash & "/osm/all/broadleaved.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/forest.osm|layername=multipolygons|subset=\""other_tags\"" = \'\""leaf_type\""=>\""needleleaved\""\'','OUTPUT':'" & PathReversedSlash & "/osm/all/needleleaved.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/forest.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/mixedforest.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/beach.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/beach.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/grass.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/grass.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/farmland.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/farmland.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/meadow.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/meadow.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/quarry.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/quarry.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/water.osm|layername=multipolygons|subset=\""natural\"" = \'water\'','OUTPUT':'" & PathReversedSlash & "/osm/all/water.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/glacier.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/glacier.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/wetland.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/wetland.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/all/swamp.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/all/swamp.shp'})")
            pythonFile.WriteLine(vbTab & "os.kill(os.getpid(), 9)")
            pythonFile.WriteLine("except:" & Environment.NewLine &
                        vbTab & "with open(os.path.join(os.getenv('APPDATA') + '/', 'EarthTilesPythonError'), 'w') as fp:" & Environment.NewLine &
                        vbTab & vbTab & "pass" & Environment.NewLine &
                        vbTab & "os.kill(os.getpid(), 9)" & Environment.NewLine)
            pythonFile.Close()

            Dim qgisExecutableName As String = GetQgisExecutableName()
            ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --code ""{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\all_repair.py""")
        End If

        For Each dbfName In {"urban", "broadleaved", "needleleaved", "mixedforest", "beach", "grass", "farmland", "meadow", "quarry", "water", "glacier", "wetland", "swamp"}
            ScriptBatchFile.WriteLine($"if exist ""{osmDir}\{dbfName}.dbf"" del ""{osmDir}\{dbfName}.dbf""")
        Next
        For Each osmName In {"urban", "forest", "beach", "grass", "farmland", "meadow", "quarry", "water", "glacier", "wetland", "swamp"}
            ScriptBatchFile.WriteLine($"if exist ""{osmDir}\{osmName}.osm"" del ""{osmDir}\{osmName}.osm""")
        Next
        ScriptBatchFile.WriteLine()
    End Sub

    Public Sub OsmbatBatchExport(Tile As String)
        Try

            CreateFilesAndFolders(Tile)

            Dim ScriptBatchFile As StreamWriter

            If ClassWorker.MyWorldSettings.geofabrik = True Then

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\1-log-osmconvert.bat", False, System.Text.Encoding.ASCII)
                ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
                ScriptBatchFile.WriteLine($"set Tile={Tile}")
                ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\1-osmconvert.bat"" > ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\1-osmconvert.bat", False, System.Text.Encoding.ASCII)
                WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
                WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.OsmbatGeneration, "Before")

                ScriptBatchFile.WriteLine($"if not exist ""%PathToTempOSM%\osm\%Tile%"" mkdir ""%PathToTempOSM%\osm\%Tile%""")

                Dim LatiDir = Tile.Substring(0, 1)
                Dim LatiNumber As Int32 = 0
                Int32.TryParse(Tile.Substring(1, 2), LatiNumber)
                Dim LongDir = Tile.Substring(3, 1)
                Dim LongNumber As Int32 = 0
                Int32.TryParse(Tile.Substring(4, 3), LongNumber)
                Dim borderW As Double = 0
                Dim borderS As Double = 0
                Dim borderE As Double = 0
                Dim borderN As Double = 0
                If LatiDir = "N" Then
                    borderS = LatiNumber - CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 1 - 0.01
                    borderN = LatiNumber + 1.01
                Else
                    borderS = (-1 * LatiNumber) - CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 1 - 0.01
                    borderN = (-1 * LatiNumber) + 1.01
                End If
                If LongDir = "E" Then
                    borderW = LongNumber - 0.01
                    borderE = LongNumber + CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 0.01
                Else
                    borderW = (-1 * LongNumber) - 0.01
                    borderE = (-1 * LongNumber) + CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 0.01
                End If

                If borderN > 90 Then
                    borderN = 90
                End If

                If borderS < -90 Then
                    borderS = -90
                End If

                If borderE > 180 Then
                    borderE = 180
                End If

                If borderW < -180 Then
                    borderW = -180
                End If

                Dim osmiumTileExe As String = ResolveOsmiumPath()
                If Not String.IsNullOrEmpty(osmiumTileExe) Then
                    Dim bboxStr As String = $"{borderW.ToString("##0.##", New CultureInfo("en-US"))},{borderS.ToString("#0.##", New CultureInfo("en-US"))},{borderE.ToString("##0.##", New CultureInfo("en-US"))},{borderN.ToString("#0.##", New CultureInfo("en-US"))}"
                    Dim filteredOsm As String = GetFilteredOsmFilePath()
                    ScriptBatchFile.WriteLine($"""{osmiumTileExe}"" extract -b {bboxStr} --strategy=complete_ways --overwrite -o ""%PathToTempOSM%\osm\%Tile%\output.osm.pbf"" ""{filteredOsm}""")
                    WriteOsmiumLayerFilters(ScriptBatchFile, osmiumTileExe, "%PathToTempOSM%\osm\%Tile%\output.osm.pbf", "%PathToTempOSM%\osm\%Tile%")
                    WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.OsmbatGeneration, "After")
                    ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\output.osm.pbf""")
                    If ClassWorker.MyTilesSettings.cmdPause Then
                        ScriptBatchFile.WriteLine($"PAUSE")
                    End If
                    ScriptBatchFile.WriteLine()
                    ScriptBatchFile.Close()
                    Return
                End If

                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmconvert.exe""  ""%PathToTempOSM%\osm\output.o5m"" -b={borderW.ToString("##0.##", New CultureInfo("en-US"))},{borderS.ToString("#0.##", New CultureInfo("en-US"))},{borderE.ToString("##0.##", New CultureInfo("en-US"))},{borderN.ToString("#0.##", New CultureInfo("en-US"))} -o=""%PathToTempOSM%\osm\%Tile%\output.osm"" --complete-ways --complete-multipolygons --complete-boundaries --drop-version --verbose")

                If ClassWorker.MyWorldSettings.highways Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe""  ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""highway=motorway OR highway=trunk"" -o=""%PathToTempOSM%\osm\%Tile%\highway.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\highway.osm*""")
                End If

                If ClassWorker.MyWorldSettings.streets Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe""  ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""highway=primary OR highway=secondary"" -o=""%PathToTempOSM%\osm\%Tile%\big_road.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe""  ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""highway=tertiary"" -o=""%PathToTempOSM%\osm\%Tile%\middle_road.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\big_road.osm*""")
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\middle_road.osm*""")
                End If

                If ClassWorker.MyWorldSettings.small_streets Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""highway=residential"" -o=""%PathToTempOSM%\osm\%Tile%\small_road.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\small_road.osm*""")
                End If

                If ClassWorker.MyWorldSettings.waterBodies = "All" Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""water=lake OR water=reservoir OR natural=water OR landuse=reservoir"" -o=""%PathToTempOSM%\osm\%Tile%\water.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\water.osm*""")
                End If

                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=wetland"" -o=""%PathToTempOSM%\osm\%Tile%\wetland.osm""")
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=wetland AND wetland=swamp"" -o=""%PathToTempOSM%\osm\%Tile%\swamp.osm""")

                If ClassWorker.MyWorldSettings.riversBoolean And Not (ClassWorker.MyWorldSettings.rivers = "Major" Or ClassWorker.MyWorldSettings.rivers = "Major + Minor") Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""waterway=river OR water=river OR waterway=riverbank OR waterway=canal"" -o=""%PathToTempOSM%\osm\%Tile%\river.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\river.osm*""")
                End If

                If ClassWorker.MyWorldSettings.streams Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""waterway=river OR water=river OR waterway=stream"" -o=""%PathToTempOSM%\osm\%Tile%\stream.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\stream.osm*""")
                End If

                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=glacier"" -o=""%PathToTempOSM%\osm\%Tile%\glacier.osm""")
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=volcano AND volcano:status=active"" -o=""%PathToTempOSM%\osm\%Tile%\volcano.osm""")
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=beach"" -o=""%PathToTempOSM%\osm\%Tile%\beach.osm""")

                If ClassWorker.MyWorldSettings.forests Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=forest"" -o=""%PathToTempOSM%\osm\%Tile%\forest.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\forest.osm*""")
                End If

                If ClassWorker.MyWorldSettings.farms Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=farmland"" -o=""%PathToTempOSM%\osm\%Tile%\farmland.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=vineyard"" -o=""%PathToTempOSM%\osm\%Tile%\vineyard.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\farmland.osm*""")
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\vineyard.osm*""")
                End If

                If ClassWorker.MyWorldSettings.meadows Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=meadow"" -o=""%PathToTempOSM%\osm\%Tile%\meadow.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=grass OR natural=grassland OR natural=fell OR natural=heath OR natural=scrub"" -o=""%PathToTempOSM%\osm\%Tile%\grass.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\meadow.osm*""")
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\grass.osm*""")
                End If

                If ClassWorker.MyWorldSettings.quarrys Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=quarry"" -o=""%PathToTempOSM%\osm\%Tile%\quarry.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\quarry.osm*""")
                End If

                If ClassWorker.MyWorldSettings.aerodrome Then
                    If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 And CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int16) >= 1024 Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""aeroway=aerodrome AND iata="" -o=""%PathToTempOSM%\osm\%Tile%\aerodrome.osm""")
                    Else
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""aeroway=launchpad"" -o=""%PathToTempOSM%\osm\%Tile%\aerodrome.osm""")
                    End If
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\aerodrome.osm*""")
                End If

                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=bare_rock OR natural=scree OR natural=shingle"" -o=""%PathToTempOSM%\osm\%Tile%\bare_rock.osm""")
                If ClassWorker.MyWorldSettings.buildings Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=commercial OR landuse=construction OR landuse=industrial OR landuse=residential OR landuse=retail"" -o=""%PathToTempOSM%\osm\%Tile%\urban.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\urban.osm*""")
                End If

                If ClassWorker.MyWorldSettings.bordersBoolean = True And ClassWorker.MyWorldSettings.borders = "Current" Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""boundary=administrative AND admin_level=2"" --drop=""natural=coastline OR admin_level=3 OR admin_level=4 OR admin_level=5 OR admin_level=6 OR admin_level=7 OR admin_level=8 OR admin_level=9 OR admin_level=10 OR admin_level=11"" -o=""%PathToTempOSM%\osm\%Tile%\border.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\border.osm*""")
                End If

                If ClassWorker.MyWorldSettings.stateBorders = True Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""boundary=administrative AND admin_level=3 OR boundary=administrative AND admin_level=4"" --drop=""natural=coastline OR admin_level=2 OR admin_level=5 OR admin_level=6 OR admin_level=7 OR admin_level=8 OR admin_level=9 OR admin_level=10 OR admin_level=11"" -o=""%PathToTempOSM%\osm\%Tile%\stateborder.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\stateborder.osm*""")
                End If

                WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.OsmbatGeneration, "After")
                ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\output.osm""")
                If ClassWorker.MyTilesSettings.cmdPause Then
                    ScriptBatchFile.WriteLine($"PAUSE")
                End If
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()

            Else

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\1-log-osmconvert.bat", False, System.Text.Encoding.ASCII)
                ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
                ScriptBatchFile.WriteLine($"set Tile={Tile}")
                ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\1-osmconvert.bat"" >> ""%PathToScriptsFolder%\batchfiles\%Tile%\log.txt""")
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()

                Dim LatiDir = Tile.Substring(0, 1)
                Dim LatiNumber As Int32 = 0
                Int32.TryParse(Tile.Substring(1, 2), LatiNumber)
                Dim LongDir = Tile.Substring(3, 1)
                Dim LongNumber As Int32 = 0
                Int32.TryParse(Tile.Substring(4, 3), LongNumber)
                Dim borderW As Double = 0
                Dim borderS As Double = 0
                Dim borderE As Double = 0
                Dim borderN As Double = 0
                If LatiDir = "N" Then
                    borderS = LatiNumber - CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 1 - 0.01
                    borderN = LatiNumber + 1.01
                Else
                    borderS = (-1 * LatiNumber) - CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 1 - 0.01
                    borderN = (-1 * LatiNumber) + 1.01
                End If
                If LongDir = "E" Then
                    borderW = LongNumber - 0.01
                    borderE = LongNumber + CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 0.01
                Else
                    borderW = (-1 * LongNumber) - 0.01
                    borderE = (-1 * LongNumber) + CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 0.01
                End If

                If borderN > 90 Then
                    borderN = 90
                End If

                If borderS < -90 Then
                    borderS = -90
                End If

                If borderE > 180 Then
                    borderE = 180
                End If

                If borderW < -180 Then
                    borderW = -180
                End If

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\1-osmconvert.bat", False, System.Text.Encoding.ASCII)
                WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
                ScriptBatchFile.WriteLine($"set overpassBorder={borderS.ToString("#0.##", New CultureInfo("en-US"))},{borderW.ToString("##0.##", New CultureInfo("en-US"))},{borderN.ToString("#0.##", New CultureInfo("en-US"))},{borderE.ToString("##0.##", New CultureInfo("en-US"))}")
                If Not ClassWorker.MyTilesSettings.Proxy = "" Then
                    ScriptBatchFile.WriteLine($"set http_proxy={ClassWorker.MyTilesSettings.Proxy}")
                End If

                WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.OsmbatGeneration, "Before")

                ScriptBatchFile.WriteLine($"if not exist ""%PathToTempOSM%\osm\%Tile%"" mkdir ""%PathToTempOSM%\osm\{Tile & Chr(34)}")

                ScriptBatchFile.WriteLine($": Download_{Tile}")
                ScriptBatchFile.WriteLine($"@echo on")

                Dim overpassURL As String = "http://overpass-api.de"
                If Not ClassWorker.MyWorldSettings.OverpassURL = "" Then
                    overpassURL = ClassWorker.MyWorldSettings.OverpassURL
                End If

                If ClassWorker.MyTilesSettings.warnOnOverpass Then

                    ScriptBatchFile.WriteLine("""%PathToScriptsFolder%\wget.exe"" -O ""%PathToTempOSM%\osm\" & Tile & "\output.osm"" """ & overpassURL & "/api/interpreter?data=[maxsize:2000000000];(node(%overpassBorder%);<;>;);out;""")
                    ScriptBatchFile.WriteLine("@echo off")
                    ScriptBatchFile.WriteLine("FOR /F  "" usebackq "" %%A IN ('" & ClassWorker.MyTilesSettings.PathToScriptsFolder & "\osm\" & Tile & "\output.osm') DO set size=%%~zA")
                    ScriptBatchFile.WriteLine("if %size% lss 500 (")
                    ScriptBatchFile.WriteLine("	goto :UserInputNeeded_" & Tile)
                    ScriptBatchFile.WriteLine(") else (")
                    ScriptBatchFile.WriteLine("	goto :Continue_" & Tile)
                    ScriptBatchFile.WriteLine(")")
                    ScriptBatchFile.WriteLine(":UserInputNeeded_" & Tile)
                    ScriptBatchFile.WriteLine("set /p E=OSM file seems incomplete. Do you want to re-download the file? [Y/N]:")
                    ScriptBatchFile.WriteLine("if /I '%E%'=='Y' goto :Download_" & Tile)
                    ScriptBatchFile.WriteLine("if /I '%E%'=='N' goto :Continue_" & Tile)
                    ScriptBatchFile.WriteLine(":Continue_" & Tile)
                    ScriptBatchFile.WriteLine("@echo on")

                Else

                    ScriptBatchFile.WriteLine("""%PathToScriptsFolder%\wget.exe"" -O ""%PathToTempOSM%\osm\" & Tile & "\output.osm"" """ & overpassURL & "/api/interpreter?data=[maxsize:2000000000];(node(%overpassBorder%);<;>;);out;""")

                End If

                If ClassWorker.MyWorldSettings.highways Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""highway=motorway OR highway=trunk"" -o=""%PathToTempOSM%\osm\%Tile%\highway.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\highway.osm*""")
                End If

                If ClassWorker.MyWorldSettings.streets Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""highway=primary OR highway=secondary"" -o=""%PathToTempOSM%\osm\%Tile%\big_road.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""highway=tertiary"" -o=""%PathToTempOSM%\osm\%Tile%\middle_road.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\big_road.osm*""")
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\middle_road.osm*""")
                End If

                If ClassWorker.MyWorldSettings.small_streets Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""highway=residential"" -o=""%PathToTempOSM%\osm\%Tile%\small_road.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\small_road.osm*""")
                End If

                If ClassWorker.MyWorldSettings.waterBodies = "All" Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""water=lake OR water=reservoir OR natural=water OR landuse=reservoir"" -o=""%PathToTempOSM%\osm\%Tile%\water.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\water.osm*""")
                End If

                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=wetland"" -o=""%PathToTempOSM%\osm\%Tile%\wetland.osm""")
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=wetland AND wetland=swamp"" -o=""%PathToTempOSM%\osm\%Tile%\swamp.osm""")

                If ClassWorker.MyWorldSettings.riversBoolean And Not (ClassWorker.MyWorldSettings.rivers = "Major" Or ClassWorker.MyWorldSettings.rivers = "Major + Minor") Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""waterway=river OR water=river OR waterway=riverbank OR waterway=canal"" -o=""%PathToTempOSM%\osm\%Tile%\river.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\river.osm*""")
                End If

                If ClassWorker.MyWorldSettings.streams Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""waterway=river OR water=river OR waterway=stream"" -o=""%PathToTempOSM%\osm\%Tile%\stream.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\stream.osm*""")
                End If

                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=glacier"" -o=""%PathToTempOSM%\osm\%Tile%\glacier.osm""")
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=volcano AND volcano:status=active"" -o=""%PathToTempOSM%\osm\%Tile%\volcano.osm""")
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""natural=beach"" -o=""%PathToTempOSM%\osm\%Tile%\beach.osm""")
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=grass OR natural=grassland OR natural=fell OR natural=heath OR natural=scrub"" -o=""%PathToTempOSM%\osm\%Tile%\grass.osm""")

                If ClassWorker.MyWorldSettings.forests Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=forest"" -o=""%PathToTempOSM%\osm\%Tile%\forest.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\forest.osm*""")
                End If

                If ClassWorker.MyWorldSettings.farms Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=farmland"" -o=""%PathToTempOSM%\osm\%Tile%\farmland.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=vineyard"" -o=""%PathToTempOSM%\osm\%Tile%\vineyard.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\farmland.osm*""")
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\vineyard.osm*""")
                End If

                If ClassWorker.MyWorldSettings.meadows Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=meadow"" -o=""%PathToTempOSM%\osm\%Tile%\meadow.osm""")
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=grass OR natural=grassland OR natural=fell OR natural=heath OR natural=scrub"" -o=""%PathToTempOSM%\osm\%Tile%\grass.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\meadow.osm*""")
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\grass.osm*""")
                End If

                If ClassWorker.MyWorldSettings.quarrys Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=quarry"" -o=""%PathToTempOSM%\osm\%Tile%\quarry.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\quarry.osm*""")
                End If

                If ClassWorker.MyWorldSettings.aerodrome Then
                    If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 And CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int16) >= 1024 Then
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""aeroway=aerodrome AND iata="" -o=""%PathToTempOSM%\osm\%Tile%\aerodrome.osm""")

                    Else
                        ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""aeroway=launchpad"" -o=""%PathToTempOSM%\osm\%Tile%\aerodrome.osm""")
                    End If
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\aerodrome.osm*""")
                End If

                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=bare_rock OR natural=scree OR natural=shingle"" -o=""%PathToTempOSM%\osm\%Tile%\bare_rock.osm""")

                If ClassWorker.MyWorldSettings.buildings Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""landuse=commercial OR landuse=construction OR landuse=industrial OR landuse=residential OR landuse=retail"" -o=""%PathToTempOSM%\osm\%Tile%\urban.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\urban.osm*""")
                End If

                If ClassWorker.MyWorldSettings.bordersBoolean = True And ClassWorker.MyWorldSettings.borders = "Current" Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""boundary=administrative AND admin_level=2"" --drop=""natural=coastline OR admin_level=3 OR admin_level=4 OR admin_level=5 OR admin_level=6 OR admin_level=7 OR admin_level=8 OR admin_level=9 OR admin_level=10 OR admin_level=11"" -o=""%PathToTempOSM%\osm\%Tile%\border.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\border.osm*""")
                End If

                If ClassWorker.MyWorldSettings.stateBorders = True Then
                    ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\osmfilter.exe"" ""%PathToTempOSM%\osm\%Tile%\output.osm"" --verbose --keep=""boundary=administrative AND admin_level=3 OR boundary=administrative AND admin_level=4"" --drop=""natural=coastline OR admin_level=2 OR admin_level=5 OR admin_level=6 OR admin_level=7 OR admin_level=8 OR admin_level=9 OR admin_level=10 OR admin_level=11"" -o=""%PathToTempOSM%\osm\%Tile%\stateborder.osm""")
                Else
                    ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToQGISProject%\empty.osm"" ""%PathToTempOSM%\osm\%Tile%\stateborder.osm*""")
                End If

                WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.OsmbatGeneration, "After")
                ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\output.osm""")
                If ClassWorker.MyTilesSettings.cmdPause Then
                    ScriptBatchFile.WriteLine($"PAUSE")
                End If
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()


            End If
        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '1-osmconvert.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub QgisRepairBatchExport(Tile As String)
        Try

            CreateFilesAndFolders(Tile)

            Dim useRoadsSingle As Boolean = ClassWorker.MyWorldSettings.highways OrElse ClassWorker.MyWorldSettings.streets OrElse ClassWorker.MyWorldSettings.small_streets
            Dim pythonFile As StreamWriter
            pythonFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}_repair.py", False, System.Text.Encoding.ASCII)
            Dim PathReversedSlash = Replace(ClassWorker.MyTilesSettings.PathToTempOSM, "\", "/")
            pythonFile.WriteLine("try:" & Environment.NewLine &
                                vbTab & "import os" & Environment.NewLine &
                                vbTab & "from PyQt5.QtCore import *" & Environment.NewLine &
                                vbTab & "import processing" & Environment.NewLine)
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/urban.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/urban.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/forest.osm|layername=multipolygons|subset=\""other_tags\"" = \'\""leaf_type\""=>\""broadleaved\""\'','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/broadleaved.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/forest.osm|layername=multipolygons|subset=\""other_tags\"" = \'\""leaf_type\""=>\""needleleaved\""\'','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/needleleaved.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/forest.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/mixedforest.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/beach.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/beach.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/grass.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/grass.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/farmland.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/farmland.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/meadow.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/meadow.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/quarry.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/quarry.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/water.osm|layername=multipolygons|subset=\""natural\"" = \'water\'','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/water.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/glacier.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/glacier.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/wetland.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/wetland.shp'})")
            pythonFile.WriteLine(vbTab & "processing.run(""native:fixgeometries"", {'INPUT':'" & PathReversedSlash & "/osm/" & Tile & "/swamp.osm|layername=multipolygons','OUTPUT':'" & PathReversedSlash & "/osm/" & Tile & "/swamp.shp'})")
            pythonFile.WriteLine(vbTab & "os.kill(os.getpid(), 9)")
            pythonFile.WriteLine("except:" & Environment.NewLine &
                                vbTab & "with open(os.path.join(os.getenv('APPDATA') + '/', 'EarthTilesPythonError'), 'w') as fp:" & Environment.NewLine &
                                vbTab & vbTab & "pass" & Environment.NewLine &
                                vbTab & "os.kill(os.getpid(), 9)" & Environment.NewLine)
            pythonFile.Close()

            Dim ScriptBatchFile As StreamWriter

            Dim qgisExecutableName As String = ""
            If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToQGIS}\bin\qgis-bin.exe") Then
                qgisExecutableName = "qgis-bin.exe"
            ElseIf My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToQGIS}\bin\qgis-ltr-bin.exe") Then
                qgisExecutableName = "qgis-ltr-bin.exe"
            Else
                qgisExecutableName = "qgis-bin.exe"
            End If

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\2-1-log-qgis.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"set Tile={Tile}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\2-1-qgis.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\2-1-qgis.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.QgisRepairGeneration, "Before")

            If HasOgr2Ogr() Then
                ' Fast parallel geometry repair via GDAL ogr2ogr (avoids launching QGIS GUI per tile)
                ScriptBatchFile.WriteLine($"if exist ""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\o4w_env.bat"" call ""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\o4w_env.bat""")
                ScriptBatchFile.WriteLine("set GDAL_NUM_THREADS=1")
                ScriptBatchFile.WriteLine("set GDAL_CACHEMAX=256")
                ScriptBatchFile.WriteLine("set OGR_GEOMETRY_ACCEPT_UNCLOSED_RING=NO")
                Dim ogrExe As String = $"{ClassWorker.MyTilesSettings.PathToQGIS}\bin\ogr2ogr.exe"
                Dim osmDir As String = $"%PathToTempOSM%\osm\%Tile%"
                Dim ogrLayers As New List(Of Tuple(Of String, String, String)) From {
                    Tuple.Create("urban", "urban", ""),
                    Tuple.Create("broadleaved", "forest", "other_tags LIKE '%%\""leaf_type\""=>\""broadleaved\""%%'"),
                    Tuple.Create("needleleaved", "forest", "other_tags LIKE '%%\""leaf_type\""=>\""needleleaved\""%%'"),
                    Tuple.Create("mixedforest", "forest", ""),
                    Tuple.Create("beach", "beach", ""),
                    Tuple.Create("grass", "grass", ""),
                    Tuple.Create("farmland", "farmland", ""),
                    Tuple.Create("meadow", "meadow", ""),
                    Tuple.Create("quarry", "quarry", ""),
                    Tuple.Create("water", "water", "\""natural\"" = 'water'"),
                    Tuple.Create("glacier", "glacier", ""),
                    Tuple.Create("wetland", "wetland", ""),
                    Tuple.Create("swamp", "swamp", "")
                }
                For Each layerSpec In ogrLayers
                    Dim outName = layerSpec.Item1
                    Dim srcName = layerSpec.Item2
                    Dim whereClause = layerSpec.Item3
                    Dim sql As String = If(String.IsNullOrEmpty(whereClause), "SELECT * FROM multipolygons", $"SELECT * FROM multipolygons WHERE {whereClause}")
                    ScriptBatchFile.WriteLine($"if exist ""{osmDir}\{srcName}.osm"" ""{ogrExe}"" -overwrite -f ""ESRI Shapefile"" ""{osmDir}\{outName}.shp"" ""{osmDir}\{srcName}.osm"" -sql ""{sql}"" -nln ""{outName}"" -makevalid -explodecollections -nlt MULTIPOLYGON")
                Next
            Else
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --code ""{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}_repair.py""")
            End If

            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\urban.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\broadleaved.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\needleleaved.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\mixedforest.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\beach.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\grass.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\farmland.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\meadow.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\quarry.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\water.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\glacier.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\wetland.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\swamp.dbf""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\urban.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\forest.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\beach.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\grass.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\farmland.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\meadow.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\quarry.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\water.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\glacier.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\wetland.osm""")
            ScriptBatchFile.WriteLine($"del ""%PathToTempOSM%\osm\%Tile%\swamp.osm""")

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.QgisRepairGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '2-1-qgis.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub QgisBatchExport(Tile As String, Optional workerQgisProjectDir As String = "")
        Try

            CreateFilesAndFolders(Tile)

            Dim citySize As String = "villages_5-000-000"

            If CalcScale() > 1000 Then
                '1:1500 - 1:6000
                citySize = "villages_5-000-000"
            ElseIf CalcScale() > 750 Then
                '1:1000
                citySize = "villages_2-500-000"
            ElseIf CalcScale() > 500 Then
                '1:750
                citySize = "villages_1-500-000"
            Else
                '1:500 - maybe at some time
                citySize = "villages_500-000"
            End If

            Dim terrainSource As String = "backupterrain"

            If ClassWorker.MyWorldSettings.TerrainSource = "Low Quality Offline Terrain" Then
                terrainSource = "backupterrain"
            ElseIf ClassWorker.MyWorldSettings.TerrainSource = "Arcgis" Then
                terrainSource = "terrain_arcgis"
            ElseIf ClassWorker.MyWorldSettings.TerrainSource = "Google" Then
                terrainSource = "terrain_google"
            ElseIf ClassWorker.MyWorldSettings.TerrainSource = "Bing" Then
                terrainSource = "terrain_bing"
            Else
                terrainSource = "backupterrain"
            End If

            If CalcScale() > 6000 Then
                terrainSource = "backupterrain"
            End If

            Dim rivers As String = "majorFew"
            Select Case ClassWorker.MyWorldSettings.rivers
                Case "All (small)"
                    rivers = "small"
                Case "All (medium)"
                    rivers = "medium"
                Case "All (large)"
                    rivers = "large"
                Case "Major"
                    rivers = "majorFew"
                Case "Major + Minor"
                    rivers = "majorMany"
            End Select
            Dim waterBodies As String = "water_lakes"
            Select Case ClassWorker.MyWorldSettings.waterBodies
                Case "All"
                    waterBodies = "water"
                Case "Major"
                    waterBodies = "water_lakes"
            End Select
            Dim customLayerString As String = "["
            ClassWorker.MyWorldSettings.custom_layers = Trim(ClassWorker.MyWorldSettings.custom_layers)
            Dim customLayers As List(Of String) = ClassWorker.MyWorldSettings.custom_layers.Split(New Char() {" "c}).ToList
            For Each customLayer In customLayers
                If Not customLayer = "" Then
                    If customLayer = customLayers.Last Then
                        customLayerString &= "'" & Trim(customLayer) & "'"
                    Else
                        customLayerString &= "'" & Trim(customLayer) & "', "
                    End If
                End If
            Next
            customLayerString &= "]"
            Dim useRoadsSingle As Boolean = ClassWorker.MyWorldSettings.highways OrElse ClassWorker.MyWorldSettings.streets OrElse ClassWorker.MyWorldSettings.small_streets
            Dim pythonFile As StreamWriter
            pythonFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}.py", False, System.Text.Encoding.ASCII)
            pythonFile.WriteLine($"try:" & Environment.NewLine &
            vbTab & "import os" & Environment.NewLine &
            vbTab & "from PyQt5.QtCore import *" & Environment.NewLine &
            vbTab & Environment.NewLine &
            vbTab & "path = '" & ClassWorker.MyTilesSettings.PathToScriptsFolder.Replace("\", "/") & "/'" & Environment.NewLine &
            vbTab & "tile = '" & Tile & "'" & Environment.NewLine &
            vbTab & "spawntile = '" & ClassWorker.MySelection.SpawnTile & "'" & Environment.NewLine &
            vbTab & "scale = " & ClassWorker.MyWorldSettings.BlocksPerTile & Environment.NewLine &
            vbTab & "verticleScale = " & ClassWorker.MyWorldSettings.VerticalScale & Environment.NewLine &
            vbTab & "TilesPerMap = " & ClassWorker.MyWorldSettings.TilesPerMap & Environment.NewLine &
            vbTab & "rivers = '" & rivers & "'" & Environment.NewLine &
            vbTab & "waterBodies = '" & waterBodies & "'" & Environment.NewLine &
            vbTab & "TerrainSource = '" & terrainSource & "'" & Environment.NewLine &
            vbTab & "citySize = '" & citySize & "'" & Environment.NewLine &
            vbTab & "borders = '" & ClassWorker.MyWorldSettings.bordersBoolean & "'" & Environment.NewLine &
            vbTab & "borderyear = '" & ClassWorker.MyWorldSettings.borders & "'" & Environment.NewLine &
            vbTab & "vanillaGeneration = '" & ClassWorker.MyWorldSettings.vanillaPopulation & "'" & Environment.NewLine &
            vbTab & "useBathymetry = '" & ClassWorker.MyWorldSettings.bathymetry & "'" & Environment.NewLine &
            vbTab & "useOres = '" & ClassWorker.MyWorldSettings.ores & "'" & Environment.NewLine &
            vbTab & "useStateBorders = '" & ClassWorker.MyWorldSettings.stateBorders & "'" & Environment.NewLine &
            vbTab & "useStreams = '" & ClassWorker.MyWorldSettings.streams & "'" & Environment.NewLine &
            vbTab & "useAerodrome = '" & ClassWorker.MyWorldSettings.aerodrome & "'" & Environment.NewLine &
            vbTab & "useRoads = '" & useRoadsSingle & "'" & Environment.NewLine &
            vbTab & "customLayers = " & customLayerString)
            pythonFile.WriteLine(My.Resources.ResourceManager.GetString("basescript"))
            pythonFile.WriteLine(vbTab & "os.kill(os.getpid(), 9)")
            pythonFile.WriteLine("except:" & Environment.NewLine &
            vbTab & "with open(os.path.join(os.getenv('APPDATA') + '/', 'EarthTilesPythonError'), 'w') as fp:" & Environment.NewLine &
            vbTab & vbTab & "pass" & Environment.NewLine &
            vbTab & "os.kill(os.getpid(), 9)" & Environment.NewLine)
            pythonFile.Close()

            pythonFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}_bathymetry.py", False, System.Text.Encoding.ASCII)
            pythonFile.WriteLine($"try:" & Environment.NewLine &
            vbTab & "import os" & Environment.NewLine &
            vbTab & "from PyQt5.QtCore import *" & Environment.NewLine &
            vbTab & Environment.NewLine &
            vbTab & "path = '" & ClassWorker.MyTilesSettings.PathToScriptsFolder.Replace("\", "/") & "/'" & Environment.NewLine &
            vbTab & "tile = '" & Tile & "'" & Environment.NewLine &
            vbTab & "spawntile = '" & ClassWorker.MySelection.SpawnTile & "'" & Environment.NewLine &
            vbTab & "scale = " & ClassWorker.MyWorldSettings.BlocksPerTile & Environment.NewLine &
            vbTab & "verticleScale = " & ClassWorker.MyWorldSettings.VerticalScale & Environment.NewLine &
            vbTab & "TilesPerMap = " & ClassWorker.MyWorldSettings.TilesPerMap & Environment.NewLine &
            vbTab & "rivers = '" & rivers & "'" & Environment.NewLine &
            vbTab & "waterBodies = '" & waterBodies & "'" & Environment.NewLine &
            vbTab & "TerrainSource = '" & terrainSource & "'" & Environment.NewLine &
            vbTab & "citySize = '" & citySize & "'" & Environment.NewLine &
            vbTab & "borders = '" & ClassWorker.MyWorldSettings.bordersBoolean & "'" & Environment.NewLine &
            vbTab & "borderyear = '" & ClassWorker.MyWorldSettings.borders & "'" & Environment.NewLine &
            vbTab & "vanillaGeneration = '" & ClassWorker.MyWorldSettings.vanillaPopulation & "'" & Environment.NewLine &
            vbTab & "useBathymetry = '" & ClassWorker.MyWorldSettings.bathymetry & "'" & Environment.NewLine &
            vbTab & "useOres = '" & ClassWorker.MyWorldSettings.ores & "'" & Environment.NewLine &
            vbTab & "useStateBorders = '" & ClassWorker.MyWorldSettings.stateBorders & "'" & Environment.NewLine &
            vbTab & "useStreams = '" & ClassWorker.MyWorldSettings.streams & "'" & Environment.NewLine &
            vbTab & "useAerodrome = '" & ClassWorker.MyWorldSettings.aerodrome & "'" & Environment.NewLine &
            vbTab & "useRoads = '" & useRoadsSingle & "'" & Environment.NewLine &
            vbTab & "customLayers = " & customLayerString)
            pythonFile.WriteLine(My.Resources.ResourceManager.GetString("basescript_bathymetry"))
            pythonFile.WriteLine(vbTab & "os.kill(os.getpid(), 9)")
            pythonFile.WriteLine("except:" & Environment.NewLine &
            vbTab & "with open(os.path.join(os.getenv('APPDATA') + '/', 'EarthTilesPythonError'), 'w') as fp:" & Environment.NewLine &
            vbTab & vbTab & "pass" & Environment.NewLine &
            vbTab & "os.kill(os.getpid(), 9)" & Environment.NewLine)
            pythonFile.Close()

            pythonFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}_terrain.py", False, System.Text.Encoding.ASCII)
            pythonFile.WriteLine($"try:" & Environment.NewLine &
            vbTab & "import os" & Environment.NewLine &
            vbTab & "from PyQt5.QtCore import *" & Environment.NewLine &
            vbTab & Environment.NewLine &
            vbTab & "path = '" & ClassWorker.MyTilesSettings.PathToScriptsFolder.Replace("\", "/") & "/'" & Environment.NewLine &
            vbTab & "tile = '" & Tile & "'" & Environment.NewLine &
            vbTab & "spawntile = '" & ClassWorker.MySelection.SpawnTile & "'" & Environment.NewLine &
            vbTab & "scale = " & ClassWorker.MyWorldSettings.BlocksPerTile & Environment.NewLine &
            vbTab & "verticleScale = " & ClassWorker.MyWorldSettings.VerticalScale & Environment.NewLine &
            vbTab & "TilesPerMap = " & ClassWorker.MyWorldSettings.TilesPerMap & Environment.NewLine &
            vbTab & "rivers = '" & rivers & "'" & Environment.NewLine &
            vbTab & "waterBodies = '" & waterBodies & "'" & Environment.NewLine &
            vbTab & "TerrainSource = '" & terrainSource & "'" & Environment.NewLine &
            vbTab & "citySize = '" & citySize & "'" & Environment.NewLine &
            vbTab & "borders = '" & ClassWorker.MyWorldSettings.bordersBoolean & "'" & Environment.NewLine &
            vbTab & "borderyear = '" & ClassWorker.MyWorldSettings.borders & "'" & Environment.NewLine &
            vbTab & "vanillaGeneration = '" & ClassWorker.MyWorldSettings.vanillaPopulation & "'" & Environment.NewLine &
            vbTab & "useBathymetry = '" & ClassWorker.MyWorldSettings.bathymetry & "'" & Environment.NewLine &
            vbTab & "useOres = '" & ClassWorker.MyWorldSettings.ores & "'" & Environment.NewLine &
            vbTab & "useStateBorders = '" & ClassWorker.MyWorldSettings.stateBorders & "'" & Environment.NewLine &
            vbTab & "useStreams = '" & ClassWorker.MyWorldSettings.streams & "'" & Environment.NewLine &
            vbTab & "useAerodrome = '" & ClassWorker.MyWorldSettings.aerodrome & "'" & Environment.NewLine &
            vbTab & "useRoads = '" & useRoadsSingle & "'" & Environment.NewLine &
            vbTab & "customLayers = " & customLayerString)
            pythonFile.WriteLine(My.Resources.ResourceManager.GetString("basescript_terrain"))
            pythonFile.WriteLine(vbTab & "os.kill(os.getpid(), 9)")
            pythonFile.WriteLine("except:" & Environment.NewLine &
            vbTab & "with open(os.path.join(os.getenv('APPDATA') + '/', 'EarthTilesPythonError'), 'w') as fp:" & Environment.NewLine &
            vbTab & vbTab & "pass" & Environment.NewLine &
            vbTab & "os.kill(os.getpid(), 9)" & Environment.NewLine)
            pythonFile.Close()

            pythonFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}_heightmap.py", False, System.Text.Encoding.ASCII)
            pythonFile.WriteLine($"try:" & Environment.NewLine &
            vbTab & "import os" & Environment.NewLine &
            vbTab & "from PyQt5.QtCore import *" & Environment.NewLine &
            vbTab & Environment.NewLine &
            vbTab & "path = '" & ClassWorker.MyTilesSettings.PathToScriptsFolder.Replace("\", "/") & "/'" & Environment.NewLine &
            vbTab & "tile = '" & Tile & "'" & Environment.NewLine &
            vbTab & "spawntile = '" & ClassWorker.MySelection.SpawnTile & "'" & Environment.NewLine &
            vbTab & "scale = " & ClassWorker.MyWorldSettings.BlocksPerTile & Environment.NewLine &
            vbTab & "verticleScale = " & ClassWorker.MyWorldSettings.VerticalScale & Environment.NewLine &
            vbTab & "TilesPerMap = " & ClassWorker.MyWorldSettings.TilesPerMap & Environment.NewLine &
            vbTab & "rivers = '" & rivers & "'" & Environment.NewLine &
            vbTab & "waterBodies = '" & waterBodies & "'" & Environment.NewLine &
            vbTab & "TerrainSource = '" & terrainSource & "'" & Environment.NewLine &
            vbTab & "citySize = '" & citySize & "'" & Environment.NewLine &
            vbTab & "borders = '" & ClassWorker.MyWorldSettings.bordersBoolean & "'" & Environment.NewLine &
            vbTab & "borderyear = '" & ClassWorker.MyWorldSettings.borders & "'" & Environment.NewLine &
            vbTab & "vanillaGeneration = '" & ClassWorker.MyWorldSettings.vanillaPopulation & "'" & Environment.NewLine &
            vbTab & "useBathymetry = '" & ClassWorker.MyWorldSettings.bathymetry & "'" & Environment.NewLine &
            vbTab & "useOres = '" & ClassWorker.MyWorldSettings.ores & "'" & Environment.NewLine &
            vbTab & "useStateBorders = '" & ClassWorker.MyWorldSettings.stateBorders & "'" & Environment.NewLine &
            vbTab & "useStreams = '" & ClassWorker.MyWorldSettings.streams & "'" & Environment.NewLine &
            vbTab & "useAerodrome = '" & ClassWorker.MyWorldSettings.aerodrome & "'" & Environment.NewLine &
            vbTab & "useRoads = '" & useRoadsSingle & "'" & Environment.NewLine &
            vbTab & "customLayers = " & customLayerString)
            pythonFile.WriteLine(My.Resources.ResourceManager.GetString("basescript_heightmap"))
            pythonFile.WriteLine(vbTab & "os.kill(os.getpid(), 9)")
            pythonFile.WriteLine("except:" & Environment.NewLine &
            vbTab & "with open(os.path.join(os.getenv('APPDATA') + '/', 'EarthTilesPythonError'), 'w') as fp:" & Environment.NewLine &
            vbTab & vbTab & "pass" & Environment.NewLine &
            vbTab & "os.kill(os.getpid(), 9)" & Environment.NewLine)
            pythonFile.Close()

            Dim ScriptBatchFile As StreamWriter

            Dim qgisExecutableName As String = ""
            If My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToQGIS}\bin\qgis-bin.exe") Then
                qgisExecutableName = "qgis-bin.exe"
            ElseIf My.Computer.FileSystem.FileExists($"{ClassWorker.MyTilesSettings.PathToQGIS}\bin\qgis-ltr-bin.exe") Then
                qgisExecutableName = "qgis-ltr-bin.exe"
            Else
                qgisExecutableName = "qgis-bin.exe"
            End If

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\2-2-log-qgis.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"set Tile={Tile}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\2-2-qgis.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\2-2-qgis.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
            Dim effectiveQgisProject As String = If(String.IsNullOrEmpty(workerQgisProjectDir), ClassWorker.MyTilesSettings.PathToQGISProject, workerQgisProjectDir)
            ScriptBatchFile.WriteLine($"set PathToQGISProject={effectiveQgisProject}")
            ScriptBatchFile.WriteLine("set GDAL_NUM_THREADS=1")
            ScriptBatchFile.WriteLine("set GDAL_CACHEMAX=256")
            ScriptBatchFile.WriteLine("set GDAL_DISABLE_READDIR_ON_OPEN=EMPTY_DIR")
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.QgisGeneration, "Before")

            ScriptBatchFile.WriteLine($"if Not exist ""%PathToScriptsFolder%\image_exports\"" mkdir ""%PathToScriptsFolder%\image_exports\""")
            ScriptBatchFile.WriteLine($"if Not exist ""%PathToScriptsFolder%\image_exports\%Tile%"" mkdir ""%PathToScriptsFolder%\image_exports\%Tile%""")
            ScriptBatchFile.WriteLine($"if Not exist ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap"" mkdir ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap""")
            ScriptBatchFile.WriteLine($"if Not exist ""%PathToQGISProject%\OsmData"" mkdir ""%PathToQGISProject%\OsmData""")

            Dim osmDataPath As String = Path.Combine(effectiveQgisProject, "OsmData")
            Dim osmDataIsJunction As Boolean = Directory.Exists(osmDataPath) AndAlso ((File.GetAttributes(osmDataPath) And FileAttributes.ReparsePoint) <> 0)
            If Not ClassWorker.MyWorldSettings.generateFullEarth Then
                ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" ""%PathToTempOSM%\osm\%Tile%"" ""%PathToQGISProject%\OsmData"" /Y")
                ScriptBatchFile.WriteLine("timeout /t 1 /nobreak >nul")
            ElseIf Not osmDataIsJunction Then
                ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" ""%PathToTempOSM%\osm\all"" ""%PathToQGISProject%\OsmData"" /Y")
                ScriptBatchFile.WriteLine("timeout /t 1 /nobreak >nul")
            End If
            'open project and run script (isolated per worker slot; no global taskkill python.exe)

            ScriptBatchFile.WriteLine($"if Not exist ""%PathToQGISProject%\qgis_profile"" mkdir ""%PathToQGISProject%\qgis_profile""")
            ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --profiles-path ""%PathToQGISProject%\qgis_profile"" --project ""%PathToQGISProject%\MinecraftEarthTiles.qgz"" --code ""{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}.py""")
            If ClassWorker.MyWorldSettings.bathymetry Then
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --profiles-path ""%PathToQGISProject%\qgis_profile"" --project ""%PathToQGISBathymetry%\MinecraftEarthTiles_Bathymetry.qgz"" --code ""{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}_bathymetry.py""")
            End If
            If ClassWorker.MyWorldSettings.TerrainSource = "High Quality Offline Terrain (Addon)" Then
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --profiles-path ""%PathToQGISProject%\qgis_profile"" --project ""%PathToQGISTerrain%\MinecraftEarthTiles_Terrain.qgz"" --code ""{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}_terrain.py""")
            End If
            If ClassWorker.MyWorldSettings.offlineHeightmap Then
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\{qgisExecutableName}"" --noversioncheck --nologo --noplugins --profiles-path ""%PathToQGISProject%\qgis_profile"" --project ""%PathToQGISHeightmap%\MinecraftEarthTiles_Heightmap.qgz"" --code ""{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\{Tile}_heightmap.py""")
            End If

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.QgisGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '2-2-qgis.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub TartoolBatchExport(Tile As String)
        Try
            If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) = 1 AndAlso Not HasOfflineHqHeightmap() Then

                CreateFilesAndFolders(Tile)

                Dim ScriptBatchFile As StreamWriter

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\3-log-tartool.bat", False, System.Text.Encoding.ASCII)
                ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
                ScriptBatchFile.WriteLine($"set Tile={Tile}")
                ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\3-tartool.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()

                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\3-tartool.bat", False, System.Text.Encoding.ASCII)
                WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
                If Not ClassWorker.MyTilesSettings.Proxy = "" Then
                    ScriptBatchFile.WriteLine($"set ftp_proxy={ClassWorker.MyTilesSettings.Proxy}")
                End If

                WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.TartoolGeneration, "Before")

                Dim LatiDir = Tile.Substring(0, 1)
                Dim LatiNumber As Int32 = 0
                Int32.TryParse(Tile.Substring(1, 2), LatiNumber)
                Dim LongDir = Tile.Substring(3, 1)
                Dim LongNumber As Int32 = 0
                Int32.TryParse(Tile.Substring(4, 3), LongNumber)

                Dim NewTile As String = LatiDir & LatiNumber.ToString("00") & LongDir & LongNumber.ToString("000")

                Dim TilesOneMoreDigit = LatiDir
                If LatiNumber < 10 Then
                    TilesOneMoreDigit = TilesOneMoreDigit & "00" & LatiNumber
                Else
                    TilesOneMoreDigit = TilesOneMoreDigit & "0" & LatiNumber
                End If
                TilesOneMoreDigit &= LongDir
                If LongNumber < 10 Then
                    TilesOneMoreDigit = TilesOneMoreDigit & "00" & LongNumber
                ElseIf LongNumber < 100 Then
                    TilesOneMoreDigit = TilesOneMoreDigit & "0" & LongNumber
                Else
                    TilesOneMoreDigit &= LongNumber
                End If
                Dim TilesRounded As String = TilesOneMoreDigit
                If LatiDir = "N" Then
                    Dim LatiRounded As Int32 = 0
                    Int32.TryParse(TilesOneMoreDigit.Substring(3, 1), LatiRounded)
                    If LatiRounded = 6 Or LatiRounded = 7 Or LatiRounded = 8 Or LatiRounded = 9 Then
                        TilesRounded = TilesRounded.Remove(3, 1)
                        TilesRounded = TilesRounded.Insert(3, "5")
                    ElseIf LatiRounded = 1 Or LatiRounded = 2 Or LatiRounded = 3 Or LatiRounded = 4 Then
                        TilesRounded = TilesRounded.Remove(3, 1)
                        TilesRounded = TilesRounded.Insert(3, "0")
                    End If
                Else
                    Dim LatiRounded1 As Int32 = 0
                    Int32.TryParse(TilesOneMoreDigit.Substring(3, 1), LatiRounded1)
                    Dim LatiRounded10 As Int32 = 0
                    Int32.TryParse(TilesOneMoreDigit.Substring(2, 1), LatiRounded10)
                    If LatiRounded1 = 6 Or LatiRounded1 = 7 Or LatiRounded1 = 8 Or LatiRounded1 = 9 Then
                        TilesRounded = TilesRounded.Remove(3, 1)
                        TilesRounded = TilesRounded.Insert(3, "0")
                        TilesRounded = TilesRounded.Remove(2, 1)
                        TilesRounded = TilesRounded.Insert(2, (LatiRounded10 + 1).ToString)
                    ElseIf LatiRounded1 = 1 Or LatiRounded1 = 2 Or LatiRounded1 = 3 Or LatiRounded1 = 4 Then
                        TilesRounded = TilesRounded.Remove(3, 1)
                        TilesRounded = TilesRounded.Insert(3, "5")
                    End If
                End If
                If LongDir = "E" Then
                    Dim LongRounded As Int32 = 0
                    Int32.TryParse(TilesOneMoreDigit.Substring(7, 1), LongRounded)
                    If LongRounded = 5 Or LongRounded = 6 Or LongRounded = 7 Or LongRounded = 8 Or LongRounded = 9 Then
                        TilesRounded = TilesRounded.Remove(7, 1)
                        TilesRounded = TilesRounded.Insert(7, "5")
                    Else
                        TilesRounded = TilesRounded.Remove(7, 1)
                        TilesRounded = TilesRounded.Insert(7, "0")
                    End If
                Else
                    Dim LongRounded1 As Int32 = 0
                    Int32.TryParse(TilesOneMoreDigit.Substring(7, 1), LongRounded1)
                    Dim LongRounded10 As Int32 = 0
                    Int32.TryParse(TilesOneMoreDigit.Substring(6, 1), LongRounded10)
                    If LongRounded10 = 9 And LongRounded1 >= 6 Then
                        TilesRounded = TilesRounded.Remove(7, 1)
                        TilesRounded = TilesRounded.Insert(7, "0")
                        TilesRounded = TilesRounded.Remove(6, 1)
                        TilesRounded = TilesRounded.Insert(6, "0")
                        TilesRounded = TilesRounded.Remove(5, 1)
                        TilesRounded = TilesRounded.Insert(5, "1")
                    ElseIf LongRounded1 = 6 Or LongRounded1 = 7 Or LongRounded1 = 8 Or LongRounded1 = 9 Then
                        TilesRounded = TilesRounded.Remove(7, 1)
                        TilesRounded = TilesRounded.Insert(7, "0")
                        TilesRounded = TilesRounded.Remove(6, 1)
                        TilesRounded = TilesRounded.Insert(6, (LongRounded10 + 1).ToString)
                    ElseIf LongRounded1 = 1 Or LongRounded1 = 2 Or LongRounded1 = 3 Or LongRounded1 = 4 Then
                        TilesRounded = TilesRounded.Remove(7, 1)
                        TilesRounded = TilesRounded.Insert(7, "5")
                    End If
                End If
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\wget.exe"" -O ""%PathToScriptsFolder%\image_exports\%Tile%\{NewTile}.tar.gz"" ""ftp://ftp.eorc.jaxa.jp/pub/ALOS/ext1/AW3D30/release_v1903/{TilesRounded}/{TilesOneMoreDigit}.tar.gz""")
                ScriptBatchFile.WriteLine($"""%PathToScriptsFolder%\TarTool.exe"" ""%PathToScriptsFolder%\image_exports\%Tile%\{NewTile}.tar.gz"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap""")

                WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.TartoolGeneration, "After")
                If ClassWorker.MyTilesSettings.cmdPause Then
                    ScriptBatchFile.WriteLine($"PAUSE")
                End If
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()

            End If
        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '3-tartool.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub GdalBatchExport(Tile As String)
        Try

            CreateFilesAndFolders(Tile)

            Dim ScriptBatchFile As StreamWriter

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\4-log-gdal.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"set Tile={Tile}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\4-gdal.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\4-gdal.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
            ScriptBatchFile.WriteLine("set GDAL_NUM_THREADS=1")
            ScriptBatchFile.WriteLine("set GDAL_CACHEMAX=256")
            ScriptBatchFile.WriteLine("set GDAL_DISABLE_READDIR_ON_OPEN=EMPTY_DIR")
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.GdalGeneration, "Before")

            Dim LatiDir = Tile.Substring(0, 1)
            Dim LatiNumber As Int32 = 0
            Int32.TryParse(Tile.Substring(1, 2), LatiNumber)
            Dim LongDir = Tile.Substring(3, 1)
            Dim LongNumber As Int32 = 0
            Int32.TryParse(Tile.Substring(4, 3), LongNumber)

            Dim TilesOneMoreDigit = LatiDir
            If LatiNumber < 10 Then
                TilesOneMoreDigit = TilesOneMoreDigit & "00" & LatiNumber
            Else
                TilesOneMoreDigit = TilesOneMoreDigit & "0" & LatiNumber
            End If
            TilesOneMoreDigit &= LongDir
            If LongNumber < 10 Then
                TilesOneMoreDigit = TilesOneMoreDigit & "00" & LongNumber
            ElseIf LongNumber < 100 Then
                TilesOneMoreDigit = TilesOneMoreDigit & "0" & LongNumber
            Else
                TilesOneMoreDigit &= LongNumber
            End If

            Dim borderW As Double = 0
            Dim borderS As Double = 0
            Dim borderE As Double = 0
            Dim borderN As Double = 0
            If LatiDir = "N" Then
                borderS = LatiNumber - CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 1
                borderN = LatiNumber + 1
            Else
                borderS = (-1 * LatiNumber) - CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) + 1
                borderN = (-1 * LatiNumber) + 1
            End If
            If LongDir = "E" Then
                borderW = LongNumber
                borderE = LongNumber + CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16)
            Else
                borderW = (-1 * LongNumber)
                borderE = (-1 * LongNumber) + CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16)
            End If

            Dim inv = CultureInfo.InvariantCulture
            Dim projWinArgs As String = $"{borderW.ToString(inv)} {borderN.ToString(inv)} {borderE.ToString(inv)} {borderS.ToString(inv)}"
            Dim useOfflineHq As Boolean = HasOfflineHqHeightmap() AndAlso (borderN <= 84.0 AndAlso borderS >= -84.0)

            If CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16) > 1 Then

                If useOfflineHq Then
                    ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdal_translate.exe"" -a_nodata none -outsize {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.BlocksPerTile} -projwin {projWinArgs} -Of PNG -ot UInt16 -scale -1152 8848 0 65535 ""%PathToQGISHeightmap%\TifFiles\HQheightmap.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_exported.png""")
                Else
                    ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdal_translate.exe"" -a_nodata none -outsize {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.BlocksPerTile} -projwin {projWinArgs} -Of PNG -ot UInt16 -scale -1152 8848 0 65535 ""%PathToQGISProject%\TifFiles\heightmap.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_exported.png""")
                End If
            ElseIf useOfflineHq Then
                ' Offline 3-arcsecond HQheightmap.tif at 1 degree per tile: crop window once, then export 16-bit heightmap + 16-bit slope PNG
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdal_translate.exe"" -projwin {projWinArgs} ""%PathToQGISHeightmap%\TifFiles\HQheightmap.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_crop.tif""")
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdal_translate.exe"" -a_nodata none -outsize {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.BlocksPerTile} -Of PNG -ot UInt16 -scale -1152 8848 0 65535 ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_crop.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_exported.png""")
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdaldem.exe"" slope ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_crop.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_slope.tif"" -s 111120 -compute_edges")
                ' NOTE: Keep 'heightmap\%Tile%_slope.png' generated here for offline 1-degree heightmaps; AreTileProcessedImagesReady() checks it on resume.
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdal_translate.exe"" -a_nodata none -outsize {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.BlocksPerTile} -Of PNG -ot UInt16 -scale 0 90 0 65535 ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_slope.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_slope.png""")
                ScriptBatchFile.WriteLine($"if exist ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_crop.tif"" del /q ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_crop.tif""")
                ScriptBatchFile.WriteLine($"if exist ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_slope.tif"" del /q ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_hq_slope.tif""")
            Else
                'Backup for ocean Tiles
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdal_translate.exe"" -a_nodata none -outsize {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.BlocksPerTile} -projwin {projWinArgs} -Of PNG -ot UInt16 -scale -1152 8848 0 65535 ""%PathToQGISProject%\TifFiles\heightmap.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_exported.png""")
                'JAXA Heightmap, if available
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdal_translate.exe"" -a_nodata none -outsize {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.BlocksPerTile} -Of PNG -ot UInt16 -scale -1152 8848 0 65535 ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\{TilesOneMoreDigit}\{TilesOneMoreDigit}_AVE_DSM.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_exported.png""")
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdaldem.exe"" slope ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\{TilesOneMoreDigit}\{TilesOneMoreDigit}_AVE_DSM.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\{TilesOneMoreDigit}\{TilesOneMoreDigit}_AVE_DSM_slope.tif"" -s 111120 -compute_edges")
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToQGIS}\bin\gdal_translate.exe"" -a_nodata none -outsize {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.BlocksPerTile} -Of PNG -ot UInt16 -scale 0 90 0 65535 ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\{TilesOneMoreDigit}\{TilesOneMoreDigit}_AVE_DSM_slope.tif"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%_slope.png""")
            End If

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.GdalGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()
        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '4-gdal.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub ImageMagickBatchExport(Tile As String)
        Try

            CreateFilesAndFolders(Tile)

            Dim ScriptBatchFile As StreamWriter

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\5-log-magick.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"set Tile={Tile}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\5-magick.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\5-magick.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
            ScriptBatchFile.WriteLine("set MAGICK_THREAD_LIMIT=1")
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.ImageMagickGeneration, "Before")

            Dim NumberOfResize = "( +clone -resize 50%% )"
            Dim NumberOfResizeWater = "( +clone -filter Gaussian -resize 50%% -morphology Dilate Gaussian )"
            Dim TilesSize As Double = CType(ClassWorker.MyWorldSettings.BlocksPerTile, Double)
            While TilesSize >= 2
                NumberOfResize &= " ( +clone -resize 50%% )"
                NumberOfResizeWater &= " ( +clone -filter Gaussian -resize 50%% -morphology Dilate Gaussian )"
                TilesSize /= 2
            End While

            Dim NewTile As String = ""

            If Tile = ClassWorker.MySelection.SpawnTile Then
                NewTile = ClassWorker.MyWorldSettings.WorldName
            Else
                NewTile = Tile
            End If

            ' Unified single-process in-memory ImageMagick pipeline (mpr: registers + -respect-parentheses):
            ' eliminates ~23 process launches and ~15 intermediate PNG writes per tile (0 SSD writes).
            Dim tileExpDir As String = $"%PathToScriptsFolder%\image_exports\%Tile%"
            Dim hmExpDir As String = $"{tileExpDir}\heightmap"
            Dim scale As Double = Math.Round(36768000 / ((CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int16) * (360 / CType(ClassWorker.MyWorldSettings.TilesPerMap, Int16)))), 1)

            Dim climateOps As String = ""
            If scale < 25 Then
                climateOps = "-sample 3.125%% -magnify -magnify -magnify -magnify -magnify -define png:color-type=6"
            ElseIf scale < 50 Then
                climateOps = "-sample 6.25%% -magnify -magnify -magnify -magnify -define png:color-type=6"
            ElseIf scale < 100 Then
                climateOps = "-sample 12.5%% -magnify -magnify -magnify -define png:color-type=6"
            ElseIf scale < 200 Then
                climateOps = "-sample 25%% -magnify -magnify -define png:color-type=6"
            ElseIf scale < 500 Then
                climateOps = "-sample 50%% -magnify -define png:color-type=6"
            End If

            Dim oceanOps As String = ""
            If scale < 50 Then
                oceanOps = "-sample 1.5625%% -magnify -magnify -magnify -magnify -magnify -magnify"
            ElseIf scale < 100 Then
                oceanOps = "-sample 3.125%% -magnify -magnify -magnify -magnify -magnify"
            ElseIf scale < 200 Then
                oceanOps = "-sample 6.25%% -magnify -magnify -magnify -magnify"
            ElseIf scale < 500 Then
                oceanOps = "-sample 12.5%% -magnify -magnify -magnify"
            ElseIf scale < 1000 Then
                oceanOps = "-sample 25%% -magnify -magnify"
            ElseIf scale < 2000 Then
                oceanOps = "-sample 50%% -magnify"
            End If

            Dim terrainModOps As String = ""
            Select Case ClassWorker.MyWorldSettings.terrainModifier
                Case -2
                    terrainModOps = "-channel R -level -15%%,100%% -channel G -level -5%%,100%% +channel"
                Case -1
                    terrainModOps = "-channel R -level -5%%,100%% -channel G -level -2%%,100%% +channel"
                Case 1
                    terrainModOps = "-channel G -level -2%%,100%% -channel R -level -0%%,100%%,0.9 +channel"
                Case 2
                    terrainModOps = "-channel G -level -5%%,100%% -channel R -level 0%%,100%%,0.8 +channel"
            End Select

            ' NOTE: Keep '{Tile}_terrain_reduced_colors.png' as the LAST image generated by 5-magick.bat.
            ' AreTileProcessedImagesReady() uses this file as the completion marker for QGIS/GDAL/ImageMagick.
            ' If you rename or move this output, update AreTileProcessedImagesReady() as well.
            Dim pyBatForVoronoi As String = If(ClassWorker.MyWorldSettings.Heightmap_Error_Correction, GetQgisPythonBatPath(), "")
            Dim useFastPythonVoronoi As Boolean = ClassWorker.MyWorldSettings.Heightmap_Error_Correction AndAlso Not String.IsNullOrEmpty(pyBatForVoronoi)
            If useFastPythonVoronoi Then
                Dim voronoiPyPath As String = EnsureFastHeightmapVoronoiScript()
                ScriptBatchFile.WriteLine($"if exist ""{hmExpDir}\%Tile%.png"" del /q ""{hmExpDir}\%Tile%.png""")
                ScriptBatchFile.WriteLine($"call ""{pyBatForVoronoi}"" ""{voronoiPyPath}"" ""{hmExpDir}\%Tile%_exported.png"" ""{tileExpDir}\%Tile%_water.png"" ""{tileExpDir}\%Tile%_river.png"" ""{hmExpDir}\%Tile%.png""")
                ScriptBatchFile.WriteLine($"if not exist ""{hmExpDir}\%Tile%.png"" goto :fallback_magick")
                ScriptBatchFile.WriteLine($"""%PathToMagick%"" -respect-parentheses ^")
                ScriptBatchFile.WriteLine($"  ( ""{tileExpDir}\%Tile%.png"" -morphology Convolve Gaussian:0x2 +write ""{tileExpDir}\%Tile%.png"" ) +delete ^")
                If Not String.IsNullOrEmpty(climateOps) Then
                    ScriptBatchFile.WriteLine($"  ( ""{tileExpDir}\%Tile%_climate.png"" {climateOps} +write ""{tileExpDir}\%Tile%_climate.png"" ) +delete ^")
                End If
                If Not String.IsNullOrEmpty(oceanOps) Then
                    ScriptBatchFile.WriteLine($"  ( ""{tileExpDir}\%Tile%_ocean_temp.png"" {oceanOps} +write ""{tileExpDir}\%Tile%_ocean_temp.png"" ) +delete ^")
                End If
                If Not String.IsNullOrEmpty(terrainModOps) Then
                    ScriptBatchFile.WriteLine($"  ""{tileExpDir}\%Tile%_terrain.png"" {terrainModOps} -dither None -remap ""%PathToScriptsFolder%\wpscript\terrain\{ClassWorker.MyWorldSettings.Terrain}.png"" ""{tileExpDir}\%Tile%_terrain_reduced_colors.png""")
                Else
                    ScriptBatchFile.WriteLine($"  ""{tileExpDir}\%Tile%_terrain.png"" -dither None -remap ""%PathToScriptsFolder%\wpscript\terrain\{ClassWorker.MyWorldSettings.Terrain}.png"" ""{tileExpDir}\%Tile%_terrain_reduced_colors.png""")
                End If
                ScriptBatchFile.WriteLine("goto :after_magick")
                ScriptBatchFile.WriteLine(":fallback_magick")
            End If

            ScriptBatchFile.WriteLine($"""%PathToMagick%"" -respect-parentheses ^")
            If ClassWorker.MyWorldSettings.Heightmap_Error_Correction Then
                ScriptBatchFile.WriteLine($"  ( ( ""{tileExpDir}\%Tile%_water.png"" -draw ""point 1,1"" -fill black -negate -threshold 1%% -transparent black ) ^")
                ScriptBatchFile.WriteLine($"    ( ""{tileExpDir}\%Tile%_river.png"" -draw ""point 1,1"" -fill black -negate -threshold 1%% -transparent black ) ^")
                ScriptBatchFile.WriteLine($"    -swap 0,1 -gravity center -compose over -composite +write mpr:water_trans ) +delete ^")
                ScriptBatchFile.WriteLine($"  ( ""{hmExpDir}\%Tile%_exported.png"" -transparent black -depth 16 +write mpr:rem_inv ^")
                ScriptBatchFile.WriteLine($"    -channel A -morphology EdgeIn Diamond +channel -depth 16 ^")
                ScriptBatchFile.WriteLine($"    {NumberOfResize} -layers RemoveDups -filter Gaussian -resize %BlocksPerTile%x%BlocksPerTile%! -reverse -background None -flatten -alpha off -depth 16 ^")
                ScriptBatchFile.WriteLine($"    mpr:rem_inv -compose over -composite -depth 16 ^")
                ScriptBatchFile.WriteLine($"    mpr:water_trans -compose over -composite -depth 16 ^")
                ScriptBatchFile.WriteLine($"    -transparent white -depth 16 +write mpr:water_rem ^")
                ScriptBatchFile.WriteLine($"    -channel A -morphology EdgeIn Diamond +channel -depth 16 ^")
                ScriptBatchFile.WriteLine($"    ( +clone -channel A -morphology EdgeIn Diamond +channel +write sparse-color:""{hmExpDir}\%Tile%vf.txt"" -sparse-color Voronoi ""@{hmExpDir}\%Tile%vf.txt"" -alpha off -depth 16 ) -compose DstOver -composite ^")
                ScriptBatchFile.WriteLine($"    -level 0.002%%,100.002%% ^")
                ScriptBatchFile.WriteLine($"    mpr:water_rem -compose over -composite -depth 16 ^")
                ScriptBatchFile.WriteLine($"    -morphology Convolve Gaussian:0x2 +write ""{hmExpDir}\%Tile%.png"" ) +delete ^")
            Else
                ScriptBatchFile.WriteLine($"  ( ""{hmExpDir}\%Tile%_exported.png"" -morphology Convolve Gaussian:0x2 +write ""{hmExpDir}\%Tile%.png"" ) +delete ^")
            End If
            ScriptBatchFile.WriteLine($"  ( ""{tileExpDir}\%Tile%.png"" -morphology Convolve Gaussian:0x2 +write ""{tileExpDir}\%Tile%.png"" ) +delete ^")
            If Not String.IsNullOrEmpty(climateOps) Then
                ScriptBatchFile.WriteLine($"  ( ""{tileExpDir}\%Tile%_climate.png"" {climateOps} +write ""{tileExpDir}\%Tile%_climate.png"" ) +delete ^")
            End If
            If Not String.IsNullOrEmpty(oceanOps) Then
                ScriptBatchFile.WriteLine($"  ( ""{tileExpDir}\%Tile%_ocean_temp.png"" {oceanOps} +write ""{tileExpDir}\%Tile%_ocean_temp.png"" ) +delete ^")
            End If
            If Not String.IsNullOrEmpty(terrainModOps) Then
                ScriptBatchFile.WriteLine($"  ""{tileExpDir}\%Tile%_terrain.png"" {terrainModOps} -dither None -remap ""%PathToScriptsFolder%\wpscript\terrain\{ClassWorker.MyWorldSettings.Terrain}.png"" ""{tileExpDir}\%Tile%_terrain_reduced_colors.png""")
            Else
                ScriptBatchFile.WriteLine($"  ""{tileExpDir}\%Tile%_terrain.png"" -dither None -remap ""%PathToScriptsFolder%\wpscript\terrain\{ClassWorker.MyWorldSettings.Terrain}.png"" ""{tileExpDir}\%Tile%_terrain_reduced_colors.png""")
            End If
            If ClassWorker.MyWorldSettings.Heightmap_Error_Correction Then
                ScriptBatchFile.WriteLine($"if exist ""{hmExpDir}\%Tile%vf.txt"" del /q ""{hmExpDir}\%Tile%vf.txt""")
            End If
            If useFastPythonVoronoi Then
                ScriptBatchFile.WriteLine(":after_magick")
            End If

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.ImageMagickGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '5-magick.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub WpScriptBatchExport(Tile As String, PauseForDebugging As Boolean)
        Try

            CreateFilesAndFolders(Tile)

            Dim ScriptBatchFile As StreamWriter

            If PauseForDebugging Then
                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\6-log-wpscript-debug.bat", False, System.Text.Encoding.ASCII)
            Else
                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\6-log-wpscript.bat", False, System.Text.Encoding.ASCII)
            End If
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"set Tile={Tile}")
            If PauseForDebugging Then
                ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\6-wpscript-debug.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            Else
                ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\6-wpscript.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            If PauseForDebugging Then
                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\6-wpscript-debug.bat", False, System.Text.Encoding.ASCII)

            Else
                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\6-wpscript.bat", False, System.Text.Encoding.ASCII)
            End If
            WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.WpScriptGeneration, "Before")

            ScriptBatchFile.WriteLine($"if not exist ""%PathToScriptsFolder%\wpscript\backups"" mkdir ""%PathToScriptsFolder%\wpscript\backups""")
            ScriptBatchFile.WriteLine($"if not exist ""%PathToScriptsFolder%\wpscript\exports"" mkdir ""%PathToScriptsFolder%\wpscript\exports""")
            ScriptBatchFile.WriteLine($"if not exist ""%PathToScriptsFolder%\wpscript\worldpainter_files"" mkdir ""%PathToScriptsFolder%\wpscript\worldpainter_files""")

            Dim LatiDir = Tile.Substring(0, 1)
            Dim LatiNumber As Int32 = 0
            Int32.TryParse(Tile.Substring(1, 2), LatiNumber)
            Dim LongDir = Tile.Substring(3, 1)
            Dim LongNumber As Int32 = 0
            Int32.TryParse(Tile.Substring(4, 3), LongNumber)
            Dim ReplacedString = LatiDir & " " & LatiNumber.ToString & " " & LongDir & " " & LongNumber.ToString
            Dim MapVersionShort As String = "1-19"
            Select Case ClassWorker.MyWorldSettings.MapVersion
                Case "1.12"
                    MapVersionShort = "1-12"
                Case "1.16"
                    MapVersionShort = "1-16"
                Case "1.17"
                    MapVersionShort = "1-17"
                Case "1.18"
                    MapVersionShort = "1-18"
                Case "1.19"
                    MapVersionShort = "1-19"
                Case "1.20"
                    MapVersionShort = "1-20"
            End Select

            Dim NewTile As String = ""
            If Tile = ClassWorker.MySelection.SpawnTile Then
                NewTile = ClassWorker.MyWorldSettings.WorldName
            Else
                NewTile = Tile
            End If

            Dim NewBiomeSource As String = "koeppen"
            Select Case ClassWorker.MyWorldSettings.biomeSource
                Case "Terrestrial Ecoregions (WWF)"
                    NewBiomeSource = "ecoregions"
                Case "Köppen Climate Classification"
                    NewBiomeSource = "koeppen"
            End Select
            If Tile = ClassWorker.MySelection.SpawnTile Then
                ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToScriptsFolder%\image_exports\%Tile%\%Tile%.png"" ""%PathToScriptsFolder%\image_exports\%Tile%\{NewTile}.png*""")
                ScriptBatchFile.WriteLine($"""C:\Windows\system32\xcopy.exe"" /y ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\%Tile%.png"" ""%PathToScriptsFolder%\image_exports\%Tile%\heightmap\{NewTile}.png*""")
            End If
            Dim bathyMultSingle As String = If(String.IsNullOrWhiteSpace(ClassWorker.MyWorldSettings.bathymetryScaleMultiplier), "1.0", ClassWorker.MyWorldSettings.bathymetryScaleMultiplier.Trim().Replace(",", "."))
            ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToWorldPainterFolder}"" ""%PathToScriptsFolder%\wpscript.js"" ""{ClassWorker.MyTilesSettings.PathToScriptsFolder.Replace("\", "/")}/"" {ReplacedString} {ClassWorker.MyWorldSettings.BlocksPerTile} {ClassWorker.MyWorldSettings.TilesPerMap} {ClassWorker.MyWorldSettings.VerticalScale} {ClassWorker.MyWorldSettings.bordersBoolean} {ClassWorker.MyWorldSettings.stateBorders} {ClassWorker.MyWorldSettings.highways} {ClassWorker.MyWorldSettings.streets} {ClassWorker.MyWorldSettings.small_streets} {ClassWorker.MyWorldSettings.buildings} {ClassWorker.MyWorldSettings.ores} {ClassWorker.MyWorldSettings.netherite} {ClassWorker.MyWorldSettings.farms} {ClassWorker.MyWorldSettings.meadows} {ClassWorker.MyWorldSettings.quarrys} {ClassWorker.MyWorldSettings.aerodrome} {ClassWorker.MyWorldSettings.mobSpawner} {ClassWorker.MyWorldSettings.animalSpawner} {ClassWorker.MyWorldSettings.riversBoolean} {ClassWorker.MyWorldSettings.streams} {ClassWorker.MyWorldSettings.volcanos} {ClassWorker.MyWorldSettings.shrubs} {ClassWorker.MyWorldSettings.crops} {MapVersionShort} {ClassWorker.MyWorldSettings.mapOffset} ""{ClassWorker.MyWorldSettings.lowerBuildLimit}"" ""{ClassWorker.MyWorldSettings.upperBuildLimit}"" {ClassWorker.MyWorldSettings.vanillaPopulation} {NewTile} {NewBiomeSource} {ClassWorker.MyWorldSettings.oreModifier} {ClassWorker.MyWorldSettings.mod_BOP} {ClassWorker.MyWorldSettings.mod_BYG} {ClassWorker.MyWorldSettings.mod_Terralith} {ClassWorker.MyWorldSettings.mod_WilliamWythers} {ClassWorker.MyWorldSettings.mod_Create} {ClassWorker.MyTilesSettings.keepWorldPainterFiles} """" {bathyMultSingle} {ClassWorker.MyTilesSettings.subTileSplitting}")

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.WpScriptGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Or PauseForDebugging Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()
        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File 6-wpscript.bat could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub VoidScriptBatchExport(Tile As String)
        Try

            CreateFilesAndFolders(Tile)

            Dim ScriptBatchFile As StreamWriter

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\6-log-voidscript.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"set Tile={Tile}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\6-voidscript.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\6-voidscript.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.VoidScriptGeneration, "Before")

            ScriptBatchFile.WriteLine($"if not exist ""%PathToScriptsFolder%\image_exports"" mkdir ""%PathToScriptsFolder%\image_exports""")
            ScriptBatchFile.WriteLine($"if not exist ""%PathToScriptsFolder%\image_exports\%Tile%"" mkdir ""%PathToScriptsFolder%\image_exports\%Tile%""")
            ScriptBatchFile.WriteLine($"copy ""%PathToScriptsFolder%\wpscript\void.png"" ""%PathToScriptsFolder%\image_exports\%Tile%\%Tile%.png""")


            ScriptBatchFile.WriteLine($"if not exist ""%PathToScriptsFolder%\wpscript\backups"" mkdir ""%PathToScriptsFolder%\wpscript\backups""")
            ScriptBatchFile.WriteLine($"if not exist ""%PathToScriptsFolder%\wpscript\exports"" mkdir ""%PathToScriptsFolder%\wpscript\exports""")
            ScriptBatchFile.WriteLine($"if not exist ""%PathToScriptsFolder%\wpscript\worldpainter_files"" mkdir ""%PathToScriptsFolder%\wpscript\worldpainter_files""")

            Dim TileArray() As String = Split(Tile, "x")
            Dim longitude As Int32 = CType(TileArray(0), Integer)
            Dim latitude As Int32 = CType(TileArray(1), Integer)

            Dim MapVersionShort As String = "1-12"
            Select Case ClassWorker.MyWorldSettings.MapVersion
                Case "1.12"
                    MapVersionShort = "1-12"
                Case "1.16"
                    MapVersionShort = "1-16"
                Case "1.17"
                    MapVersionShort = "1-17"
                Case "1.18"
                    MapVersionShort = "1-18"
                Case "1.19"
                    MapVersionShort = "1-19"
            End Select

            ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToWorldPainterFolder}"" ""%PathToScriptsFolder%\voidscript.js"" ""{ClassWorker.MyTilesSettings.PathToScriptsFolder.Replace("\", "/")}/"" ""x{latitude}"" ""x{longitude}"" ""{MapVersionShort}"" ""x%Tile%"" ""{ClassWorker.MyWorldSettings.VerticalScale}"" ""{ClassWorker.MyWorldSettings.lowerBuildLimit}"" ""{ClassWorker.MyWorldSettings.upperBuildLimit}""")

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.VoidScriptGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()
        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '6-voidscript.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub MinutorRenderExort(Tile As String)
        Try

            CreateFilesAndFolders(Tile)

            Dim ScriptBatchFile As StreamWriter

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\6-1-log-minutors.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"set Tile={Tile}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\6-1-minutors.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            Dim NewTile As String = ""
            If Tile = ClassWorker.MySelection.SpawnTile Then
                NewTile = ClassWorker.MyWorldSettings.WorldName
            Else
                NewTile = Tile
            End If

            Dim depthInt As Integer = 255
            If Not Int32.TryParse(ClassWorker.MyWorldSettings.upperBuildLimit, depthInt) OrElse depthInt <= 0 Then
                depthInt = If(ClassWorker.MyWorldSettings.MapVersion = "1.18" OrElse ClassWorker.MyWorldSettings.MapVersion = "1.19" OrElse ClassWorker.MyWorldSettings.MapVersion = "1.20", 320, 256)
            End If
            Dim depth As String = (depthInt - 1).ToString()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\6-1-minutors.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.MinutorGeneration, "Before")

            ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToMinutor}"" --world ""%PathToScriptsFolder%\wpscript\exports\{NewTile}"" --depth {depth} --savepng ""%PathToScriptsFolder%\render\%Tile%.png""")

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.MinutorGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()
        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '6-1-minutors.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub CleanupBatchExport(Tile As String)
        Try

            CreateFilesAndFolders(Tile)

            Dim ScriptBatchFile As StreamWriter

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\8-log-cleanup.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"set Tile={Tile}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\%Tile%\8-cleanup.bat"" >> ""%PathToScriptsFolder%\logs\log-%Tile%.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\8-cleanup.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, Tile)
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.CleanupGeneration, "Before")

            If ClassWorker.MyTilesSettings.keepImageFiles = False And (Not ClassWorker.MySelection.SpawnTile = Tile) Then
                ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToScriptsFolder%\image_exports\%Tile%""")
            End If

            If ClassWorker.MyTilesSettings.keepOsmFiles = False Then
                ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToScriptsFolder%\osm\{Tile & Chr(34)}")
            End If

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.CleanupGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '8-cleanup.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub CombineBatchExport()
        Try

            CreateFilesAndFolders()

            Dim ScriptBatchFile As StreamWriter

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\7-log-combine.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\7-combine.bat"" >> ""%PathToScriptsFolder%\logs\log-general.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\7-combine.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, "Combine")
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.CombineGeneration, "Before")

            Dim exportPath As String = ""
            If ClassWorker.MyTilesSettings.PathToExport = "" Then
                exportPath = ClassWorker.MyTilesSettings.PathToScriptsFolder
            Else
                exportPath = ClassWorker.MyTilesSettings.PathToExport
            End If

            ScriptBatchFile.WriteLine($"If Not exist ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}"" mkdir ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}""")
            ScriptBatchFile.WriteLine($"If Not exist ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\region"" mkdir ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\region""")
            ScriptBatchFile.WriteLine($"copy ""%PathToScriptsFolder%\wpscript\exports\{ClassWorker.MyWorldSettings.WorldName}\level.dat"" ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}""")

            ScriptBatchFile.WriteLine($"If Not exist ""%PathToScriptsFolder%\wpscript\exports\{ClassWorker.MyWorldSettings.WorldName}\datapacks\worldpainter.zip"" goto :skip_datapack")
            ScriptBatchFile.WriteLine($"If Not exist ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\datapacks"" mkdir ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\datapacks""")
            ScriptBatchFile.WriteLine($"copy /Y ""%PathToScriptsFolder%\wpscript\exports\{ClassWorker.MyWorldSettings.WorldName}\datapacks\worldpainter.zip"" ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\datapacks\worldpainter.zip""")
            Dim globalMinY As Integer = -64
            Dim globalMaxY As Integer = 320
            Integer.TryParse(ClassWorker.MyWorldSettings.lowerBuildLimit, globalMinY)
            Integer.TryParse(ClassWorker.MyWorldSettings.upperBuildLimit, globalMaxY)
            Dim globalHeight As Integer = Math.Max(64, globalMaxY - globalMinY)
            ScriptBatchFile.WriteLine($"powershell -NoProfile -Command ""Add-Type -AssemblyName System.IO.Compression.FileSystem; $p = '{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\datapacks\worldpainter.zip'; if (Test-Path -LiteralPath $p) {{ $z = [System.IO.Compression.ZipFile]::Open($p, 'Update'); try {{ $e = $z.GetEntry('pack.mcmeta'); if ($e) {{ $sr = New-Object System.IO.StreamReader($e.Open()); $txt = $sr.ReadToEnd(); $sr.Close(); $obj = $txt | ConvertFrom-Json; $obj.pack | Add-Member -NotePropertyName 'supported_formats' -NotePropertyValue @(8, 61) -Force; $json = $obj | ConvertTo-Json -Depth 10 -Compress; $e.Delete(); $ne = $z.CreateEntry('pack.mcmeta'); $sw = New-Object System.IO.StreamWriter($ne.Open(), (New-Object System.Text.UTF8Encoding($false))); $sw.Write($json); $sw.Close() }}; $de = $z.GetEntry('data/minecraft/dimension_type/overworld.json'); if ($de) {{ $sr2 = New-Object System.IO.StreamReader($de.Open()); $txt2 = $sr2.ReadToEnd(); $sr2.Close(); $d = $txt2 | ConvertFrom-Json; $d.min_y = {globalMinY}; $d.height = {globalHeight}; $d.logical_height = {globalHeight}; if ($d.monster_spawn_light_level -is [PSCustomObject] -and $d.monster_spawn_light_level.PSObject.Properties['value']) {{ $d.monster_spawn_light_level = 7 }}; if ($d.effects -is [string] -and $d.effects.StartsWith('#')) {{ $d.effects = $d.effects.Substring(1) }}; $json2 = $d | ConvertTo-Json -Depth 10 -Compress; $de.Delete(); $nde = $z.CreateEntry('data/minecraft/dimension_type/overworld.json'); $sw2 = New-Object System.IO.StreamWriter($nde.Open(), (New-Object System.Text.UTF8Encoding($false))); $sw2.Write($json2); $sw2.Close() }} }} finally {{ $z.Dispose() }} }}""")
            ScriptBatchFile.WriteLine(":skip_datapack")

            ScriptBatchFile.WriteLine("copy """ & ClassWorker.MyTilesSettings.PathToScriptsFolder & "\settings.xml"" """ & exportPath & "\" & ClassWorker.MyWorldSettings.WorldName & """")
            ScriptBatchFile.WriteLine("copy """ & ClassWorker.MyTilesSettings.PathToScriptsFolder & "\selection.xml"" """ & exportPath & "\" & ClassWorker.MyWorldSettings.WorldName & """")
            ScriptBatchFile.WriteLine("copy """ & ClassWorker.MyTilesSettings.PathToScriptsFolder & "\wpscript\exports\" & ClassWorker.MyWorldSettings.WorldName & "\session.lock"" """ & exportPath & "\" & ClassWorker.MyWorldSettings.WorldName & """")
            ' Remove old .mca files in target save folder and copy ONLY .mca files belonging to the current selection
            Dim combineListPath As String = Path.Combine(ClassWorker.MyTilesSettings.PathToScriptsFolder, "batchfiles", "combine_folders.txt")
            Dim validExportFolders As New HashSet(Of String)(StringComparer.OrdinalIgnoreCase)
            If ClassWorker.MySelection IsNot Nothing AndAlso ClassWorker.MySelection.TilesList IsNot Nothing Then
                For Each selTile In ClassWorker.MySelection.TilesList
                    If String.IsNullOrWhiteSpace(selTile) Then Continue For
                    If String.Equals(selTile, ClassWorker.MySelection.SpawnTile, StringComparison.OrdinalIgnoreCase) Then
                        validExportFolders.Add(ClassWorker.MyWorldSettings.WorldName)
                    ElseIf selTile.Contains("x") Then
                        validExportFolders.Add("x" & selTile)
                        validExportFolders.Add(selTile)
                    Else
                        validExportFolders.Add(selTile)
                    End If
                Next
            End If
            File.WriteAllLines(combineListPath, validExportFolders, System.Text.Encoding.ASCII)

            ScriptBatchFile.WriteLine($"if exist ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\region\*.mca"" del /Q ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\region\*.mca""")
            ScriptBatchFile.WriteLine("powershell -NoProfile -Command ""$exp = '" & ClassWorker.MyTilesSettings.PathToScriptsFolder & "\wpscript\exports'; $dst = '" & exportPath & "\" & ClassWorker.MyWorldSettings.WorldName & "\region'; $lst = '" & combineListPath & "'; $dirs = if (Test-Path -LiteralPath $lst) { Get-Content -LiteralPath $lst | Where-Object { $_ -ne '' } } else { @() }; if ($dirs.Count -gt 0) { foreach ($d in $dirs) { $p = Join-Path $exp $d; if (Test-Path -LiteralPath $p) { Get-ChildItem -LiteralPath $p -Filter '*.mca' -Recurse -File | Copy-Item -Destination $dst -Force } } } else { Get-ChildItem -LiteralPath $exp -Filter '*.mca' -Recurse -File | Copy-Item -Destination $dst -Force }""")

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.CombineGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '7-combine.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub MinutorFinalRenderExort(Tile As String)
        Try

            CreateFilesAndFolders()

            Dim ScriptBatchFile As StreamWriter

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\7-1-log-minutors.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\batchfiles\7-1-minutors.bat"" >> ""%PathToScriptsFolder%\logs\log-general.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            Dim NewTile As String = ""
            If Tile = ClassWorker.MySelection.SpawnTile Then
                NewTile = ClassWorker.MyWorldSettings.WorldName
            Else
                NewTile = Tile
            End If

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\7-1-minutors.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, "Minutor")
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.MinutorFinalGeneration, "Before")

            If Not ClassWorker.MyTilesSettings.PathToMinutor = "" And ClassWorker.MyTilesSettings.minutor = True Then
                Dim exportPath As String = If(String.IsNullOrEmpty(ClassWorker.MyTilesSettings.PathToExport), ClassWorker.MyTilesSettings.PathToScriptsFolder, ClassWorker.MyTilesSettings.PathToExport)
                Dim depthInt As Integer = 255
                If Not Int32.TryParse(ClassWorker.MyWorldSettings.upperBuildLimit, depthInt) OrElse depthInt <= 0 Then
                    depthInt = If(ClassWorker.MyWorldSettings.MapVersion = "1.18" OrElse ClassWorker.MyWorldSettings.MapVersion = "1.19" OrElse ClassWorker.MyWorldSettings.MapVersion = "1.20", 320, 256)
                End If
                Dim depth As String = (depthInt - 1).ToString()
                ScriptBatchFile.WriteLine($"""{ClassWorker.MyTilesSettings.PathToMinutor}"" --world ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}"" --depth {depth} --savepng ""{exportPath}\{ClassWorker.MyWorldSettings.WorldName}\{ClassWorker.MyWorldSettings.WorldName}.png""")
            End If

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.MinutorFinalGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()
        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '7-1-minutors.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

    Public Sub CleanupFinalBatchExport()
        Try

            CreateFilesAndFolders()

            Dim ScriptBatchFile As StreamWriter

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\8-log-cleanup.bat", False, System.Text.Encoding.ASCII)
            ScriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
            ScriptBatchFile.WriteLine($"CALL ""%PathToScriptsFolder%\8-cleanup.bat"" >> ""%PathToScriptsFolder%\logs\log-general.txt""")
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()

            ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\8-cleanup.bat", False, System.Text.Encoding.ASCII)
            WriteTilesVariablesToBatch(ScriptBatchFile, "Cleanup")
            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.CleanupFinalGeneration, "Before")

            ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToScriptsFolder%\wpscript\backups""")
            ScriptBatchFile.WriteLine($"mkdir ""%PathToScriptsFolder%\wpscript\backups""")
            If ClassWorker.MyTilesSettings.keepWorldPainterFiles = False Then
                ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToScriptsFolder%\wpscript\worldpainter_files""")
                ScriptBatchFile.WriteLine($"mkdir ""%PathToScriptsFolder%\wpscript\worldpainter_files""")
            End If
            ScriptBatchFile.WriteLine($"del ""%PathToScriptsFolder%\osm\unfiltered.o5m""")
            If ClassWorker.MyTilesSettings.keepPbfFile = False Then
                ScriptBatchFile.WriteLine($"del ""%PathToScriptsFolder%\osm\output.o5m""")
                ScriptBatchFile.WriteLine($"if exist ""%PathToTempOSM%\osm\output.o5m"" del ""%PathToTempOSM%\osm\output.o5m""")
                ScriptBatchFile.WriteLine($"if exist ""%PathToTempOSM%\osm\output.osm.pbf"" del ""%PathToTempOSM%\osm\output.osm.pbf""")
            End If
            If ClassWorker.MyTilesSettings.keepImageFiles = False Then
                ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToScriptsFolder%\image_exports""")
                ScriptBatchFile.WriteLine($"mkdir ""%PathToScriptsFolder%\image_exports""")
            End If
            ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToScriptsFolder%\wpscript\exports""")
            ScriptBatchFile.WriteLine($"mkdir ""%PathToScriptsFolder%\wpscript\exports""")
            ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToScriptsFolder%\python""")
            ScriptBatchFile.WriteLine($"mkdir ""%PathToScriptsFolder%\python""")
            ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToQGISProject%\OsmData""")
            ScriptBatchFile.WriteLine($"mkdir ""%PathToQGISProject%\OsmData""")
            ScriptBatchFile.WriteLine($"rmdir /Q /S ""%PathToScriptsFolder%\batchfiles""")
            ScriptBatchFile.WriteLine($"mkdir ""%PathToScriptsFolder%\batchfiles""")

            WriteCustomTextToBatch(ScriptBatchFile, BatchFileName.CleanupFinalGeneration, "After")
            If ClassWorker.MyTilesSettings.cmdPause Then
                ScriptBatchFile.WriteLine($"PAUSE")
            End If
            ScriptBatchFile.WriteLine()
            ScriptBatchFile.Close()
        Catch ex As Exception
            WriteLog(ex.Message)
            Throw New Exception($"File '8-cleanup.bat' could not be saved. {ex.Message}")
        End Try
    End Sub

#End Region

    Public Sub CalculateDuration()
        If tilesReady > 0 Then
            Dim percentReady As Double = Math.Round((tilesReady / maxTiles) * 100, 2)
            Dim minutesLeftDiff As Double = DateDiff(DateInterval.Minute, DateTime.Now, startTime) / (tilesReady / maxTiles) * (1 - (tilesReady / maxTiles))
            Dim minutesDoneDiff As Double = DateDiff(DateInterval.Minute, DateTime.Now, startTime)
            hoursLeft = CType(Fix(Math.Abs(minutesLeftDiff) / 60), Int32)
            minutesLeft = CType(Math.Abs(minutesLeftDiff) Mod 60, Int32)
            hoursDone = CType(Fix(Math.Abs(minutesDoneDiff) / 60), Int32)
            minutesDone = CType(Math.Abs(minutesDoneDiff) Mod 60, Int32)
        End If
    End Sub

    Private Sub WriteTilesVariablesToBatch(scriptBatchFile As StreamWriter, Tile As String)

        Dim NewTile As String = ""
        If Tile = ClassWorker.MySelection.SpawnTile Then
            NewTile = ClassWorker.MyWorldSettings.WorldName
        Else
            NewTile = Tile
        End If

        scriptBatchFile.WriteLine()
        scriptBatchFile.WriteLine($"set Tile={Tile}")
        scriptBatchFile.WriteLine($"set WorldPainterExportName={NewTile}")
        scriptBatchFile.WriteLine($"set PathToScriptsFolder={ClassWorker.MyTilesSettings.PathToScriptsFolder}")
        scriptBatchFile.WriteLine($"set PathToWorldPainterFolder={ClassWorker.MyTilesSettings.PathToWorldPainterFolder}")
        scriptBatchFile.WriteLine($"set PathToTempOSM={ClassWorker.MyTilesSettings.PathToTempOSM}")
        scriptBatchFile.WriteLine($"set PathToQGIS={ClassWorker.MyTilesSettings.PathToQGIS}")
        scriptBatchFile.WriteLine($"set PathToQGISProject={ClassWorker.MyTilesSettings.PathToQGISProject}")
        scriptBatchFile.WriteLine($"set PathToQGISBathymetry={ClassWorker.MyTilesSettings.PathToQGISProjectBathymetryAddon}")
        scriptBatchFile.WriteLine($"set PathToQGISTerrain={ClassWorker.MyTilesSettings.PathToQGISProjectTerrainAddon}")
        scriptBatchFile.WriteLine($"set PathToQGISHeightmap={ClassWorker.MyTilesSettings.PathToQGISProjectHeightmapAddon}")
        scriptBatchFile.WriteLine($"set PathToMagick={ClassWorker.MyTilesSettings.PathToMagick}")
        scriptBatchFile.WriteLine($"set PathToMinutor={ClassWorker.MyTilesSettings.PathToMinutor}")
        scriptBatchFile.WriteLine($"set PathToExport={ClassWorker.MyTilesSettings.PathToExport}")
        scriptBatchFile.WriteLine($"set Proxy={ClassWorker.MyTilesSettings.Proxy}")
        scriptBatchFile.WriteLine($"set PathToPBF={ClassWorker.MyWorldSettings.PathToPBF}")
        scriptBatchFile.WriteLine($"set OverpassURL={ClassWorker.MyWorldSettings.OverpassURL}")
        scriptBatchFile.WriteLine($"set WorldName={ClassWorker.MyWorldSettings.WorldName}")
        scriptBatchFile.WriteLine($"set BlocksPerTile={ClassWorker.MyWorldSettings.BlocksPerTile}")
        scriptBatchFile.WriteLine($"set TilesPerMap={ClassWorker.MyWorldSettings.TilesPerMap}")
        scriptBatchFile.WriteLine($"set VerticalScale={ClassWorker.MyWorldSettings.VerticalScale}")
        scriptBatchFile.WriteLine($"set Terrain={ClassWorker.MyWorldSettings.Terrain}")
        scriptBatchFile.WriteLine($"set Heightmap_Error_Correction={ClassWorker.MyWorldSettings.Heightmap_Error_Correction}")
        scriptBatchFile.WriteLine($"set bordersBoolean={ClassWorker.MyWorldSettings.bordersBoolean}")
        scriptBatchFile.WriteLine($"set borders={ClassWorker.MyWorldSettings.borders}")
        scriptBatchFile.WriteLine($"set geofabrik={ClassWorker.MyWorldSettings.geofabrik}")
        scriptBatchFile.WriteLine($"set bathymetry={ClassWorker.MyWorldSettings.bathymetry}")
        scriptBatchFile.WriteLine($"set bathymetryScaleMultiplier={If(String.IsNullOrWhiteSpace(ClassWorker.MyWorldSettings.bathymetryScaleMultiplier), "1.0", ClassWorker.MyWorldSettings.bathymetryScaleMultiplier.Trim().Replace(",", "."))}")
        scriptBatchFile.WriteLine($"set TerrainSource={ClassWorker.MyWorldSettings.TerrainSource}")
        scriptBatchFile.WriteLine($"set biomeSource={ClassWorker.MyWorldSettings.biomeSource}")
        scriptBatchFile.WriteLine($"set highways={ClassWorker.MyWorldSettings.highways}")
        scriptBatchFile.WriteLine($"set streets={ClassWorker.MyWorldSettings.streets}")
        scriptBatchFile.WriteLine($"set small_streets={ClassWorker.MyWorldSettings.small_streets}")
        scriptBatchFile.WriteLine($"set buildings={ClassWorker.MyWorldSettings.buildings}")
        scriptBatchFile.WriteLine($"set ores={ClassWorker.MyWorldSettings.ores}")
        scriptBatchFile.WriteLine($"set netherite={ClassWorker.MyWorldSettings.netherite}")
        scriptBatchFile.WriteLine($"set farms={ClassWorker.MyWorldSettings.farms}")
        scriptBatchFile.WriteLine($"set meadows={ClassWorker.MyWorldSettings.meadows}")
        scriptBatchFile.WriteLine($"set quarrys={ClassWorker.MyWorldSettings.quarrys}")
        scriptBatchFile.WriteLine($"set forests={ClassWorker.MyWorldSettings.forests}")
        scriptBatchFile.WriteLine($"set aerodrome={ClassWorker.MyWorldSettings.aerodrome}")
        scriptBatchFile.WriteLine($"set mobSpawner={ClassWorker.MyWorldSettings.mobSpawner}")
        scriptBatchFile.WriteLine($"set animalSpawner={ClassWorker.MyWorldSettings.animalSpawner}")
        scriptBatchFile.WriteLine($"set riversBoolean={ClassWorker.MyWorldSettings.riversBoolean}")
        scriptBatchFile.WriteLine($"set rivers={ClassWorker.MyWorldSettings.rivers}")
        scriptBatchFile.WriteLine($"set streams={ClassWorker.MyWorldSettings.streams}")
        scriptBatchFile.WriteLine($"set volcanos={ClassWorker.MyWorldSettings.volcanos}")
        scriptBatchFile.WriteLine($"set shrubs={ClassWorker.MyWorldSettings.shrubs}")
        scriptBatchFile.WriteLine($"set crops={ClassWorker.MyWorldSettings.crops}")
        scriptBatchFile.WriteLine($"set MapVersion={ClassWorker.MyWorldSettings.MapVersion}")
        scriptBatchFile.WriteLine($"set mapOffset={ClassWorker.MyWorldSettings.mapOffset}")
        scriptBatchFile.WriteLine($"set vanillaPopulation={ClassWorker.MyWorldSettings.vanillaPopulation}")
        scriptBatchFile.WriteLine($"set mod_BOP={ClassWorker.MyWorldSettings.mod_BOP}")
        scriptBatchFile.WriteLine($"set mod_BYG={ClassWorker.MyWorldSettings.mod_BYG}")
        scriptBatchFile.WriteLine($"set mod_Terralith={ClassWorker.MyWorldSettings.mod_Terralith}")
        scriptBatchFile.WriteLine($"set mod_williamWythers={ClassWorker.MyWorldSettings.mod_WilliamWythers}")
        scriptBatchFile.WriteLine($"set mod_Create={ClassWorker.MyWorldSettings.mod_Create}")
        scriptBatchFile.WriteLine($"set custom_layers={ClassWorker.MyWorldSettings.custom_layers}")
        scriptBatchFile.WriteLine()
    End Sub

    Private Sub WriteCustomTextToBatch(scriptBatchFile As StreamWriter, BatchFileName As BatchFileName, Position As String)
        If File.Exists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\custombatchfiles\{Position}{BatchFileName.ToString()}.txt") Then
            scriptBatchFile.WriteLine()
            Dim fileReader As System.IO.StreamReader = System.IO.File.OpenText($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\custombatchfiles\{Position}{BatchFileName.ToString()}.txt")
            Dim sInputLine As String = fileReader.ReadLine()
            Do Until sInputLine Is Nothing
                scriptBatchFile.WriteLine(sInputLine)
                sInputLine = fileReader.ReadLine()
            Loop
            fileReader.Close()
            scriptBatchFile.WriteLine()
        End If
    End Sub

    Private Sub CreateFilesAndFolders(Optional Tile As String = "")

        If Not Directory.Exists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\") Then
            Directory.CreateDirectory($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\")
        End If

        If Not Tile = "" Then
            If Not Directory.Exists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\") Then
                Directory.CreateDirectory($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\batchfiles\{Tile}\")
            End If
        End If

        If Not Directory.Exists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\render\") Then
            Directory.CreateDirectory($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\render\")
        End If

        If Not Directory.Exists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\") Then
            Directory.CreateDirectory($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\python\")
        End If

        If Not Directory.Exists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\logs\") Then
            Directory.CreateDirectory($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\logs\")
        End If
        If Not Directory.Exists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\custombatchfiles\") Then
            Directory.CreateDirectory($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\custombatchfiles\")
        End If

        Dim custombatchFiles As New List(Of String) From {
"BeforeOsmbatGenerationPrepare",
"AfterOsmbatGenerationPrepare",
"BeforeOsmbatGeneration",
"AfterOsmbatGeneration",
"BeforeQgisRepairGeneration",
"AfterQgisRepairGeneration",
"BeforeQgisGeneration",
"AfterQgisGeneration",
"BeforeTartoolGeneration",
"AfterTartoolGeneration",
"BeforeGdalGeneration",
"AfterGdalGeneration",
"BeforeImageMagickGeneration",
"AfterImageMagickGeneration",
"BeforeWpScripütGeneration",
"AfterWpScripütGeneration",
"BeforeVoidScriptGeneration",
"AfterVoidScriptGeneration",
"BeforeMinutorGeneration",
"AfterMinutorGeneration",
"BeforeCleanupGeneration",
"AfterCleanupGeneration",
"BeforeCombineGeneration",
"AfterCombineGeneration",
"BeforeMinutorFinalGeneration",
"AfterMinutorFinalGeneration",
"BeforeCleanupFinalGeneration",
"AfterCleanupFinalGeneration"
}
        For Each custombatchFile In custombatchFiles
            If Not File.Exists($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\custombatchfiles\{custombatchFile}.txt") Then
                Dim ScriptBatchFile As StreamWriter
                ScriptBatchFile = My.Computer.FileSystem.OpenTextFileWriter($"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\custombatchfiles\{custombatchFile}.txt", False, System.Text.Encoding.ASCII)
                ScriptBatchFile.WriteLine("REM In this part you can manipulate the batch scripts by using the files in the ""custombatchfiles"" folder.")
                ScriptBatchFile.WriteLine("REM You can use all variables from the settings. Take a look at the generated batch files to see all names for the variables.")
                ScriptBatchFile.WriteLine()
                ScriptBatchFile.Close()
            End If
        Next

    End Sub

    Private Function CalcScale() As Double
        Return 36768000 / (CType(ClassWorker.MyWorldSettings.BlocksPerTile, Int32) * (360 / CType(ClassWorker.MyWorldSettings.TilesPerMap, Int32)))
    End Function

    Public Function WriteLog(Message As String, Optional Tile As String = "") As Boolean
        Dim path As String = ""
        If Tile = "" Then
            path = $"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\logs\log-general.txt"
        Else
            path = $"{ClassWorker.MyTilesSettings.PathToScriptsFolder}\logs\log-{Tile}.txt"
        End If
        Try
            Using sw As StreamWriter = System.IO.File.AppendText(path)
                sw.WriteLine(Message)
            End Using
            Return True
        Catch ex As Exception
            Return False
        End Try
    End Function

End Class
