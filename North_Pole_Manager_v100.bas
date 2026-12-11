$VERSIONINFO:CompanyName=Qbas_und_chatGPT
$VERSIONINFO:FileDescription=North_Pole_Manager
$VERSIONINFO:InternalName=NPM
$VERSIONINFO:ProductName=North_Pole_Manager
$VERSIONINFO:LegalCopyright=TEN_MEGA_PRODUCTION
$VERSIONINFO:FILEVERSION#=1,8,0,8
$VERSIONINFO:PRODUCTVERSION#=1,8,0,8
Option _Explicit

' ============================================================
' NPM v1.3
' QB64PE - application window
' 1280x720 | full-height map viewport 960px | right sidebar 320px
'
' v0.8 scope:
' - winter / snow colour palette
' - large map viewport placeholder
' - right information and construction panel
' - transparent text via _PrintMode _KeepBackground
' - 50% transparent sidebar panel via _Blend / _RGBA32
' - two production / shipment progress bars (sweets and toys)
' - compact construction, settings and main-menu buttons
' - high-contrast selected button state
' - workforce allocation settings overlay with one-elf click-step sliders
' - main menu with map difficulty and mutually exclusive economy presets
' - embedded 16-colour indexed RLE menu background
' - removed top map toolbar: map now fills full height
'
' ec_level = 1.0 (Easy economy) or 0.5 (Hard economy).
' Apply production = baseProduction * ec_level.
' Apply material prices = basePrice / ec_level.
' Terrain generation enabled; economy, production and logistics pending.
' ============================================================

Const SW = 1280
Const SH = 720
Const MAP_W = 1280
Const PANEL_X = 960
Const PANEL_W = 320

Const TERRAIN_W = 50
Const TERRAIN_H = 50
Dim Shared terrain_height(1 To TERRAIN_W, 1 To TERRAIN_H) As Single
Dim Shared terrain_vertex(0 To 2 * TERRAIN_W, 0 To 2 * TERRAIN_H) As Single
Dim Shared terrain_flat(1 To TERRAIN_W, 1 To TERRAIN_H) As _Byte
Dim Shared terrain_type(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared terrainImage As Long
Dim Shared treeSprite(1 To 5, 0 To 7) As Long
Dim Shared mapView As Long
Dim Shared rightNow As Integer, rightOld As Integer
Dim Shared windPhase As Long
Dim Shared moss_size(1 To TERRAIN_W, 1 To TERRAIN_H) As _Unsigned _Byte
Dim Shared tree_size(1 To TERRAIN_W, 1 To TERRAIN_H) As _Unsigned _Byte
Dim Shared tree_kind(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared tree_phase(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared tree_dx(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared tree_dy(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared terrain_wood(1 To TERRAIN_W, 1 To TERRAIN_H) As Long
Dim Shared camX As Double, camY As Double, mapZoom As Double
Dim Shared dragAxis As Integer
Dim Shared dragMouseStart As Long
Dim Shared dragCameraStart As Double
Const WORLD_W = 4080
Const WORLD_H = 2480
Const VIEW_W = 1264
Const VIEW_H = 684

Dim Shared mx As Long, my As Long
Dim Shared mouseNow As Integer, mouseOld As Integer
Const START_WOOD = 150
Const START_WOOD_HARD = 150
Const LUMBER_CAMP_WOOD_COST = 10
Const ELF_CABIN_WOOD_COST = 20
Const FACTORY_WOOD_COST = 30
Const LOGISTICS_WOOD_COST = 25
Dim Shared stockWood As Long
Dim Shared berryUnits As Long, berryCount As Long, berryAlloc As Long, draftBerryAlloc As Long
Dim Shared berryState(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer, berryWorkers(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer, berryCredit(1 To TERRAIN_W, 1 To TERRAIN_H) As Double
Dim Shared berrySprite(0 To 2) As Long
Dim Shared loanDebt As Long, finalLoanCharge As Long
Dim Shared coins As _Integer64, stockSugar As Long, stockMetal As Long
Dim Shared marketId(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared marketPrice(1 To 20, 1 To 3) As Long
Dim Shared marketName(1 To 20) As String
Dim Shared marketSprite(0 To 15) As Long
Dim Shared marketLightFrame(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared marketLightNext(1 To TERRAIN_W, 1 To TERRAIN_H) As Double
Dim Shared marketCount As Integer, tradeOpen As Integer, auditOpen As Integer
Dim Shared tradeQty(1 To 3) As Long
Dim Shared auditData(0 To 24, 1 To 13) As Double
Dim Shared auditDays As Integer
Dim Shared selectedBuild As Integer
Dim Shared hoverBuild As Integer
Dim Shared buildPopup As Integer, popupX As Long, popupY As Long
Dim Shared menuConfirmOpen As Integer
Dim Shared crisisOpen As Integer, woodWarned As Integer, cashWarned As Integer
Dim Shared woodPending As Integer, cashPending As Integer
Dim Shared heatingCoverage As Double, workforceEfficiency As Double, elvesLost As Long
Dim Shared demolishOpen As Integer, demolishX As Long, demolishY As Long
Dim Shared showSchema As Integer
Dim Shared showSettings As Integer
Dim Shared powerAlloc As Long, draftPowerAlloc As Long
Dim Shared powerCount As Long, powerJobs As Long
Dim Shared powerSprite(0 To 4) As Long
Dim Shared powerWorkers(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared productionCredit(1 To TERRAIN_W, 1 To TERRAIN_H) As Double
Dim Shared fuelCredit As Double, energyCoverage As Double
Dim Shared lumberAlloc As Long, draftLumberAlloc As Long
Dim Shared candyAlloc As Long
Dim Shared toyAlloc As Long
Dim Shared logisticsAlloc As Long
Dim Shared draftCandyAlloc As Long
Dim Shared draftToyAlloc As Long
Dim Shared draftLogisticsAlloc As Long
Dim Shared fpsFrames As Long
Dim Shared fpsValue As Long
Dim Shared fpsStamp As Double
Dim Shared menuImage(0 To 0) As Long
Dim Shared map_level As Integer
Dim Shared ec_level As Double
Dim Shared hard_economy As Integer

Const GAME_DAYS = 24
Const WOOD_PER_TREE = 10
Const LUMBER_RADIUS = 6
Const LUMBER_TREES_PER_DAY = 2
Dim Shared terrain_building(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared terrain_tracks(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared routeTile(1 To TERRAIN_W, 1 To TERRAIN_H) As _Unsigned _Byte
Dim Shared trackDirections(1 To TERRAIN_W, 1 To TERRAIN_H) As _Unsigned _Byte
Dim Shared buildingSprite(1 To 3, 0 To 2) As Long
Dim Shared baseSprite(3 To 6, 0 To 2) As Long
Dim Shared warehouseSprite(3 To 6, 0 To 7) As Long
Dim Shared elfCount As Long
Dim Shared campCount As Long, employedElves As Long
Dim Shared factoryCount(8 To 9) As Long, factoryJobs(8 To 9) As Long
Dim Shared factorySprite(8 To 9, 0 To 2) As Long
Dim Shared factoryWorkers(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared logCount(12 To 14) As Long, logJobs(12 To 14) As Long
Dim Shared logSprite(12 To 16, 0 To 2) As Long
Dim Shared stockCandy As Long, stockToys As Long
Dim Shared orderCandy As Long, orderToys As Long
Dim Shared shippedCandy As Long, shippedToys As Long
Dim Shared campWorkers(1 To TERRAIN_W, 1 To TERRAIN_H) As Integer
Dim Shared cutCredit(1 To TERRAIN_W, 1 To TERRAIN_H) As Double
Dim Shared tipX As Long, tipY As Long, tipStamp As Double
Dim Shared gameDay As Integer, gameHour As Integer, speedStep As Integer
Dim Shared paused As Integer, finished As Integer
Dim Shared clockStamp As Double, clockAccum As Double
Dim Shared pickX As Long, pickY As Long
Dim Shared notice As String
Dim Shared spriteScale75 As Long
Dim Shared flightAge(1 To TERRAIN_W, 1 To TERRAIN_H) As Double
Dim Shared sleighSprite(0 To 2) As Long
Dim Shared musicHandle As Long, musicVolume As Long, musicMuted As Integer
Const SNOW_COUNT = 300
Dim Shared snowEnabled As Integer, snowReady As Integer
Dim Shared snowStamp As Double, snowSeed As Double
Dim Shared snowX(1 To SNOW_COUNT) As Single, snowY(1 To SNOW_COUNT) As Single
Dim Shared snowSpeed(1 To SNOW_COUNT) As Single, snowDrift(1 To SNOW_COUNT) As Single
Dim Shared snowKind(1 To SNOW_COUNT) As Integer, snowImage(1 To 6) As Long
Dim Shared elfVisualSprite(0 To 83) As Long
Dim Shared elfVisualReady As Integer
Const ELF_MAX = 2 * TERRAIN_W * TERRAIN_H
Dim Shared elfPath(1 To TERRAIN_W * TERRAIN_H + 2, 1 To ELF_MAX) As Integer
Dim Shared elfN(1 To ELF_MAX) As Long, elfAt(1 To ELF_MAX) As Long, elfKind(1 To ELF_MAX) As Integer
Dim Shared elfT(1 To ELF_MAX) As Double, elfWait(1 To ELF_MAX) As Double
Dim Shared elfWalkLeft(1 To ELF_MAX) As Double, elfSmokeLeft(1 To ELF_MAX) As Double, elfSmokeAge(1 To ELF_MAX) As Double
Dim Shared elfBX(1 To TERRAIN_W * TERRAIN_H) As Integer, elfBY(1 To TERRAIN_W * TERRAIN_H) As Integer
Dim Shared elfBuildings As Long, elfSlots As Long, elfDirty As Integer, elfHadPopulation As Integer
Dim Shared elfVisualStamp As Double, cameraFrameStamp As Double, cameraFrameDt As Double
Dim Shared reindeerSprite(0 To 31) As Long
Dim Shared reindeerX(1 To 6) As Double, reindeerY(1 To 6) As Double
Dim Shared reindeerFromX(1 To 6) As Integer, reindeerFromY(1 To 6) As Integer
Dim Shared reindeerToX(1 To 6) As Integer, reindeerToY(1 To 6) As Integer
Dim Shared reindeerDir(1 To 6) As Integer, reindeerPhase(1 To 6) As Integer
Dim Shared reindeerProgress(1 To 6) As Double, reindeerSpeed(1 To 6) As Double
Dim Shared reindeerPause(1 To 6) As Double, reindeerReady As Integer, reindeerStamp As Double
Dim k As Long
Dim i As Integer
Dim menuResult As Integer
Dim windowTitle As String, previousTitle As String

MarketNames50:
Data "Washington","Beijing","Berlin","Tokyo","New Delhi","London","Paris","Rome","Ottawa","Brasilia"
Data "Moscow","Seoul","Canberra","Madrid","Mexico City","Jakarta","Ankara","Amsterdam","Riyadh","Bern"

Screen _NewImage(SW, SH, 32)
_Title "NPM - North Pole Manager"
Randomize Timer
musicVolume = 20
snowEnabled = -1
$Let EMBED_MUSIC = TRUE
$If EMBED_MUSIC = TRUE Then
    $EMBED:'./music.mp3','npmMusic'
    musicHandle = _SndOpen(_Embedded$("npmMusic"), "memory")
$Else
    If _FileExists("./music.mp3") Then musicHandle = _SndOpen("./music.mp3")
$End If
If musicHandle > 0 Then
    _SndVol musicHandle, musicVolume / 100
    _SndLoop musicHandle
End If

' Main-menu defaults and shared economic difficulty multiplier.
map_level = 1
hard_economy = 0
ec_level = 1

' Load the 16-colour indexed RLE background embedded in NPM_Menu_Background.bi.
Restore NPMMenuAssetData
Call LoadIndexedAssets(menuImage())

menuResult = MainMenu%
If menuResult = 0 Then System
GenerateTerrain
If ec_level = .5 Then stockWood = START_WOOD_HARD Else stockWood = START_WOOD
    ResetGame39
    LoadReindeer150
    InitReindeer150
    LoadElf180
    InitElf180

selectedBuild = 0
showSchema = 0
showSettings = 0
powerAlloc = 0
    lumberAlloc = 0
candyAlloc = 0
toyAlloc = 0
logisticsAlloc = 0
draftPowerAlloc = powerAlloc: draftBerryAlloc = berryAlloc
    draftLumberAlloc = lumberAlloc
draftCandyAlloc = candyAlloc
draftToyAlloc = toyAlloc
draftLogisticsAlloc = logisticsAlloc
fpsStamp = Timer
Dim endingShown14 As Integer
Dim elfDebugIndex As Long, elfDebugActive As Long

Do
    cameraFrameDt = Timer - cameraFrameStamp
    If cameraFrameDt < 0 Then cameraFrameDt = cameraFrameDt + 86400
    If cameraFrameDt > .1 Then cameraFrameDt = .1
    cameraFrameStamp = Timer

    k = _KeyHit
    Do While k <> 0
        MusicKey74 k
        If crisisOpen Then
            If k = 27 Then crisisOpen = 0
        Else
        Select Case k
            Case 83, 115
                snowEnabled = Not snowEnabled
                snowStamp = Timer
            Case 43, 61
                If speedStep < 3 Then speedStep = speedStep + 1
            Case 45
                If speedStep > -2 Then speedStep = speedStep - 1
            Case 32
                paused = Not paused
            Case 27
                If menuConfirmOpen Then
                    menuConfirmOpen = 0
                ElseIf demolishOpen Then
                    demolishOpen = 0
                ElseIf buildPopup Or selectedBuild <> 0 Then
                    buildPopup = 0: selectedBuild = 0
                ElseIf tradeOpen Or auditOpen Then
                    tradeOpen = 0: auditOpen = 0
                ElseIf showSchema = 1 Then
                    showSchema = 0
                ElseIf showSettings = 1 Then
                    draftPowerAlloc = powerAlloc: draftBerryAlloc = berryAlloc
    draftLumberAlloc = lumberAlloc
                    draftCandyAlloc = candyAlloc
                    draftToyAlloc = toyAlloc
                    draftLogisticsAlloc = logisticsAlloc
                    showSettings = 0
                Else
                    System
                End If
        End Select
        End If
        k = _KeyHit
    Loop

    Do While _MouseInput
        If showSchema = 0 And showSettings = 0 And tradeOpen = 0 And auditOpen = 0 And demolishOpen = 0 And menuConfirmOpen = 0 And crisisOpen = 0 Then
            If _MouseX < VIEW_W And _MouseY < VIEW_H And Not HudHit%(_MouseX, _MouseY) And Not buildPopup Then
                If _MouseWheel <> 0 Then ChangeMapZoom _MouseWheel, _MouseX, _MouseY
            End If
        End If
    Loop

    mx = _MouseX
    my = _MouseY
    mouseNow = _MouseButton(1)
    rightNow = _MouseButton(2)
    hoverBuild = 0
    If crisisOpen Then
        If mouseNow And Not mouseOld Then
            If my >= 358 And my <= 386 Then
                If (mx >= 535 And mx <= 630) Or (mx >= 650 And mx <= 745) Then crisisOpen = 0
            End If
        End If
        mouseOld = mouseNow: rightOld = rightNow
    Else
    If mx >= 1206 And mx <= 1253 And showSchema = 0 And showSettings = 0 And tradeOpen = 0 And auditOpen = 0 And demolishOpen = 0 And menuConfirmOpen = 0 And crisisOpen = 0 Then
        For i = 0 To 3
            If my >= 452 + i * 56 And my <= 499 + i * 56 Then
                Select Case i
                    Case 0: hoverBuild = 9
                    Case 1: hoverBuild = 10
                    Case 2: hoverBuild = 12
                    Case 3: hoverBuild = 11
                End Select
            End If
        Next
    End If
    If showSchema = 0 And showSettings = 0 And tradeOpen = 0 And auditOpen = 0 And demolishOpen = 0 And menuConfirmOpen = 0 And crisisOpen = 0 Then
        UpdateMapCamera
        PickTile39
        If HudHit%(mx, my) Then pickX = 0: pickY = 0
        If buildPopup Then
            pickX = 0: pickY = 0
            If mouseNow And Not mouseOld Then
                If mx >= popupX And mx < popupX + 278 And my >= popupY And my < popupY + 330 Then
                    i = (my - popupY) \ 30 + 1
                    If i <= 10 Then
                        hoverBuild = i
                        If i = 3 Then hoverBuild = 14
                        If i = 4 Then hoverBuild = 13
                        If i > 4 Then hoverBuild = i - 2
                    End If
                End If
                buildPopup = 0
            End If
        ElseIf hoverBuild = 0 Then
            If rightNow And Not rightOld And Not finished And pickX > 0 Then
                If terrain_building(pickX, pickY) >= 3 And terrain_building(pickX, pickY) <= 6 Then
                    notice = "Central warehouse protected"
                ElseIf terrain_building(pickX, pickY) <> 0 Then
                    demolishX = pickX: demolishY = pickY
                    demolishOpen = -1: selectedBuild = 0: dragAxis = 0
                    mouseOld = mouseNow
                End If
            End If
            If mouseNow And Not mouseOld And pickX > 0 And Not demolishOpen Then
                If selectedBuild = 0 Then
                    If terrain_building(pickX, pickY) = 7 Then
                        OpenTrade50 marketId(pickX, pickY)
                    ElseIf terrain_building(pickX, pickY) = 0 Then
                        popupX = mx: popupY = my
                        If popupX > 920 Then popupX = 920
                        If popupY > 350 Then popupY = 350
                        buildPopup = 1
                    End If
                Else
                    PlaceBuilding39
                    elfDirty = -1
                    selectedBuild = 0
                End If
            End If
        End If
    End If
    If demolishOpen Then
        hoverBuild = 0: pickX = 0: pickY = 0
        If mouseNow And Not mouseOld Then
            If my >= 358 And my <= 386 Then
                If mx >= 535 And mx <= 630 Then
                    pickX = demolishX: pickY = demolishY
                    RemoveBuilding39
                    elfDirty = -1
                    demolishOpen = 0: pickX = 0: pickY = 0
                ElseIf mx >= 650 And mx <= 745 Then
                    demolishOpen = 0
                End If
            End If
            mouseOld = mouseNow
        End If
    End If
    If menuConfirmOpen Then
        hoverBuild = 0: pickX = 0: pickY = 0
        If mouseNow And Not mouseOld Then
            If my >= 358 And my <= 386 Then
                If mx >= 535 And mx <= 630 Then
                    menuConfirmOpen = 0
                menuResult = MainMenu%
                If menuResult = 0 Then System
                GenerateTerrain
                If ec_level = .5 Then stockWood = START_WOOD_HARD Else stockWood = START_WOOD
    ResetGame39
    InitElf180
                selectedBuild = 0: buildPopup = 0
                mouseOld = _MouseButton(1)
                    endingShown14 = 0
                    mouseNow = _MouseButton(1)
                    rightNow = _MouseButton(2)
                ElseIf mx >= 650 And mx <= 745 Then
                    menuConfirmOpen = 0
                End If
            End If
            mouseOld = mouseNow
        End If
    End If
    rightOld = rightNow
    If mouseNow And Not mouseOld Then
        If hoverBuild > 0 And tradeOpen = 0 Then
            If hoverBuild <> 12 Then auditOpen = 0
            If hoverBuild <= 8 Or hoverBuild = 13 Or hoverBuild = 14 Then
                If selectedBuild = hoverBuild Then selectedBuild = 0 Else selectedBuild = hoverBuild
            Else
                selectedBuild = 0
            End If
            If hoverBuild = 9 Then
                showSettings = 0
                If showSchema = 1 Then
                    showSchema = 0
                Else
                    showSchema = 1
                End If
            ElseIf hoverBuild = 10 Then
                showSchema = 0
                If showSettings = 1 Then
                    draftPowerAlloc = powerAlloc: draftBerryAlloc = berryAlloc
    draftLumberAlloc = lumberAlloc
                    draftCandyAlloc = candyAlloc
                    draftToyAlloc = toyAlloc
                    draftLogisticsAlloc = logisticsAlloc
                    showSettings = 0
                Else
                    draftPowerAlloc = powerAlloc: draftBerryAlloc = berryAlloc
    draftLumberAlloc = lumberAlloc
                    draftCandyAlloc = candyAlloc
                    draftToyAlloc = toyAlloc
                    draftLogisticsAlloc = logisticsAlloc
                    showSettings = 1
                End If
            ElseIf hoverBuild = 12 Then
                showSchema = 0: showSettings = 0
                auditOpen = Not auditOpen
            ElseIf hoverBuild = 11 Then
                menuConfirmOpen = -1: dragAxis = 0
                mouseOld = mouseNow
            End If
        End If
    End If
    ' Workforce allocation sliders: one elf per click.
    ' Changes remain pending until ACCEPT is clicked.
    If mouseNow And Not mouseOld And showSchema = 1 Then
        If mx >= 790 And mx <= 920 And my >= 545 And my <= 573 Then
            showSchema = 0
        End If
    End If
    If mouseNow And Not mouseOld And showSettings = 1 Then
        If mx >= 310 And mx <= 610 And my >= 160 And my <= 182 Then
            If elfCount > 0 Then
                If mx > 310 + Int(300# * draftPowerAlloc / elfCount) Then
                    draftPowerAlloc = draftPowerAlloc + 1
                ElseIf mx < 310 + Int(300# * draftPowerAlloc / elfCount) Then
                    draftPowerAlloc = draftPowerAlloc - 1
                End If
            End If
            If draftPowerAlloc < 0 Then draftPowerAlloc = 0
            If draftPowerAlloc > elfCount - draftBerryAlloc - draftLumberAlloc - draftCandyAlloc - draftToyAlloc - draftLogisticsAlloc Then draftPowerAlloc = elfCount - draftBerryAlloc - draftLumberAlloc - draftCandyAlloc - draftToyAlloc - draftLogisticsAlloc
        ElseIf mx >= 310 And mx <= 610 And my >= 376 And my <= 398 Then
            If elfCount > 0 Then
                If mx > 310 + Int(300# * draftLumberAlloc / elfCount) Then
                    draftLumberAlloc = draftLumberAlloc + 1
                ElseIf mx < 310 + Int(300# * draftLumberAlloc / elfCount) Then
                    draftLumberAlloc = draftLumberAlloc - 1
                End If
            End If
            If draftLumberAlloc < 0 Then draftLumberAlloc = 0
            If draftLumberAlloc > elfCount - draftBerryAlloc - draftPowerAlloc - draftCandyAlloc - draftToyAlloc - draftLogisticsAlloc Then draftLumberAlloc = elfCount - draftBerryAlloc - draftPowerAlloc - draftCandyAlloc - draftToyAlloc - draftLogisticsAlloc
        ElseIf mx >= 310 And mx <= 610 And my >= 214 And my <= 236 Then
            If elfCount > 0 Then
                If mx > 310 + Int(300# * draftCandyAlloc / elfCount) Then
                    draftCandyAlloc = draftCandyAlloc + 1
                ElseIf mx < 310 + Int(300# * draftCandyAlloc / elfCount) Then
                    draftCandyAlloc = draftCandyAlloc - 1
                End If
            End If
            If draftCandyAlloc < 0 Then draftCandyAlloc = 0
            If draftCandyAlloc > elfCount - draftBerryAlloc - draftPowerAlloc - draftLumberAlloc - draftToyAlloc - draftLogisticsAlloc Then draftCandyAlloc = elfCount - draftBerryAlloc - draftPowerAlloc - draftLumberAlloc - draftToyAlloc - draftLogisticsAlloc
        ElseIf mx >= 310 And mx <= 610 And my >= 268 And my <= 290 Then
            If elfCount > 0 Then
                If mx > 310 + Int(300# * draftToyAlloc / elfCount) Then
                    draftToyAlloc = draftToyAlloc + 1
                ElseIf mx < 310 + Int(300# * draftToyAlloc / elfCount) Then
                    draftToyAlloc = draftToyAlloc - 1
                End If
            End If
            If draftToyAlloc < 0 Then draftToyAlloc = 0
            If draftToyAlloc > elfCount - draftBerryAlloc - draftPowerAlloc - draftLumberAlloc - draftCandyAlloc - draftLogisticsAlloc Then draftToyAlloc = elfCount - draftBerryAlloc - draftPowerAlloc - draftLumberAlloc - draftCandyAlloc - draftLogisticsAlloc
        ElseIf mx >= 310 And mx <= 610 And my >= 322 And my <= 344 Then
            If elfCount > 0 Then
                If mx > 310 + Int(300# * draftLogisticsAlloc / elfCount) Then
                    draftLogisticsAlloc = draftLogisticsAlloc + 1
                ElseIf mx < 310 + Int(300# * draftLogisticsAlloc / elfCount) Then
                    draftLogisticsAlloc = draftLogisticsAlloc - 1
                End If
            End If
            If draftLogisticsAlloc < 0 Then draftLogisticsAlloc = 0
            If draftLogisticsAlloc > elfCount - draftBerryAlloc - draftPowerAlloc - draftLumberAlloc - draftCandyAlloc - draftToyAlloc Then draftLogisticsAlloc = elfCount - draftBerryAlloc - draftPowerAlloc - draftLumberAlloc - draftCandyAlloc - draftToyAlloc
        ElseIf mx >= 310 And mx <= 610 And my >= 430 And my <= 452 Then
            If elfCount > 0 Then
                If mx > 310 + Int(300# * draftBerryAlloc / elfCount) Then
                    draftBerryAlloc = draftBerryAlloc + 1
                ElseIf mx < 310 + Int(300# * draftBerryAlloc / elfCount) Then
                    draftBerryAlloc = draftBerryAlloc - 1
                End If
            End If
            If draftBerryAlloc < 0 Then draftBerryAlloc = 0
            If draftBerryAlloc > elfCount - draftPowerAlloc - draftLumberAlloc - draftCandyAlloc - draftToyAlloc - draftLogisticsAlloc Then draftBerryAlloc = elfCount - draftPowerAlloc - draftLumberAlloc - draftCandyAlloc - draftToyAlloc - draftLogisticsAlloc
        ElseIf mx >= 490 And mx <= 620 And my >= 544 And my <= 572 Then
            powerAlloc = draftPowerAlloc: berryAlloc = draftBerryAlloc
            lumberAlloc = draftLumberAlloc
            candyAlloc = draftCandyAlloc
            toyAlloc = draftToyAlloc
            logisticsAlloc = draftLogisticsAlloc
            AllocateWorkers49
            showSettings = 0
        ElseIf mx >= 640 And mx <= 770 And my >= 544 And my <= 572 Then
            draftPowerAlloc = powerAlloc: draftBerryAlloc = berryAlloc
    draftLumberAlloc = lumberAlloc
            draftCandyAlloc = candyAlloc
            draftToyAlloc = toyAlloc
            draftLogisticsAlloc = logisticsAlloc
            showSettings = 0
        End If
    End If
    If showSchema = 0 And showSettings = 0 And tradeOpen = 0 And auditOpen = 0 And demolishOpen = 0 And menuConfirmOpen = 0 And crisisOpen = 0 Then
        If selectedBuild >= 9 And selectedBuild <> 13 And selectedBuild <> 14 Then selectedBuild = 0
    End If
    If mouseNow And Not mouseOld Then
        If tradeOpen Then TradeClick50
        If auditOpen And mx >= 690 And mx <= 820 And my >= 600 And my <= 628 Then auditOpen = 0
    End If
    mouseOld = mouseNow
    End If

    CheckCrisis170
    TickReindeer150
    TickElf180
    TickClock39
    CheckCrisis170
    If finished And endingShown14 = 0 Then
        endingShown14 = -1
        ShowEnding14
        mouseOld = _MouseButton(1)
    End If
    windowTitle = "NPM v1.8 | MAP: " + NPMMapDifficultyName$(map_level) + " | ECONOMY: x" + LTrim$(Str$(ec_level))
    elfDebugActive = 0
    For elfDebugIndex = 1 To elfSlots
        If elfN(elfDebugIndex) > 0 Then elfDebugActive = elfDebugActive + 1
    Next
    windowTitle = windowTitle + " | ELF: " + LTrim$(Str$(elfDebugActive)) + "/" + LTrim$(Str$(elfSlots)) + " POP: " + LTrim$(Str$(elfCount))
    If notice <> "" Then windowTitle = windowTitle + " | " + notice
    If windowTitle <> previousTitle Then
        _Title windowTitle
        previousTitle = windowTitle
    End If
    Cls , _RGB32(242, 248, 253)

    windPhase = Int(Timer * 6) Mod 8
    
    DrawMapArea
    DrawOrderBars
    DrawSidebar
    If showSchema = 1 Then DrawProductionSchema
    If showSettings = 1 Then DrawWorkforceSettings
    If tradeOpen Then DrawTrade50
    If auditOpen Then DrawAudit50
    DrawFooter
    If Not demolishOpen And Not menuConfirmOpen And Not crisisOpen Then DrawBuildingTip49
    If demolishOpen Or menuConfirmOpen Then DrawDemolish11
    If crisisOpen Then DrawCrisis170

    fpsFrames = fpsFrames + 1
    If Timer < fpsStamp Then fpsStamp = Timer: fpsFrames = 0
    If Timer - fpsStamp >= 1 Then
        fpsValue = Int(fpsFrames / (Timer - fpsStamp) + .5)
        fpsFrames = 0
        fpsStamp = Timer
    End If

    Color _RGB32(65, 165, 85)
    Call PrintTransparent(SW - 90, SH - 17, "FPS: " + LTrim$(Str$(fpsValue)))
    _Display
Loop

' Embedded menu background image data
'$Include:'NPM_Menu_Background.bi'
'$Include:'NPM_Elf_Cabin.bi'
'$Include:'NPM_Lumberjack.bi'
'$Include:'NPM_Base.bi'
'$Include:'NPM_Crates.bi'
'$Include:'NPM_Yard.bi'
'$Include:'NPM_Airport_End.bi'
'$Include:'NPM_Airport_Middle.bi'
'$Include:'NPM_Airport_Start.bi'
'$Include:'NPM_Warehouse.bi'
'$Include:'NPM_Candy_Factory.bi'
'$Include:'NPM_Toy_Factory.bi'
'$Include:'NPM_Trade_Center.bi'
'$Include:'NPM_Love_Cabin.bi'
'$Include:'NPM_Power_Plant.bi'
'$Include:'NPM_Spruce.bi'
'$Include:'NPM_Ending.bi'
'$Include:'NPM_Reindeer.bi'
'$Include:'NPM_Elf.bi'

Sub DrawMapArea
    Dim srcW As Long, srcH As Long, previousDest As Long
    If mapView >= -1 Then mapView = _NewImage(VIEW_W, VIEW_H, 32)
    previousDest = _Dest
    _Dest mapView
    srcW = Int(VIEW_W * 2 / mapZoom): srcH = Int(VIEW_H * 2 / mapZoom)
    _PutImage (0, 0)-(VIEW_W - 1, VIEW_H - 1), terrainImage, , (Int(camX), Int(camY))-(Int(camX) + srcW - 1, Int(camY) + srcH - 1)
    DrawPreview39 srcW, srcH
    _Blend
    DrawVisibleTrees srcW, srcH
    DrawSantaFlights77 srcW, srcH
    DrawSnow137
    _Dest previousDest
    _PutImage (0, 0), mapView
    DrawMapScrollbars
    DrawCalendar39
    Line (MAP_W - 1, 0)-(MAP_W - 1, SH - 21), _RGB32(178, 204, 224)
End Sub

Sub DrawOrderBars
    Dim bx As Long, by As Long, bw As Long, i As Integer, y As Long
    Dim names(1 To 2) As String
    Dim target As Long, produced As Long, shipped As Long
    Dim producedWidth As Long, shippedWidth As Long, barX As Long
    names(1) = "SWEETS ORDER PROGRESS"
    names(2) = "TOYS ORDER PROGRESS"
    bx = 18: by = 620: bw = 180: barX = bx + 184
    _Blend
    Line (bx - 8, by - 8)-(bx + 488, by + 48), _RGBA32(226, 239, 249, 204), BF
    Line (bx - 8, by - 8)-(bx + 488, by + 48), _RGB32(0, 0, 0), B
    For i = 1 To 2
        If i = 1 Then
            target = orderCandy: shipped = shippedCandy: produced = stockCandy + shipped
        Else
            target = orderToys: shipped = shippedToys: produced = stockToys + shipped
        End If
        producedWidth = 0: shippedWidth = 0
        If target > 0 Then
            producedWidth = Int((bw - 1) * produced / target)
            shippedWidth = Int((bw - 1) * shipped / target)
        End If
        If producedWidth > bw - 1 Then producedWidth = bw - 1
        If shippedWidth > bw - 1 Then shippedWidth = bw - 1
        y = by + (i - 1) * 24
        Color _RGB32(0, 0, 0)
        PrintTransparent bx, y, names(i)
        Line (barX, y)-(barX + bw, y + 14), _RGBA32(215, 230, 241, 160), BF
        If producedWidth > 0 Then Line (barX + 1, y + 1)-(barX + producedWidth, y + 13), _RGBA32(49, 95, 133, 90), BF
        If shippedWidth > 0 Then Line (barX + 1, y + 1)-(barX + shippedWidth, y + 13), _RGB32(49, 95, 133), BF
        Line (barX, y)-(barX + bw, y + 14), _RGB32(180, 205, 224), B
        Color _RGB32(0, 0, 0)
        PrintTransparent barX + bw + 8, y, LTrim$(Str$(produced)) + "/" + LTrim$(Str$(target))
    Next
End Sub

Function HudHit% (hx As Long, hy As Long)
    HudHit% = 0
    If hx >= 698 And hx <= 1253 And hy >= 8 And hy <= 42 Then HudHit% = -1
    If hx >= 1077 And hx <= 1253 And hy >= 50 And hy <= 187 Then HudHit% = -1
    If hx >= 1206 And hx <= 1253 And hy >= 452 And hy <= 667 Then HudHit% = -1
    If hx >= 10 And hx <= 506 And hy >= 612 And hy <= 668 Then HudHit% = -1
End Function

Sub DrawSidebar
    Dim j As Integer, bid As Integer, yy As Long, xx As Long, cx As Long, cy As Long, ang As Double
    Dim ink As _Unsigned Long, vals(1 To 6) As String, names(1 To 6) As String, tips(0 To 3) As String
    ink = _RGB32(39, 72, 101)
    vals(1) = Money54$(coins): vals(2) = LTrim$(Str$(elfCount)): vals(3) = LTrim$(Str$(stockWood)): vals(4) = LTrim$(Str$(stockSugar)): vals(5) = LTrim$(Str$(stockMetal))
    names(1) = "Budget": names(2) = "Elves": names(3) = "Wood": names(4) = "Sugar": names(5) = "Metal": names(6) = "Berry": vals(6) = LTrim$(Str$(berryUnits / 5))
    _Blend
    Line (698, 8)-(1253, 42), _RGBA32(247, 251, 255, 238), BF
    Line (698, 8)-(1253, 42), _RGB32(0, 0, 0), B
    For j = 1 To 6
        xx = 706 + (j - 1) * 92
        Color _RGB32(0, 0, 0)
        PrintTransparent xx, 10, names(j)
        Color ink
        If (j = 1 And coins <= 0) Or (j = 2 And elfCount <= 0) Or (j = 3 And stockWood <= 0) Or (j = 4 And stockSugar <= 0) Or (j = 5 And stockMetal <= 0) Or (j = 6 And berryUnits <= 0) Then Color _RGB32(220, 0, 0)
        PrintTransparent xx, 26, vals(j)
    Next
    tips(0) = "Production chain": tips(1) = "Workforce Allocation": tips(2) = "Financial audit": tips(3) = "Main Menu"
    For j = 0 To 3
        yy = 452 + j * 56: cx = 1230: cy = yy + 24
        Select Case j
            Case 0: bid = 9
            Case 1: bid = 10
            Case 2: bid = 12
            Case 3: bid = 11
        End Select
        Line (1206, yy)-(1253, yy + 47), _RGBA32(226, 239, 249, 204), BF
        If hoverBuild = bid Then Line (1206, yy)-(1253, yy + 47), _RGBA32(160, 195, 220, 204), BF
        Line (1206, yy)-(1253, yy + 47), ink, B
        DrawHudIcon11 j, cx, cy
        If hoverBuild = bid Then
            xx = 1198 - 192
            Line (xx, yy + 12)-(1198, yy + 35), _RGBA32(39, 72, 101, 204), BF
            Color _RGB32(239, 246, 252): PrintTransparent xx + (193 - _PrintWidth(tips(j))) \ 2, yy + 16, tips(j)
        End If
    Next
    If buildPopup And showSchema = 0 And showSettings = 0 And tradeOpen = 0 And auditOpen = 0 And demolishOpen = 0 And menuConfirmOpen = 0 And crisisOpen = 0 Then
        names(1) = "Elf cabin": names(2) = "Lumber camp": names(3) = "Candy factory": names(4) = "Toy factory": names(5) = "Trade Center"
        For j = 1 To 11
            bid = j
            If j = 3 Then bid = 14
            If j = 4 Then bid = 13
            If j > 4 Then bid = j - 2
            Select Case bid
                Case 1 To 5: tips(0) = names(bid)
                Case 6: tips(0) = "Warehouse"
                Case 7: tips(0) = "Santa Airport"
                Case 8: tips(0) = "Love Cabin"
                Case 13: tips(0) = "Power Plant"
                Case 14: tips(0) = "Berry Picker Hut"
                Case Else: tips(0) = "Cancel"
            End Select
            If j < 11 Then tips(0) = tips(0) + " [" + LTrim$(Str$(BuildingWoodCost&(bid))) + "W/" + LTrim$(Str$(BuildingCoinCost&(bid))) + "C]"
            yy = popupY + (j - 1) * 30
            DrawButton popupX, yy, popupX + 277, yy + 29, tips(0), 0, (mx >= popupX And mx < popupX + 278 And my >= yy And my < yy + 30)
        Next
        Line (popupX, popupY)-(popupX + 277, popupY + 329), _RGB32(0, 0, 0), B
    End If
End Sub

Sub DrawDemolish11
    _Blend
    Line (520, 318)-(760, 400), _RGBA32(247, 251, 255, 238), BF
    Line (520, 318)-(760, 400), _RGB32(0, 0, 0), B
    Color _RGB32(0, 0, 0)
    Dim confirmTitle As String
    confirmTitle = "Demolish - are you sure?"
    If menuConfirmOpen Then confirmTitle = "Back to Main Menu"
    PrintTransparent 640 - _PrintWidth(confirmTitle) \ 2, 330, confirmTitle
    DrawButton 535, 358, 630, 386, "Yes", 0, (mx >= 535 And mx <= 630 And my >= 358 And my <= 386)
    DrawButton 650, 358, 745, 386, "No", 0, (mx >= 650 And mx <= 745 And my >= 358 And my <= 386)
End Sub

Sub DrawHudIcon11 (iconId As Integer, ix As Long, iy As Long)
    Static cached(0 To 3) As Long
    Dim oldDest As Long
    If cached(iconId) = 0 Then
        oldDest = _Dest
        cached(iconId) = _NewImage(40, 40, 32)
        _Dest cached(iconId)
        _DontBlend
        Cls , _RGBA32(0, 0, 0, 0)
        Select Case iconId
            Case 0
                Line (33,6)-(34,6), _RGB32(39, 72, 101), BF
                Line (22,7)-(24,7), _RGB32(39, 72, 101), BF
                Line (27,7)-(27,7), _RGB32(39, 72, 101), BF
                Line (32,7)-(35,7), _RGB32(39, 72, 101), BF
                Line (20,8)-(29,8), _RGB32(39, 72, 101), BF
                Line (31,8)-(35,8), _RGB32(39, 72, 101), BF
                Line (19,9)-(35,9), _RGB32(39, 72, 101), BF
                Line (17,10)-(33,10), _RGB32(39, 72, 101), BF
                Line (16,11)-(21,11), _RGB32(39, 72, 101), BF
                Line (23,11)-(23,11), _RGB32(39, 72, 101), BF
                Line (26,11)-(32,11), _RGB32(39, 72, 101), BF
                Line (15,12)-(20,12), _RGB32(39, 72, 101), BF
                Line (26,12)-(32,12), _RGB32(39, 72, 101), BF
                Line (14,13)-(19,13), _RGB32(39, 72, 101), BF
                Line (25,13)-(32,13), _RGB32(39, 72, 101), BF
                Line (13,14)-(18,14), _RGB32(39, 72, 101), BF
                Line (23,14)-(33,14), _RGB32(39, 72, 101), BF
                Line (11,15)-(17,15), _RGB32(39, 72, 101), BF
                Line (22,15)-(27,15), _RGB32(39, 72, 101), BF
                Line (29,15)-(32,15), _RGB32(39, 72, 101), BF
                Line (10,16)-(15,16), _RGB32(39, 72, 101), BF
                Line (21,16)-(26,16), _RGB32(39, 72, 101), BF
                Line (30,16)-(33,16), _RGB32(39, 72, 101), BF
                Line (9,17)-(14,17), _RGB32(39, 72, 101), BF
                Line (22,17)-(25,17), _RGB32(39, 72, 101), BF
                Line (29,17)-(33,17), _RGB32(39, 72, 101), BF
                Line (8,18)-(13,18), _RGB32(39, 72, 101), BF
                Line (23,18)-(24,18), _RGB32(39, 72, 101), BF
                Line (29,18)-(32,18), _RGB32(39, 72, 101), BF
                Line (8,19)-(12,19), _RGB32(39, 72, 101), BF
                Line (23,19)-(23,19), _RGB32(39, 72, 101), BF
                Line (28,19)-(32,19), _RGB32(39, 72, 101), BF
                Line (7,20)-(11,20), _RGB32(39, 72, 101), BF
                Line (16,20)-(16,20), _RGB32(39, 72, 101), BF
                Line (27,20)-(31,20), _RGB32(39, 72, 101), BF
                Line (7,21)-(10,21), _RGB32(39, 72, 101), BF
                Line (15,21)-(16,21), _RGB32(39, 72, 101), BF
                Line (26,21)-(31,21), _RGB32(39, 72, 101), BF
                Line (6,22)-(10,22), _RGB32(39, 72, 101), BF
                Line (14,22)-(17,22), _RGB32(39, 72, 101), BF
                Line (25,22)-(30,22), _RGB32(39, 72, 101), BF
                Line (6,23)-(9,23), _RGB32(39, 72, 101), BF
                Line (13,23)-(18,23), _RGB32(39, 72, 101), BF
                Line (24,23)-(29,23), _RGB32(39, 72, 101), BF
                Line (7,24)-(10,24), _RGB32(39, 72, 101), BF
                Line (12,24)-(17,24), _RGB32(39, 72, 101), BF
                Line (22,24)-(28,24), _RGB32(39, 72, 101), BF
                Line (6,25)-(16,25), _RGB32(39, 72, 101), BF
                Line (21,25)-(26,25), _RGB32(39, 72, 101), BF
                Line (7,26)-(14,26), _RGB32(39, 72, 101), BF
                Line (20,26)-(25,26), _RGB32(39, 72, 101), BF
                Line (7,27)-(13,27), _RGB32(39, 72, 101), BF
                Line (19,27)-(24,27), _RGB32(39, 72, 101), BF
                Line (7,28)-(13,28), _RGB32(39, 72, 101), BF
                Line (16,28)-(16,28), _RGB32(39, 72, 101), BF
                Line (18,28)-(23,28), _RGB32(39, 72, 101), BF
                Line (6,29)-(22,29), _RGB32(39, 72, 101), BF
                Line (4,30)-(20,30), _RGB32(39, 72, 101), BF
                Line (4,31)-(8,31), _RGB32(39, 72, 101), BF
                Line (10,31)-(19,31), _RGB32(39, 72, 101), BF
                Line (4,32)-(7,32), _RGB32(39, 72, 101), BF
                Line (12,32)-(12,32), _RGB32(39, 72, 101), BF
                Line (15,32)-(17,32), _RGB32(39, 72, 101), BF
                Line (5,33)-(6,33), _RGB32(39, 72, 101), BF
            Case 1
                Line (14,2)-(14,2), _RGB32(39, 72, 101), BF
                Line (25,2)-(25,2), _RGB32(39, 72, 101), BF
                Line (12,3)-(14,3), _RGB32(39, 72, 101), BF
                Line (25,3)-(27,3), _RGB32(39, 72, 101), BF
                Line (11,4)-(15,4), _RGB32(39, 72, 101), BF
                Line (24,4)-(28,4), _RGB32(39, 72, 101), BF
                Line (9,5)-(15,5), _RGB32(39, 72, 101), BF
                Line (24,5)-(30,5), _RGB32(39, 72, 101), BF
                Line (7,6)-(16,6), _RGB32(39, 72, 101), BF
                Line (23,6)-(32,6), _RGB32(39, 72, 101), BF
                Line (8,7)-(31,7), _RGB32(39, 72, 101), BF
                Line (8,8)-(31,8), _RGB32(39, 72, 101), BF
                Line (9,9)-(30,9), _RGB32(39, 72, 101), BF
                Line (10,10)-(29,10), _RGB32(39, 72, 101), BF
                Line (10,11)-(29,11), _RGB32(39, 72, 101), BF
                Line (10,12)-(29,12), _RGB32(39, 72, 101), BF
                Line (9,13)-(30,13), _RGB32(39, 72, 101), BF
                Line (8,14)-(17,14), _RGB32(39, 72, 101), BF
                Line (22,14)-(31,14), _RGB32(39, 72, 101), BF
                Line (8,15)-(15,15), _RGB32(39, 72, 101), BF
                Line (24,15)-(31,15), _RGB32(39, 72, 101), BF
                Line (1,16)-(14,16), _RGB32(39, 72, 101), BF
                Line (25,16)-(38,16), _RGB32(39, 72, 101), BF
                Line (1,17)-(14,17), _RGB32(39, 72, 101), BF
                Line (25,17)-(38,17), _RGB32(39, 72, 101), BF
                Line (1,18)-(13,18), _RGB32(39, 72, 101), BF
                Line (26,18)-(38,18), _RGB32(39, 72, 101), BF
                Line (1,19)-(13,19), _RGB32(39, 72, 101), BF
                Line (26,19)-(38,19), _RGB32(39, 72, 101), BF
                Line (2,20)-(13,20), _RGB32(39, 72, 101), BF
                Line (26,20)-(38,20), _RGB32(39, 72, 101), BF
                Line (2,21)-(13,21), _RGB32(39, 72, 101), BF
                Line (26,21)-(38,21), _RGB32(39, 72, 101), BF
                Line (2,22)-(14,22), _RGB32(39, 72, 101), BF
                Line (25,22)-(38,22), _RGB32(39, 72, 101), BF
                Line (2,23)-(14,23), _RGB32(39, 72, 101), BF
                Line (25,23)-(38,23), _RGB32(39, 72, 101), BF
                Line (2,24)-(15,24), _RGB32(39, 72, 101), BF
                Line (24,24)-(38,24), _RGB32(39, 72, 101), BF
                Line (8,25)-(17,25), _RGB32(39, 72, 101), BF
                Line (22,25)-(31,25), _RGB32(39, 72, 101), BF
                Line (9,26)-(30,26), _RGB32(39, 72, 101), BF
                Line (10,27)-(29,27), _RGB32(39, 72, 101), BF
                Line (10,28)-(29,28), _RGB32(39, 72, 101), BF
                Line (10,29)-(29,29), _RGB32(39, 72, 101), BF
                Line (9,30)-(30,30), _RGB32(39, 72, 101), BF
                Line (8,31)-(31,31), _RGB32(39, 72, 101), BF
                Line (8,32)-(31,32), _RGB32(39, 72, 101), BF
                Line (7,33)-(16,33), _RGB32(39, 72, 101), BF
                Line (23,33)-(32,33), _RGB32(39, 72, 101), BF
                Line (9,34)-(15,34), _RGB32(39, 72, 101), BF
                Line (24,34)-(30,34), _RGB32(39, 72, 101), BF
                Line (11,35)-(15,35), _RGB32(39, 72, 101), BF
                Line (24,35)-(28,35), _RGB32(39, 72, 101), BF
                Line (12,36)-(14,36), _RGB32(39, 72, 101), BF
                Line (25,36)-(27,36), _RGB32(39, 72, 101), BF
                Line (14,37)-(14,37), _RGB32(39, 72, 101), BF
                Line (25,37)-(25,37), _RGB32(39, 72, 101), BF
            Case 2
                Line (32, 3)-(34, 3), _RGBA32(39, 72, 101, 255), BF
                Line (31, 4)-(35, 4), _RGBA32(39, 72, 101, 255), BF
                Line (5, 5)-(6, 5), _RGBA32(39, 72, 101, 255), BF
                Line (31, 5)-(35, 5), _RGBA32(39, 72, 101, 255), BF
                Line (5, 6)-(6, 6), _RGBA32(39, 72, 101, 255), BF
                Line (31, 6)-(35, 6), _RGBA32(39, 72, 101, 255), BF
                Line (5, 7)-(6, 7), _RGBA32(39, 72, 101, 255), BF
                Line (31, 7)-(34, 7), _RGBA32(39, 72, 101, 255), BF
                Line (5, 8)-(6, 8), _RGBA32(39, 72, 101, 255), BF
                Line (29, 8)-(29, 8), _RGBA32(160, 185, 203, 255), BF
                Line (30, 8)-(31, 8), _RGBA32(39, 72, 101, 255), BF
                Line (32, 8)-(33, 8), _RGBA32(160, 185, 203, 255), BF
                Line (5, 9)-(6, 9), _RGBA32(39, 72, 101, 255), BF
                Line (29, 9)-(31, 9), _RGBA32(39, 72, 101, 255), BF
                Line (32, 9)-(33, 9), _RGBA32(92, 125, 151, 255), BF
                Line (5, 10)-(6, 10), _RGBA32(39, 72, 101, 255), BF
                Line (28, 10)-(30, 10), _RGBA32(39, 72, 101, 255), BF
                Line (31, 10)-(33, 10), _RGBA32(92, 125, 151, 255), BF
                Line (5, 11)-(6, 11), _RGBA32(39, 72, 101, 255), BF
                Line (16, 11)-(18, 11), _RGBA32(39, 72, 101, 255), BF
                Line (28, 11)-(29, 11), _RGBA32(39, 72, 101, 255), BF
                Line (30, 11)-(33, 11), _RGBA32(92, 125, 151, 255), BF
                Line (5, 12)-(6, 12), _RGBA32(39, 72, 101, 255), BF
                Line (15, 12)-(19, 12), _RGBA32(39, 72, 101, 255), BF
                Line (27, 12)-(28, 12), _RGBA32(39, 72, 101, 255), BF
                Line (29, 12)-(33, 12), _RGBA32(92, 125, 151, 255), BF
                Line (5, 13)-(6, 13), _RGBA32(39, 72, 101, 255), BF
                Line (15, 13)-(19, 13), _RGBA32(39, 72, 101, 255), BF
                Line (26, 13)-(28, 13), _RGBA32(39, 72, 101, 255), BF
                Line (29, 13)-(33, 13), _RGBA32(92, 125, 151, 255), BF
                Line (5, 14)-(6, 14), _RGBA32(39, 72, 101, 255), BF
                Line (15, 14)-(19, 14), _RGBA32(39, 72, 101, 255), BF
                Line (25, 14)-(27, 14), _RGBA32(39, 72, 101, 255), BF
                Line (29, 14)-(33, 14), _RGBA32(92, 125, 151, 255), BF
                Line (5, 15)-(6, 15), _RGBA32(39, 72, 101, 255), BF
                Line (14, 15)-(20, 15), _RGBA32(39, 72, 101, 255), BF
                Line (23, 15)-(26, 15), _RGBA32(39, 72, 101, 255), BF
                Line (29, 15)-(33, 15), _RGBA32(92, 125, 151, 255), BF
                Line (5, 16)-(6, 16), _RGBA32(39, 72, 101, 255), BF
                Line (14, 16)-(15, 16), _RGBA32(39, 72, 101, 255), BF
                Line (16, 16)-(19, 16), _RGBA32(160, 185, 203, 255), BF
                Line (21, 16)-(26, 16), _RGBA32(39, 72, 101, 255), BF
                Line (29, 16)-(33, 16), _RGBA32(92, 125, 151, 255), BF
                Line (5, 17)-(6, 17), _RGBA32(39, 72, 101, 255), BF
                Line (13, 17)-(15, 17), _RGBA32(39, 72, 101, 255), BF
                Line (16, 17)-(19, 17), _RGBA32(92, 125, 151, 255), BF
                Line (22, 17)-(26, 17), _RGBA32(39, 72, 101, 255), BF
                Line (29, 17)-(33, 17), _RGBA32(92, 125, 151, 255), BF
                Line (5, 18)-(6, 18), _RGBA32(39, 72, 101, 255), BF
                Line (12, 18)-(14, 18), _RGBA32(39, 72, 101, 255), BF
                Line (15, 18)-(19, 18), _RGBA32(92, 125, 151, 255), BF
                Line (22, 18)-(26, 18), _RGBA32(39, 72, 101, 255), BF
                Line (29, 18)-(33, 18), _RGBA32(92, 125, 151, 255), BF
                Line (5, 19)-(6, 19), _RGBA32(39, 72, 101, 255), BF
                Line (11, 19)-(13, 19), _RGBA32(39, 72, 101, 255), BF
                Line (15, 19)-(19, 19), _RGBA32(92, 125, 151, 255), BF
                Line (23, 19)-(25, 19), _RGBA32(39, 72, 101, 255), BF
                Line (29, 19)-(33, 19), _RGBA32(92, 125, 151, 255), BF
                Line (5, 20)-(6, 20), _RGBA32(39, 72, 101, 255), BF
                Line (9, 20)-(12, 20), _RGBA32(39, 72, 101, 255), BF
                Line (15, 20)-(19, 20), _RGBA32(92, 125, 151, 255), BF
                Line (22, 20)-(26, 20), _RGBA32(160, 185, 203, 255), BF
                Line (29, 20)-(33, 20), _RGBA32(92, 125, 151, 255), BF
                Line (5, 21)-(6, 21), _RGBA32(39, 72, 101, 255), BF
                Line (8, 21)-(12, 21), _RGBA32(39, 72, 101, 255), BF
                Line (15, 21)-(19, 21), _RGBA32(92, 125, 151, 255), BF
                Line (22, 21)-(26, 21), _RGBA32(92, 125, 151, 255), BF
                Line (29, 21)-(33, 21), _RGBA32(92, 125, 151, 255), BF
                Line (5, 22)-(6, 22), _RGBA32(39, 72, 101, 255), BF
                Line (8, 22)-(12, 22), _RGBA32(39, 72, 101, 255), BF
                Line (15, 22)-(19, 22), _RGBA32(92, 125, 151, 255), BF
                Line (22, 22)-(26, 22), _RGBA32(92, 125, 151, 255), BF
                Line (29, 22)-(33, 22), _RGBA32(92, 125, 151, 255), BF
                Line (5, 23)-(6, 23), _RGBA32(39, 72, 101, 255), BF
                Line (8, 23)-(12, 23), _RGBA32(39, 72, 101, 255), BF
                Line (15, 23)-(19, 23), _RGBA32(92, 125, 151, 255), BF
                Line (22, 23)-(26, 23), _RGBA32(92, 125, 151, 255), BF
                Line (29, 23)-(33, 23), _RGBA32(92, 125, 151, 255), BF
                Line (5, 24)-(6, 24), _RGBA32(39, 72, 101, 255), BF
                Line (8, 24)-(8, 24), _RGBA32(92, 125, 151, 255), BF
                Line (9, 24)-(11, 24), _RGBA32(39, 72, 101, 255), BF
                Line (12, 24)-(12, 24), _RGBA32(92, 125, 151, 255), BF
                Line (15, 24)-(19, 24), _RGBA32(92, 125, 151, 255), BF
                Line (22, 24)-(26, 24), _RGBA32(92, 125, 151, 255), BF
                Line (29, 24)-(33, 24), _RGBA32(92, 125, 151, 255), BF
                Line (5, 25)-(6, 25), _RGBA32(39, 72, 101, 255), BF
                Line (8, 25)-(12, 25), _RGBA32(92, 125, 151, 255), BF
                Line (15, 25)-(19, 25), _RGBA32(92, 125, 151, 255), BF
                Line (22, 25)-(26, 25), _RGBA32(92, 125, 151, 255), BF
                Line (29, 25)-(33, 25), _RGBA32(92, 125, 151, 255), BF
                Line (5, 26)-(6, 26), _RGBA32(39, 72, 101, 255), BF
                Line (8, 26)-(12, 26), _RGBA32(92, 125, 151, 255), BF
                Line (15, 26)-(19, 26), _RGBA32(92, 125, 151, 255), BF
                Line (22, 26)-(26, 26), _RGBA32(92, 125, 151, 255), BF
                Line (29, 26)-(33, 26), _RGBA32(92, 125, 151, 255), BF
                Line (5, 27)-(6, 27), _RGBA32(39, 72, 101, 255), BF
                Line (8, 27)-(12, 27), _RGBA32(92, 125, 151, 255), BF
                Line (15, 27)-(19, 27), _RGBA32(92, 125, 151, 255), BF
                Line (22, 27)-(26, 27), _RGBA32(92, 125, 151, 255), BF
                Line (29, 27)-(33, 27), _RGBA32(92, 125, 151, 255), BF
                Line (5, 28)-(6, 28), _RGBA32(39, 72, 101, 255), BF
                Line (8, 28)-(12, 28), _RGBA32(92, 125, 151, 255), BF
                Line (15, 28)-(19, 28), _RGBA32(92, 125, 151, 255), BF
                Line (22, 28)-(26, 28), _RGBA32(92, 125, 151, 255), BF
                Line (29, 28)-(33, 28), _RGBA32(92, 125, 151, 255), BF
                Line (5, 29)-(6, 29), _RGBA32(39, 72, 101, 255), BF
                Line (8, 29)-(12, 29), _RGBA32(92, 125, 151, 255), BF
                Line (15, 29)-(19, 29), _RGBA32(92, 125, 151, 255), BF
                Line (22, 29)-(26, 29), _RGBA32(92, 125, 151, 255), BF
                Line (29, 29)-(33, 29), _RGBA32(92, 125, 151, 255), BF
                Line (5, 30)-(6, 30), _RGBA32(39, 72, 101, 255), BF
                Line (8, 30)-(12, 30), _RGBA32(92, 125, 151, 255), BF
                Line (15, 30)-(19, 30), _RGBA32(92, 125, 151, 255), BF
                Line (22, 30)-(26, 30), _RGBA32(92, 125, 151, 255), BF
                Line (29, 30)-(33, 30), _RGBA32(92, 125, 151, 255), BF
                Line (5, 31)-(6, 31), _RGBA32(39, 72, 101, 255), BF
                Line (8, 31)-(12, 31), _RGBA32(92, 125, 151, 255), BF
                Line (15, 31)-(19, 31), _RGBA32(92, 125, 151, 255), BF
                Line (22, 31)-(26, 31), _RGBA32(92, 125, 151, 255), BF
                Line (29, 31)-(33, 31), _RGBA32(92, 125, 151, 255), BF
                Line (5, 32)-(6, 32), _RGBA32(39, 72, 101, 255), BF
                Line (8, 32)-(12, 32), _RGBA32(92, 125, 151, 255), BF
                Line (15, 32)-(19, 32), _RGBA32(92, 125, 151, 255), BF
                Line (22, 32)-(26, 32), _RGBA32(92, 125, 151, 255), BF
                Line (29, 32)-(33, 32), _RGBA32(92, 125, 151, 255), BF
                Line (5, 33)-(6, 33), _RGBA32(39, 72, 101, 255), BF
                Line (8, 33)-(12, 33), _RGBA32(92, 125, 151, 255), BF
                Line (15, 33)-(19, 33), _RGBA32(92, 125, 151, 255), BF
                Line (22, 33)-(26, 33), _RGBA32(92, 125, 151, 255), BF
                Line (29, 33)-(33, 33), _RGBA32(92, 125, 151, 255), BF
                Line (5, 34)-(6, 34), _RGBA32(39, 72, 101, 255), BF
                Line (5, 35)-(36, 35), _RGBA32(39, 72, 101, 255), BF
                Line (5, 36)-(36, 36), _RGBA32(39, 72, 101, 255), BF
            Case 3
                Line (10, 4)-(33, 4), _RGBA32(39, 72, 101, 255), BF
                Line (9, 5)-(34, 5), _RGBA32(39, 72, 101, 255), BF
                Line (9, 6)-(11, 6), _RGBA32(39, 72, 101, 255), BF
                Line (12, 6)-(31, 6), _RGBA32(160, 185, 203, 255), BF
                Line (32, 6)-(34, 6), _RGBA32(39, 72, 101, 255), BF
                Line (9, 7)-(11, 7), _RGBA32(39, 72, 101, 255), BF
                Line (12, 7)-(13, 7), _RGBA32(160, 185, 203, 255), BF
                Line (14, 7)-(30, 7), _RGBA32(220, 233, 241, 255), BF
                Line (31, 7)-(31, 7), _RGBA32(160, 185, 203, 255), BF
                Line (32, 7)-(34, 7), _RGBA32(39, 72, 101, 255), BF
                Line (6, 8)-(12, 8), _RGBA32(39, 72, 101, 255), BF
                Line (13, 8)-(13, 8), _RGBA32(160, 185, 203, 255), BF
                Line (14, 8)-(30, 8), _RGBA32(220, 233, 241, 255), BF
                Line (31, 8)-(31, 8), _RGBA32(160, 185, 203, 255), BF
                Line (32, 8)-(34, 8), _RGBA32(39, 72, 101, 255), BF
                Line (5, 9)-(13, 9), _RGBA32(39, 72, 101, 255), BF
                Line (14, 9)-(30, 9), _RGBA32(220, 233, 241, 255), BF
                Line (31, 9)-(31, 9), _RGBA32(160, 185, 203, 255), BF
                Line (32, 9)-(34, 9), _RGBA32(39, 72, 101, 255), BF
                Line (5, 10)-(13, 10), _RGBA32(39, 72, 101, 255), BF
                Line (14, 10)-(30, 10), _RGBA32(220, 233, 241, 255), BF
                Line (31, 10)-(31, 10), _RGBA32(160, 185, 203, 255), BF
                Line (32, 10)-(34, 10), _RGBA32(39, 72, 101, 255), BF
                Line (6, 11)-(12, 11), _RGBA32(39, 72, 101, 255), BF
                Line (13, 11)-(13, 11), _RGBA32(160, 185, 203, 255), BF
                Line (14, 11)-(30, 11), _RGBA32(220, 233, 241, 255), BF
                Line (31, 11)-(31, 11), _RGBA32(160, 185, 203, 255), BF
                Line (32, 11)-(34, 11), _RGBA32(39, 72, 101, 255), BF
                Line (9, 12)-(11, 12), _RGBA32(39, 72, 101, 255), BF
                Line (12, 12)-(13, 12), _RGBA32(160, 185, 203, 255), BF
                Line (14, 12)-(30, 12), _RGBA32(220, 233, 241, 255), BF
                Line (31, 12)-(31, 12), _RGBA32(160, 185, 203, 255), BF
                Line (32, 12)-(34, 12), _RGBA32(39, 72, 101, 255), BF
                Line (9, 13)-(11, 13), _RGBA32(39, 72, 101, 255), BF
                Line (12, 13)-(13, 13), _RGBA32(160, 185, 203, 255), BF
                Line (14, 13)-(16, 13), _RGBA32(220, 233, 241, 255), BF
                Line (17, 13)-(27, 13), _RGBA32(39, 72, 101, 255), BF
                Line (28, 13)-(30, 13), _RGBA32(220, 233, 241, 255), BF
                Line (31, 13)-(31, 13), _RGBA32(160, 185, 203, 255), BF
                Line (32, 13)-(34, 13), _RGBA32(39, 72, 101, 255), BF
                Line (9, 14)-(11, 14), _RGBA32(39, 72, 101, 255), BF
                Line (12, 14)-(13, 14), _RGBA32(160, 185, 203, 255), BF
                Line (14, 14)-(16, 14), _RGBA32(220, 233, 241, 255), BF
                Line (17, 14)-(27, 14), _RGBA32(39, 72, 101, 255), BF
                Line (28, 14)-(30, 14), _RGBA32(220, 233, 241, 255), BF
                Line (31, 14)-(31, 14), _RGBA32(160, 185, 203, 255), BF
                Line (32, 14)-(34, 14), _RGBA32(39, 72, 101, 255), BF
                Line (6, 15)-(12, 15), _RGBA32(39, 72, 101, 255), BF
                Line (13, 15)-(13, 15), _RGBA32(160, 185, 203, 255), BF
                Line (14, 15)-(30, 15), _RGBA32(220, 233, 241, 255), BF
                Line (31, 15)-(31, 15), _RGBA32(160, 185, 203, 255), BF
                Line (32, 15)-(34, 15), _RGBA32(39, 72, 101, 255), BF
                Line (5, 16)-(13, 16), _RGBA32(39, 72, 101, 255), BF
                Line (14, 16)-(30, 16), _RGBA32(220, 233, 241, 255), BF
                Line (31, 16)-(31, 16), _RGBA32(160, 185, 203, 255), BF
                Line (32, 16)-(34, 16), _RGBA32(39, 72, 101, 255), BF
                Line (5, 17)-(13, 17), _RGBA32(39, 72, 101, 255), BF
                Line (14, 17)-(30, 17), _RGBA32(220, 233, 241, 255), BF
                Line (31, 17)-(31, 17), _RGBA32(160, 185, 203, 255), BF
                Line (32, 17)-(34, 17), _RGBA32(39, 72, 101, 255), BF
                Line (6, 18)-(12, 18), _RGBA32(39, 72, 101, 255), BF
                Line (13, 18)-(13, 18), _RGBA32(160, 185, 203, 255), BF
                Line (14, 18)-(30, 18), _RGBA32(220, 233, 241, 255), BF
                Line (31, 18)-(31, 18), _RGBA32(160, 185, 203, 255), BF
                Line (32, 18)-(34, 18), _RGBA32(39, 72, 101, 255), BF
                Line (9, 19)-(11, 19), _RGBA32(39, 72, 101, 255), BF
                Line (12, 19)-(13, 19), _RGBA32(160, 185, 203, 255), BF
                Line (14, 19)-(30, 19), _RGBA32(220, 233, 241, 255), BF
                Line (31, 19)-(31, 19), _RGBA32(160, 185, 203, 255), BF
                Line (32, 19)-(34, 19), _RGBA32(39, 72, 101, 255), BF
                Line (9, 20)-(11, 20), _RGBA32(39, 72, 101, 255), BF
                Line (12, 20)-(13, 20), _RGBA32(160, 185, 203, 255), BF
                Line (14, 20)-(16, 20), _RGBA32(220, 233, 241, 255), BF
                Line (17, 20)-(27, 20), _RGBA32(39, 72, 101, 255), BF
                Line (28, 20)-(30, 20), _RGBA32(220, 233, 241, 255), BF
                Line (31, 20)-(31, 20), _RGBA32(160, 185, 203, 255), BF
                Line (32, 20)-(34, 20), _RGBA32(39, 72, 101, 255), BF
                Line (9, 21)-(11, 21), _RGBA32(39, 72, 101, 255), BF
                Line (12, 21)-(13, 21), _RGBA32(160, 185, 203, 255), BF
                Line (14, 21)-(16, 21), _RGBA32(220, 233, 241, 255), BF
                Line (17, 21)-(27, 21), _RGBA32(39, 72, 101, 255), BF
                Line (28, 21)-(30, 21), _RGBA32(220, 233, 241, 255), BF
                Line (31, 21)-(31, 21), _RGBA32(160, 185, 203, 255), BF
                Line (32, 21)-(34, 21), _RGBA32(39, 72, 101, 255), BF
                Line (6, 22)-(12, 22), _RGBA32(39, 72, 101, 255), BF
                Line (13, 22)-(13, 22), _RGBA32(160, 185, 203, 255), BF
                Line (14, 22)-(30, 22), _RGBA32(220, 233, 241, 255), BF
                Line (31, 22)-(31, 22), _RGBA32(160, 185, 203, 255), BF
                Line (32, 22)-(34, 22), _RGBA32(39, 72, 101, 255), BF
                Line (5, 23)-(13, 23), _RGBA32(39, 72, 101, 255), BF
                Line (14, 23)-(30, 23), _RGBA32(220, 233, 241, 255), BF
                Line (31, 23)-(31, 23), _RGBA32(160, 185, 203, 255), BF
                Line (32, 23)-(34, 23), _RGBA32(39, 72, 101, 255), BF
                Line (5, 24)-(13, 24), _RGBA32(39, 72, 101, 255), BF
                Line (14, 24)-(30, 24), _RGBA32(220, 233, 241, 255), BF
                Line (31, 24)-(31, 24), _RGBA32(160, 185, 203, 255), BF
                Line (32, 24)-(34, 24), _RGBA32(39, 72, 101, 255), BF
                Line (6, 25)-(12, 25), _RGBA32(39, 72, 101, 255), BF
                Line (13, 25)-(13, 25), _RGBA32(160, 185, 203, 255), BF
                Line (14, 25)-(30, 25), _RGBA32(220, 233, 241, 255), BF
                Line (31, 25)-(31, 25), _RGBA32(160, 185, 203, 255), BF
                Line (32, 25)-(34, 25), _RGBA32(39, 72, 101, 255), BF
                Line (9, 26)-(11, 26), _RGBA32(39, 72, 101, 255), BF
                Line (12, 26)-(13, 26), _RGBA32(160, 185, 203, 255), BF
                Line (14, 26)-(30, 26), _RGBA32(220, 233, 241, 255), BF
                Line (31, 26)-(31, 26), _RGBA32(160, 185, 203, 255), BF
                Line (32, 26)-(34, 26), _RGBA32(39, 72, 101, 255), BF
                Line (9, 27)-(11, 27), _RGBA32(39, 72, 101, 255), BF
                Line (12, 27)-(13, 27), _RGBA32(160, 185, 203, 255), BF
                Line (14, 27)-(16, 27), _RGBA32(220, 233, 241, 255), BF
                Line (17, 27)-(27, 27), _RGBA32(39, 72, 101, 255), BF
                Line (28, 27)-(30, 27), _RGBA32(220, 233, 241, 255), BF
                Line (31, 27)-(31, 27), _RGBA32(160, 185, 203, 255), BF
                Line (32, 27)-(34, 27), _RGBA32(39, 72, 101, 255), BF
                Line (9, 28)-(11, 28), _RGBA32(39, 72, 101, 255), BF
                Line (12, 28)-(13, 28), _RGBA32(160, 185, 203, 255), BF
                Line (14, 28)-(16, 28), _RGBA32(220, 233, 241, 255), BF
                Line (17, 28)-(27, 28), _RGBA32(39, 72, 101, 255), BF
                Line (28, 28)-(30, 28), _RGBA32(220, 233, 241, 255), BF
                Line (31, 28)-(31, 28), _RGBA32(160, 185, 203, 255), BF
                Line (32, 28)-(34, 28), _RGBA32(39, 72, 101, 255), BF
                Line (6, 29)-(12, 29), _RGBA32(39, 72, 101, 255), BF
                Line (13, 29)-(13, 29), _RGBA32(160, 185, 203, 255), BF
                Line (14, 29)-(30, 29), _RGBA32(220, 233, 241, 255), BF
                Line (31, 29)-(31, 29), _RGBA32(160, 185, 203, 255), BF
                Line (32, 29)-(34, 29), _RGBA32(39, 72, 101, 255), BF
                Line (5, 30)-(13, 30), _RGBA32(39, 72, 101, 255), BF
                Line (14, 30)-(30, 30), _RGBA32(220, 233, 241, 255), BF
                Line (31, 30)-(31, 30), _RGBA32(160, 185, 203, 255), BF
                Line (32, 30)-(34, 30), _RGBA32(39, 72, 101, 255), BF
                Line (5, 31)-(13, 31), _RGBA32(39, 72, 101, 255), BF
                Line (14, 31)-(30, 31), _RGBA32(220, 233, 241, 255), BF
                Line (31, 31)-(31, 31), _RGBA32(160, 185, 203, 255), BF
                Line (32, 31)-(34, 31), _RGBA32(39, 72, 101, 255), BF
                Line (6, 32)-(12, 32), _RGBA32(39, 72, 101, 255), BF
                Line (13, 32)-(13, 32), _RGBA32(160, 185, 203, 255), BF
                Line (14, 32)-(30, 32), _RGBA32(220, 233, 241, 255), BF
                Line (31, 32)-(31, 32), _RGBA32(160, 185, 203, 255), BF
                Line (32, 32)-(34, 32), _RGBA32(39, 72, 101, 255), BF
                Line (9, 33)-(11, 33), _RGBA32(39, 72, 101, 255), BF
                Line (12, 33)-(31, 33), _RGBA32(160, 185, 203, 255), BF
                Line (32, 33)-(34, 33), _RGBA32(39, 72, 101, 255), BF
                Line (9, 34)-(34, 34), _RGBA32(39, 72, 101, 255), BF
                Line (9, 35)-(34, 35), _RGBA32(39, 72, 101, 255), BF
                Line (10, 36)-(33, 36), _RGBA32(39, 72, 101, 255), BF
        End Select
        _Blend
        _Dest oldDest
    End If
    _Blend
    _PutImage (ix - 20, iy - 20), cached(iconId)
End Sub

Function BuildingWoodCost& (buildingId As Integer)
    Dim baseCost As Long
    Select Case buildingId
        Case 1: baseCost = ELF_CABIN_WOOD_COST
        Case 2: baseCost = LUMBER_CAMP_WOOD_COST
        Case 3, 4: baseCost = FACTORY_WOOD_COST
        Case 7: baseCost = 2 * LOGISTICS_WOOD_COST
        Case 8, 13: baseCost = 30
        Case 14: baseCost = 10
        Case 5, 6: baseCost = LOGISTICS_WOOD_COST
        Case Else: baseCost = 0
    End Select
    BuildingWoodCost& = CLng(baseCost / ec_level)
End Function

Function BuildingCoinCost& (buildingId As Integer)
    BuildingCoinCost& = 10 * BuildingWoodCost&(buildingId)
End Function

Sub DrawProductionSchema
    ' Informational overlay on the map area. ESC or the sidebar button closes it.
    Dim panelCol As _Unsigned Long
    Dim edgeCol As _Unsigned Long

    panelCol = _RGBA32(247, 251, 255, 238)
    edgeCol = _RGB32(142, 178, 205)

    _Blend
    Line (105, 55)-(970, 590), panelCol, BF
    _DontBlend
    Line (105, 55)-(970, 590), edgeCol, B

    Color _RGB32(0, 0, 0)
    Call PrintTransparent(130, 75, "PRODUCTION & LOGISTICS CHAIN")
    Color _RGB32(91, 123, 148)
    Call PrintTransparent(130, 99, "NORTH POLE MANAGER  /  PRODUCTION & LOGISTICS OVERVIEW")

    ' Resource sources and workforce.
    DrawSchemaBox 135, 130, 310, 185, "FOREST", "Trees"
    DrawSchemaBox 135, 210, 310, 265, "LUMBER CAMP", "Harvests wood"
    DrawSchemaBox 135, 290, 310, 345, "TRADE CENTER", "Sugar, metal, wood"
    DrawSchemaBox 135, 370, 310, 425, "ELF CABINS", "Workforce"

    ' Production lines: same dimensions and rows as resource sources.
    DrawSchemaBox 455, 130, 650, 185, "BERRY PICKER HUT", "elves"
    DrawSchemaBox 455, 210, 650, 265, "CANDY FACTORY", "Sugar + berry + elves"
    DrawSchemaBox 455, 290, 650, 345, "POWER PLANT", "Wood + elves"
    DrawSchemaBox 455, 370, 650, 425, "TOY FACTORY", "Wood + metal + elves"

    ' Logistics.
    DrawSchemaBox 750, 245, 930, 300, "WAREHOUSE", "Finished goods"
    DrawSchemaBox 750, 345, 930, 400, "SANTA AIRPORT", "Dispatch"

    DrawSchemaArrow 222, 185, 222, 210, BuildingPalette~&("Lumber camp")
    DrawSchemaArrow 552, 185, 552, 210, BuildingPalette~&("Berry Picker Hut")
    DrawSchemaArrow 552, 290, 552, 265, BuildingPalette~&("Power Plant")
    DrawSchemaArrow 552, 345, 552, 370, BuildingPalette~&("Power Plant")
    DrawSchemaArrow 310, 237, 455, 307, BuildingPalette~&("Lumber camp")
    DrawSchemaArrow 310, 237, 455, 387, BuildingPalette~&("Lumber camp")
    DrawSchemaArrow 310, 317, 455, 237, BuildingPalette~&("Trade Center")
    DrawSchemaArrow 310, 317, 455, 397, BuildingPalette~&("Trade Center")
    DrawSchemaArrow 310, 397, 455, 330, BuildingPalette~&("Elf cabin")
    DrawSchemaArrow 310, 397, 455, 252, BuildingPalette~&("Elf cabin")
    DrawSchemaArrow 310, 397, 455, 412, BuildingPalette~&("Elf cabin")
    DrawSchemaArrow 310, 397, 455, 157, BuildingPalette~&("Elf cabin")
    DrawSchemaArrow 650, 237, 750, 272, BuildingPalette~&("Candy factory")
    DrawSchemaArrow 650, 397, 750, 272, BuildingPalette~&("Toy factory")
    DrawSchemaArrow 840, 300, 840, 345, BuildingPalette~&("Warehouse")

    DrawSchemaBox 135, 445, 930, 500, "CONSTRUCTION - WOOD (COINS = 10 x WOOD)", "Berry:" + LTrim$(Str$(BuildingWoodCost&(14))) + " | Lumber:" + LTrim$(Str$(BuildingWoodCost&(2))) + " | " + "Elf:" + LTrim$(Str$(BuildingWoodCost&(1))) + " | " + "Power:" + LTrim$(Str$(BuildingWoodCost&(13))) + " | " + "Factories:" + LTrim$(Str$(BuildingWoodCost&(3))) + " | " + "Trade:" + LTrim$(Str$(BuildingWoodCost&(6))) + " | " + "WH:" + LTrim$(Str$(BuildingWoodCost&(5))) + " | " + "Air:" + LTrim$(Str$(BuildingWoodCost&(7))) + " | " + "Love:" + LTrim$(Str$(BuildingWoodCost&(8)))
    Color _RGB32(48, 83, 112)
    Call PrintTransparent(135, 510, "FLOW: RAW MATERIALS + ELVES -> PRODUCTION -> WAREHOUSE -> DISPATCH")

    DrawButton 790, 545, 920, 573, "ACCEPT", 0, (mx >= 790 And mx <= 920 And my >= 545 And my <= 573)
End Sub


Sub DrawWorkforceSettings
    ' Workforce assignment overlay.
    ' Logistics allocation is shared evenly across warehouse, packing and airport.
    Dim candyAssigned As Long
    Dim toyAssigned As Long
    Dim logisticsAssigned As Long
    Dim warehouseAssigned As Long
    Dim packingAssigned As Long
    Dim airportAssigned As Long
    Dim availableElves As Long
    Dim assignedTotal As Long
    Dim draftPowerJobs As Long, draftBerryJobs As Long
    Dim draftCandyJobs As Long, draftToyJobs As Long, draftLumberJobs As Long
    Dim draftEmployed As Long, unemployed As Long, unemploymentRate As Double

    ' Placeholder until elf cabins / workforce simulation are implemented.
    availableElves = elfCount
    candyAssigned = draftCandyAlloc
    toyAssigned = draftToyAlloc
    logisticsAssigned = draftLogisticsAlloc

    ' Even split; any remainder goes to warehouse, then packing house.
    warehouseAssigned = (logisticsAssigned + 1) \ 2
    airportAssigned = logisticsAssigned \ 2
    If warehouseAssigned > logCount(12) * 5 Then warehouseAssigned = logCount(12) * 5
    If airportAssigned > logCount(14) * 5 Then airportAssigned = logCount(14) * 5

    draftPowerJobs = draftPowerAlloc
    If draftPowerJobs > powerCount * 5 Then draftPowerJobs = powerCount * 5
    draftBerryJobs = draftBerryAlloc
    If draftBerryJobs > berryCount * 2 Then draftBerryJobs = berryCount * 2
    assignedTotal = draftBerryAlloc + draftPowerAlloc + candyAssigned + toyAssigned + logisticsAssigned + draftLumberAlloc

    draftEmployed = draftLumberAlloc
    If draftEmployed > campCount * 5 Then draftEmployed = campCount * 5
    draftLumberJobs = draftEmployed
    draftCandyJobs = candyAssigned: If draftCandyJobs > factoryCount(8) * 10 Then draftCandyJobs = factoryCount(8) * 10
    draftToyJobs = toyAssigned: If draftToyJobs > factoryCount(9) * 10 Then draftToyJobs = factoryCount(9) * 10
    draftEmployed = draftBerryJobs + draftPowerJobs + draftLumberJobs + draftCandyJobs + draftToyJobs + warehouseAssigned + airportAssigned
    unemployed = availableElves - draftEmployed
    If availableElves > 0 Then unemploymentRate = 100# * unemployed / availableElves
    _Blend
    Line (145, 100)-(815, 599), _RGBA32(247, 251, 255, 238), BF
    _DontBlend
    Line (145, 100)-(815, 599), _RGB32(142, 178, 205), B

    Color _RGB32(0, 0, 0)
    Call PrintTransparent(175, 120, "WORKFORCE ALLOCATION")
    Color _RGB32(99, 132, 158)
    Color _RGB32(39, 72, 101)
    PrintTransparent 175, 140, "POWER PLANT"
    PrintTransparent 735, 140, WorkforcePercent$(draftPowerAlloc) + "%"
    PrintTransparent 310, 140, "Assigned: " + LTrim$(Str$(draftPowerAlloc)) + " | Jobs: " + LTrim$(Str$(draftPowerJobs)) + "/" + LTrim$(Str$(powerCount * 5))
    DrawWorkforceSlider 310, 160, draftPowerAlloc, _RGB32(220, 150, 80)

    ' Compact two-line workforce rows.
    Color _RGB32(39, 72, 101)
    Call PrintTransparent(175, 194, "CANDY FACTORY")
    Call PrintTransparent(735, 194, WorkforcePercent$(draftCandyAlloc) + "%")
    Color _RGB32(99, 132, 158)
    Call PrintTransparent(310, 194, "Assigned: " + LTrim$(Str$(candyAssigned)) + " | Jobs: " + LTrim$(Str$(draftCandyJobs)) + "/" + LTrim$(Str$(factoryCount(8) * 10)))
    DrawWorkforceSlider 310, 214, draftCandyAlloc, _RGB32(235, 125, 125)

    Color _RGB32(39, 72, 101)
    Call PrintTransparent(175, 248, "TOY FACTORY")
    Call PrintTransparent(735, 248, WorkforcePercent$(draftToyAlloc) + "%")
    Color _RGB32(99, 132, 158)
    Call PrintTransparent(310, 248, "Assigned: " + LTrim$(Str$(toyAssigned)) + " | Jobs: " + LTrim$(Str$(draftToyJobs)) + "/" + LTrim$(Str$(factoryCount(9) * 10)))
    DrawWorkforceSlider 310, 268, draftToyAlloc, _RGB32(87, 150, 197)

    Color _RGB32(39, 72, 101)
    Call PrintTransparent(175, 302, "LOGISTICS")
    Call PrintTransparent(735, 302, WorkforcePercent$(draftLogisticsAlloc) + "%")
    Color _RGB32(99, 132, 158)
    Call PrintTransparent(310, 302, "Assigned: " + LTrim$(Str$(logisticsAssigned)) + " | WH: " + LTrim$(Str$(warehouseAssigned)) + "/" + LTrim$(Str$(logCount(12) * 5)) + " | Airport: " + LTrim$(Str$(airportAssigned)) + "/" + LTrim$(Str$(logCount(14) * 5)))
    DrawWorkforceSlider 310, 322, draftLogisticsAlloc, _RGB32(89, 164, 137)

    Color _RGB32(39, 72, 101)
    Call PrintTransparent(175, 356, "LUMBERJACK")
    Call PrintTransparent(735, 356, WorkforcePercent$(draftLumberAlloc) + "%")
    Color _RGB32(99, 132, 158)
    Call PrintTransparent(310, 356, "Assigned: " + LTrim$(Str$(draftLumberAlloc)) + " | Jobs: " + LTrim$(Str$(draftLumberJobs)) + "/" + LTrim$(Str$(campCount * 5)))
    DrawWorkforceSlider 310, 376, draftLumberAlloc, _RGB32(110, 145, 85)

    Color _RGB32(39, 72, 101)
    PrintTransparent 175, 410, "BERRY PICKERS"
    PrintTransparent 735, 410, WorkforcePercent$(draftBerryAlloc) + "%"
    PrintTransparent 310, 410, "Assigned: " + LTrim$(Str$(draftBerryAlloc)) + " | Jobs: " + LTrim$(Str$(draftBerryJobs)) + "/" + LTrim$(Str$(berryCount * 2))
    DrawWorkforceSlider 310, 430, draftBerryAlloc, _RGB32(135, 61, 88)
    Line (175, 474)-(785, 474), _RGB32(190, 213, 232)
    Color _RGB32(48, 83, 112)
    Call PrintTransparent(175, 494, "AVAILABLE ELVES")
    Call PrintTransparent(360, 494, LTrim$(Str$(availableElves)))
    Call PrintTransparent(500, 494, "ASSIGNED")
    Call PrintTransparent(610, 494, LTrim$(Str$(assignedTotal)) + " / " + LTrim$(Str$(availableElves)))
    Call PrintTransparent(175, 519, "UNEMPLOYED: " + LTrim$(Str$(unemployed)) + " (" + PercentOneDecimal$(unemploymentRate) + "%)   EMPLOYED: " + LTrim$(Str$(draftEmployed)))
    Call PrintTransparent(175, 544, "Unassigned: " + LTrim$(Str$(availableElves - assignedTotal)))
    Call PrintTransparent(175, 561, "Assigned without jobs: " + LTrim$(Str$(assignedTotal - draftEmployed)))
    DrawButton 490, 544, 620, 572, "ACCEPT", 0, (mx >= 490 And mx <= 620 And my >= 544 And my <= 572)
    DrawButton 640, 544, 770, 572, "CANCEL", 0, (mx >= 640 And mx <= 770 And my >= 544 And my <= 572)
End Sub

Function WorkforcePercent$ (value As Long)
    Dim pct As Double
    If elfCount > 0 Then pct = 100# * value / elfCount
    WorkforcePercent$ = PercentOneDecimal$(pct)
End Function

Function PercentOneDecimal$ (pct As Double)
    Dim tenths As Long
    tenths = Int(pct * 10# + .5)
    PercentOneDecimal$ = LTrim$(Str$(tenths \ 10)) + "." + LTrim$(Str$(tenths Mod 10))
End Function

Sub DrawWorkforceSlider (x As Long, y As Long, value As Long, fillColor As _Unsigned Long)
    Dim markerX As Long
    Dim fillWidth As Long

    ' Track background: dark blue, 50% transparent.
    _Blend
    Line (x, y)-(x + 300, y + 22), _RGBA32(44, 72, 98, 128), BF
    _DontBlend

    ' Coloured allocation fill, also translucent.
    fillWidth = 0
    If elfCount > 0 Then fillWidth = Int(300# * value / elfCount)
    If fillWidth > 0 Then
        _Blend
        Line (x, y)-(x + fillWidth, y + 22), _RGBA32(_Red32(fillColor), _Green32(fillColor), _Blue32(fillColor), 128), BF
        _DontBlend
    End If

    ' White vertical marker, following the EM2 minimalist slider style.
    markerX = x + fillWidth
    Line (markerX - 1, y - 1)-(markerX + 1, y + 23), _RGB32(255, 255, 255), BF
End Sub

Function BuildingPalette~& (buildingLabel As String)
    Select Case buildingLabel
        Case "Elf cabin": BuildingPalette~& = _RGB32(231, 210, 171)
        Case "Berry Picker Hut": BuildingPalette~& = _RGB32(170, 95, 120)
        Case "Power Plant": BuildingPalette~& = _RGB32(231, 180, 128)
        Case "Lumber camp": BuildingPalette~& = _RGB32(197, 223, 194)
        Case "Candy factory": BuildingPalette~& = _RGB32(244, 196, 200)
        Case "Toy factory": BuildingPalette~& = _RGB32(190, 217, 240)
        Case "Trade Center": BuildingPalette~& = _RGB32(220, 203, 236)
        Case "Warehouse": BuildingPalette~& = _RGB32(211, 215, 220)
        Case "Love Cabin": BuildingPalette~& = _RGB32(239, 194, 218)
        Case "Santa Airport": BuildingPalette~& = _RGB32(245, 247, 250)
    End Select
End Function

Sub DrawSchemaBox (x1 As Long, y1 As Long, x2 As Long, y2 As Long, titleText As String, detailText As String)
    Dim fillCol As _Unsigned Long
    fillCol = _RGB32(241, 248, 253)
    Select Case titleText
        Case "FOREST": fillCol = _RGB32(215, 232, 220)
        Case "LUMBER CAMP": fillCol = BuildingPalette~&("Lumber camp")
        Case "TRADE CENTER": fillCol = BuildingPalette~&("Trade Center")
        Case "ELF CABINS": fillCol = BuildingPalette~&("Elf cabin")
        Case "BERRY PICKER HUT": fillCol = BuildingPalette~&("Berry Picker Hut")
        Case "CANDY FACTORY": fillCol = BuildingPalette~&("Candy factory")
        Case "POWER PLANT": fillCol = BuildingPalette~&("Power Plant")
        Case "TOY FACTORY": fillCol = BuildingPalette~&("Toy factory")
        Case "WAREHOUSE": fillCol = BuildingPalette~&("Warehouse")
        Case "SANTA AIRPORT": fillCol = BuildingPalette~&("Santa Airport")
    End Select

    Line (x1, y1)-(x2, y2), fillCol, BF
    Line (x1, y1)-(x2, y2), _RGB32(142, 178, 205), B
    Color _RGB32(39, 72, 101)
    If titleText = "BERRY PICKER HUT" Then Color _RGB32(255, 255, 255)
    Call PrintTransparent(x1 + 8, y1 + 9, titleText)
    Color _RGB32(0, 0, 0)
    If titleText = "BERRY PICKER HUT" Then Color _RGB32(255, 255, 255)
    Call PrintTransparent(x1 + 8, y1 + 31, detailText)
End Sub

Sub DrawSchemaArrow (x1 As Long, y1 As Long, x2 As Long, y2 As Long, sourceCol As _Unsigned Long)
    Dim dx As Double, dy As Double, length As Double
    Dim ux As Double, uy As Double
    Dim px As Double, py As Double
    Dim arrowCol As _Unsigned Long
    Dim offset As Long

    arrowCol = _RGB32(Int(_Red32(sourceCol) * .68), Int(_Green32(sourceCol) * .68), Int(_Blue32(sourceCol) * .68))
    dx = x2 - x1
    dy = y2 - y1
    length = Sqr(dx * dx + dy * dy)
    If length > 0 Then
        ux = dx / length
        uy = dy / length
        px = -uy
        py = ux
        _DontBlend
        DrawSchemaStroke x1, y1, x2, y2, arrowCol
        DrawSchemaStroke x2, y2, CLng(x2 - ux * 10 + px * 5), CLng(y2 - uy * 10 + py * 5), arrowCol
        DrawSchemaStroke x2, y2, CLng(x2 - ux * 10 - px * 5), CLng(y2 - uy * 10 - py * 5), arrowCol
    End If
End Sub

Sub DrawSchemaStroke (ax As Long, ay As Long, bx As Long, by As Long, strokeCol As _Unsigned Long)
    Line (ax, ay)-(bx, by), strokeCol
    If Abs(bx - ax) >= Abs(by - ay) Then
        Line (ax, ay + 1)-(bx, by + 1), strokeCol
    Else
        Line (ax + 1, ay)-(bx + 1, by), strokeCol
    End If
End Sub


Sub DrawInfoRow (x As Long, y As Long, labelText As String, valueText As String)
    Color _RGB32(91, 123, 148)
    Call PrintTransparent(x, y, labelText)
    Color _RGB32(39, 72, 101)
    Call PrintTransparent(1150, y, valueText)
End Sub

Sub DrawButton (x1 As Long, y1 As Long, x2 As Long, y2 As Long, labelText As String, active As Integer, hover As Integer)
    Dim fillCol As _Unsigned Long
    Dim edgeCol As _Unsigned Long
    Dim textCol As _Unsigned Long

    fillCol = _RGB32(241, 248, 253)
    edgeCol = _RGB32(174, 202, 224)
    textCol = _RGB32(48, 83, 112)

    Dim construction As Integer, candyStripe As Integer
    Dim stripeCol As _Unsigned Long
    Dim yy As Long, xx As Long, stripeStart As Long, stripeEnd As Long
    construction = -1
    Dim paletteCol As _Unsigned Long
    paletteCol = BuildingPalette~&(Left$(labelText, InStr(labelText + " [", " [") - 1))
    If paletteCol <> 0 Then fillCol = paletteCol Else construction = 0
    If Left$(labelText, InStr(labelText + " [", " [") - 1) = "Candy factory" Then candyStripe = -1
    stripeCol = _RGB32(255, 248, 245)
    If construction Then edgeCol = _RGB32(137, 147, 157)

    If labelText = "Production chain" Then
        fillCol = _RGB32(10, 24, 42)
        edgeCol = _RGB32(15, 32, 49)
        textCol = _RGB32(255, 255, 255)
    End If

    If active Then
        fillCol = _RGB32(43, 76, 105)
        edgeCol = _RGB32(28, 54, 77)
        textCol = _RGB32(255, 255, 255)
    ElseIf hover Then
        If construction Then
            fillCol = _RGB32(_Red32(fillCol) * .85, _Green32(fillCol) * .85, _Blue32(fillCol) * .85)
            stripeCol = _RGB32(217, 211, 208)
        Else
            fillCol = _RGB32(216, 234, 247)
        End If
        edgeCol = _RGB32(112, 164, 203)
        If labelText = "Production chain" Then fillCol = _RGB32(25, 44, 65)
    End If

    If labelText = "Financial audit" Or ((labelText = "SELL -5" Or labelText = "TAKE +1000" Or labelText = "REPAY -1500") And active = 2) Then
        fillCol = _RGB32(105, 25, 48)
        If hover Then fillCol = _RGB32(135, 38, 62)
        If active = 1 Then fillCol = _RGB32(80, 18, 35)
        edgeCol = _RGB32(75, 15, 32)
        textCol = _RGB32(255, 255, 255)
    End If

    Line (x1, y1)-(x2, y2), fillCol, BF
    If candyStripe And Not active Then
        ' 33-pixel stripes, three times the 11-pixel preview width; clipped to button.
        For yy = y1 To y2
            For xx = x1 - 66 To x2 + 66 Step 66
                stripeStart = xx - (yy - y1)
                stripeEnd = stripeStart + 32
                If stripeStart < x1 Then stripeStart = x1
                If stripeEnd > x2 Then stripeEnd = x2
                If stripeStart <= stripeEnd Then Line (stripeStart, yy)-(stripeEnd, yy), stripeCol
            Next
        Next
    End If
    If buildPopup = 0 Or x1 <> popupX Or x2 <> popupX + 277 Or y1 < popupY Or y1 >= popupY + 330 Then Line (x1, y1)-(x2, y2), edgeCol, B
    If hover And buildPopup <> 0 And x1 = popupX And x2 = popupX + 277 And y1 >= popupY And y1 < popupY + 330 Then textCol = _RGB32(0, 0, 0)
    Color textCol
    Call PrintTransparent(x1 + 12, y1 + 8, labelText)
End Sub




Sub PrintTransparent (x As Long, y As Long, txt As String)
    ' Draw glyphs without painting their background pixels.
    _PrintMode _KeepBackground
    _PrintString (x, y), txt
    _PrintMode _FillBackground
End Sub

Sub DrawFooter
    Line (0, SH - 20)-(SW - 1, SH - 1), _RGB32(218, 233, 245), BF
    Line (0, SH - 20)-(SW - 1, SH - 20), _RGB32(186, 210, 230)
    Color _RGB32(76, 108, 135)
    Call PrintTransparent(12, SH - 15, "LMB: menu/build | RMB: demolish | SPACE: pause | +/-: speed | Wheel: zoom | Arrows: move")
    Call PrintTransparent(680, SH - 15, "| M: mute | [ ]: vol " + LTrim$(Str$(musicVolume)) + "% | S: snow")
    Call PrintTransparent(1000, SH - 15, "x" + LTrim$(Str$(2 ^ speedStep)) + " NPM v1.3")
End Sub

Sub MusicKey74 (keyCode As Long)
    Select Case keyCode
        Case 77, 109: musicMuted = Not musicMuted
        Case 91: If musicVolume >= 10 Then musicVolume = musicVolume - 10
        Case 93: If musicVolume <= 90 Then musicVolume = musicVolume + 10
        Case Else: Exit Sub
    End Select
    If musicHandle > 0 Then
        If musicMuted Then
            _SndVol musicHandle, 0
        Else
            _SndVol musicHandle, musicVolume / 100
        End If
    End If
End Sub

' NPM menu / indexed asset modules
'$Include:'NPM_Indexed_Asset_Loader.bm'
'$Include:'NPM_Main_Menu.bm'


Function NPMMapDifficultyName$ (level As Integer)
    Select Case level
        Case 1
            NPMMapDifficultyName$ = "EASY"
        Case 2
            NPMMapDifficultyName$ = "MEDIUM"
        Case 3
            NPMMapDifficultyName$ = "HARD"
        Case Else
            NPMMapDifficultyName$ = "UNKNOWN"
    End Select
End Function

'$Include:'NPM_Terrain.bm'

'$Include:'NPM_Gameplay.bm'
'$Include:'NPM_Reindeer.bm'
'$Include:'NPM_Elf.bm'




Function SnowRandom137#
    ' Independent PRNG: visual weather does not change economic random draws.
    snowSeed = snowSeed * 16807#
    snowSeed = snowSeed - 2147483647# * Int(snowSeed / 2147483647#)
    SnowRandom137# = snowSeed / 2147483647#
End Function

Sub InitSnow137
    Dim j As Long, oldDest As Long, side As Long, px As Long, py As Long
    Dim opacity As Long, rr As Long, gg As Long, dd As Double, radius As Double
    oldDest = _Dest
    snowSeed = 1234567#
    For j = 1 To 6
        side = 2 * (1 + j)
        snowImage(j) = _NewImage(side, side, 32)
        _Dest snowImage(j)
        _DontBlend
        Cls , _RGBA32(0, 0, 0, 0)
        radius = side / 2#
        For py = 0 To side - 1
            For px = 0 To side - 1
                dd = Sqr((px + .5 - radius) ^ 2 + ((py + .5 - radius) * 1.12) ^ 2)
                If dd <= radius Then
                    opacity = Int((65 + j * 23) * (1 - .45 * dd / radius))
                    rr = 225 + j * 5: gg = 237 + j * 3
                    PSet (px, py), _RGBA32(rr, gg, 255, opacity)
                End If
            Next
        Next
        _Blend
    Next
    _Dest oldDest
    For j = 1 To SNOW_COUNT
        snowX(j) = SnowRandom137# * VIEW_W
        snowY(j) = SnowRandom137# * VIEW_H
        If j <= 160 Then
            snowKind(j) = 1 + Int(SnowRandom137# * 2)
            snowSpeed(j) = 10 + SnowRandom137# * 10
        ElseIf j <= 260 Then
            snowKind(j) = 3 + Int(SnowRandom137# * 2)
            snowSpeed(j) = 20 + SnowRandom137# * 15
        Else
            snowKind(j) = 5 + Int(SnowRandom137# * 2)
            snowSpeed(j) = 35 + SnowRandom137# * 20
        End If
        snowDrift(j) = 3 + SnowRandom137# * 9
    Next
    snowStamp = Timer
    snowReady = -1
End Sub

Sub DrawSnow137
    Dim j As Long, nowTime As Double, dt As Double
    If Not snowEnabled Then Exit Sub
    If Not snowReady Then InitSnow137
    nowTime = Timer
    dt = nowTime - snowStamp
    If dt < 0 Then dt = dt + 86400#
    If dt > .1 Then dt = .1
    snowStamp = nowTime
    _Blend
    For j = 1 To SNOW_COUNT
        snowX(j) = snowX(j) + dt * (snowDrift(j) + 4 * Sin(nowTime * .7 + j))
        snowY(j) = snowY(j) + dt * snowSpeed(j)
        If snowX(j) > VIEW_W Then snowX(j) = -14
        If snowX(j) < -14 Then snowX(j) = VIEW_W
        If snowY(j) > VIEW_H Then
            snowY(j) = -14
            snowX(j) = SnowRandom137# * VIEW_W
        End If
        _PutImage (Int(snowX(j)), Int(snowY(j))), snowImage(snowKind(j))
    Next
End Sub

Sub ShowEnding14
    Dim fr(0 To 11) As Long, pal14(0 To 15) As _Unsigned Long
    Dim i As Long, j As Long, run14 As Long, idx14 As Long, pixel14 As Long, oldDest14 As Long, bg14 As Long
    Dim key14 As Long, ready14 As Integer, elapsed14 As Double, stamp14 As Double, frame14 As Long
    oldDest14 = _Dest
    bg14 = _CopyImage(0, 32)
    pal14(0) = _RGBA32(255, 255, 255, 0)
    For i = 1 To 15
        pal14(i) = _RGB32(12 + (i - 1) * 15, 28 + (i - 1) * 15, 60 + (i - 1) * 13)
    Next
    If shippedCandy >= orderCandy And shippedToys >= orderToys Then Restore NPMWin14Data Else Restore NPMLose14Data
    For i = 0 To 11
        fr(i) = _NewImage(320, 200, 32)
        _Dest fr(i): _DontBlend
        Cls , pal14(0)
        pixel14 = 0
        Do
            Read run14, idx14
            If run14 = 0 Then Exit Do
            If idx14 <> 0 Then
                For j = pixel14 To pixel14 + run14 - 1
                    PSet (j Mod 320, j \ 320), pal14(idx14)
                Next
            End If
            pixel14 = pixel14 + run14
        Loop
        _Blend
    Next
    _Dest oldDest14
    stamp14 = Timer
    Do While _KeyHit <> 0: Loop
    Do
        _Limit 60
        Do While _MouseInput: Loop
        If Not _MouseButton(1) Then ready14 = -1
        key14 = _KeyHit
        If key14 = 27 Or (ready14 And _MouseButton(1)) Then Exit Do
        elapsed14 = Timer - stamp14
        If elapsed14 < 0 Then elapsed14 = elapsed14 + 86400
        frame14 = Int(elapsed14 * 7) Mod 12
        _PutImage , bg14
        Line (300, 120)-(980, 600), _RGBA32(247, 251, 255, 238), BF
        Line (300, 120)-(980, 600), _RGB32(0, 0, 0), B
        _PutImage (320, 150)-(959, 549), fr(frame14)
        Color _RGB32(0, 0, 0)
        If shippedCandy >= orderCandy And shippedToys >= orderToys Then
            PrintTransparent 560, 135, "SANTA ROCKS!"
        Else
            PrintTransparent 560, 135, "SANTA RAGE!"
        End If
        PrintTransparent 500, 570, "CLICK / ESC - FINANCIAL AUDIT"
        _Display
    Loop
    For i = 0 To 11: _FreeImage fr(i): Next
    _FreeImage bg14
    auditOpen = -1
End Sub

Sub DrawCrisis170
    Dim warningTitle As String
    warningTitle = "Warning! No wood!"
    If crisisOpen = 2 Then warningTitle = "Warning! No cash!"
    _Blend
    Line (520, 318)-(760, 400), _RGBA32(247, 251, 255, 238), BF
    Line (520, 318)-(760, 400), _RGB32(0, 0, 0), B
    Color _RGB32(220, 0, 0)
    PrintTransparent 640 - _PrintWidth(warningTitle) \ 2, 330, warningTitle
    DrawButton 535, 358, 630, 386, "Dammit!", 0, (mx >= 535 And mx <= 630 And my >= 358 And my <= 386)
    DrawButton 650, 358, 745, 386, "Oh sh#$t!", 0, (mx >= 650 And mx <= 745 And my >= 358 And my <= 386)
End Sub
