{*******************************************************************************
  uSkFlowmotion
********************************************************************************
  A high-performance, GPU-accelerated image flow control for Delphi FMX.
  Built on Skia4Delphi.
  Key Features:
  - Virtualized data handling (Paging) to support large image libraries.
  - Asynchronous multi-threaded image loading with resizing.
  - Physics-based animations (Entry, Exit, Hover, Zoom, Breathing).
  - Interactive features (Selection, Dragging, Rotation, Info Panels).
  - Background effects integration (Matrix, Holographic, NeuralLinks, Transparent).
*******************************************************************************}
{ Skia-Flowmotion v0.70 alpha                                                  }
{ based on vcl flowmotion https://github.com/LaMitaOne/Flowmotion              }
{ by Lara Miriam Tamy Reschke                                                  }
{                                                                              }
{ larate@gmx.net                                                               }
{ https://lamita.jimdosite.com                                                 }
{                                                                              }
{------------------------------------------------------------------------------}

{
 ----Latest Changes
   v 0.70
    - Fixed `iesReplicatorLaser` entry effect re-triggering on already visible images when adding new items
    - Fixed stutter when paging back to page `0` (proper `ImageIndex` assignment and image pre-scaling via `ResizeImageIfNeeded` on page load)
    - Fixed dragging behavior and lag (smooth 1:1 dragging using current visible bounds, no layout recalculation on every mouse move, and proper zoom-in / zoom-out size restoration via `OriginalTargetRect`)
    - Prevented wall-sliding and hot-zoom interference while zooming a selected item to center
    - Fixed `TImageLoadThread` startup (`inherited Create(False)` without duplicate `Start` call causing `EThread`)
    - Fixed `UpdateGridSnapshot`, `GetImageAtPoint` zoom comparison, `AnimateImage` center/point start rect, and clear alpha fade direction
   v 0.60
    - Added new Background effect -> beTransparent
    - Makes form transparent and draws no background. 
    - Finally i got the last missing vcl-flm could do here now too :D
    - Runs even on M3 cpu smooth with transparent background (only rotate he not likes so much)
    - Added missing icon for sample & fixed output path
   v 0.59
    - Changed MaxZoomSize to percent, so automatically changes with formresize
      and fixed problem that it was too big when window smaller
    - Changed breathing to inwards, less problems with max size calculations
    - Added AliveHighlighter property CollisionEnabled
    - Improved AliveHighlighter wayfinding and collision detection
      so he gets less distracted from your nice pics :D
   v 0.58
    - Some enhancements for ext control of sample exe
    - Changed sample icon
    - Added popupmenu in sample with close and more
   v 0.57
    - Fixed AliveHighlighter not wanted leave anymore when moodswings forbidden
      (understandable that he not likes it)
    - Added TriggerHotZoomItem (Hotzooms up only one imageitem)
    - Fixed Info Panel hide gesture direction
      (now correctly swipes opposite to panel position)
    - Fixed TriggerHotZoomWave not working when nothing else was animating
      cause of our idle-skip optimization
   v 0.56
    - Added propertys: AliveHighlighterAllowMoodSwings, AliveHighlighterRageColor
    - Added TriggerHotZoomWave -> Wave Propagation Logic to HotZoom physics
      Introduced FWaveActive, FWaveRadius, and FWaveWidth states.
      The animation loop calculates distance from a dynamic wave center
      to modulate FHotZoomTarget for individual items in real-time.
    - Some small bugfixes and improvements/fine tuning
   v 0.55
    - AliveHighlighter now respects all screen edges
    - New AliveHighlighter TAliveStyle: asSnake, asEnergyBeam, asFirefly
    - New properties: AliveHighlighterColor, AliveHighlighterShadowColor, AliveHighlighterGlowAmount, AliveHighlighterBlur, AliveHighlighterOffset
    - AliveHighlighter AI upgrade: gets sometimes grumpy when mouse too close – bites, tries to smash glass or runs away…
      mostly cool tho… don't push him too far :D
    - Improved NeuralLinks rendering
   v 0.54
    - Implemented Idle-Skip Physics (CPU+GPU optimization).
      The animation loop now intelligently skips heavy math if the UI is static (no animations, background, hoveralive),
      reducing idle CPU+GPU usage to zero.
    - Optimized text caching to prevent redundant re-rasterization every animation cycle.
    - Optimized Matrix Data String generation and Particle Drawing.
    - Added new animated background: beNeuralLinks
    - Automatically draws connection lines between items that share
      the same InfoText
    - Animated Lines: Connections are recalculated in real-time,
      allowing them to follow images during layout changes,
      zooming, and dragging.
    - Added new ImageEntryStyle: iesReplicatorLaser.
      "Replicator/Laser Printer" effect where the image is scanned into existence.
      *Note: Currently working but still annoys me really heavy with some eeeeevil bug.*
    - Color Coding: Connections are color-coded based on the
      group name (InfoText). Same text = Same Color.
    - Added new AliveHighlighter (uSkiaAliveHighlighter.pas).
      An organic, physics-based entity that navigates obstacles and orbits targets naturally.

   v 0.53
    - New SetExternalStreamImage -> Pipeline for override selected img, show video snapshot or whatever
    - Added Texture Caching for UI Text.
      Text overlays (Captions, Info Panels) are now baked to high-resolution surfaces.
      This decouples text layout from the animation loop, completely removing visual jitter
      during zoom and breath effects.
   }



unit uSkFlowmotion;

interface

uses
  { System }
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Math,
  System.IOUtils, System.Generics.Defaults, System.Generics.Collections,
  System.SyncObjs,
  { FMX }
  FMX.Types, FMX.Controls, FMX.Graphics, FMX.Forms, FMX.ImgList,
  { Skia }
  System.Skia, FMX.Skia,
  { Dependencies }
  uSkFlowEffects, uSkiaAliveHighlighter;

const
  { Animation Timing Constants }
  DEFAULT_TARGET_FPS = 60;
  DEFAULT_ANIMATION_SPEED = 4;
  { Visual Defaults }
  DEFAULT_ALPHA = 255;
  START_ALPHA = 10;
  START_SCALE = 0.05;
  MIN_CELL_SIZE = 22;
  DEFAULT_GLOW_WIDTH = 2;
  DEFAULT_HOTTRACK_WIDTH = 1;
  DEFAULT_MAX_ZOOM_SIZE = 60;
  { Hot Zoom Physics }
  HOT_ZOOM_IN_PER_SEC = 2.5;
  HOT_ZOOM_OUT_PER_SEC = 3.0;
  HOT_ZOOM_EPSILON = 0.0001;
  { Breathing Animation Constants }
  BREATHING_AMPLITUDE = 1.1;
  BREATHING_SPEED_PER_SEC = 0.06;
  { Rotation Physics }
  ROTATION_SMOOTHING_SPEED = 0.1;
  ROTATION_EPSILON = 0.01;

type
  { Layout strategies for arranging images }
  TFlowLayout = (flSorted, flPlaceholder);
  { Angle modes for fullscreen zoom }

  TFullscreenAngle = (fsa0, fsa90, fsa180, fsa270);
  { Placement logic for info panels }

  TInfoPanelDirection = (ipdAuto, ipdTop, ipdBottom, ipdLeft, ipdRight);
  { Rendering effects applied to the image surface }

  TSurfaceEffect = (sueNone, sueShadow, sueGlow, sueAmbient);
  { Style of border drawn around images }

  TPictureBorderType = (btTech, btFull);
  { Directions for image entry/exit animations }

  TImageEntryStyle = (iesRandom, iesFromTop, iesFromBottom, iesFromLeft, iesFromRight, iesFromTopLeft, iesFromTopRight, iesFromBottomLeft, iesFromBottomRight, iesFromCenter, iesFromPoint, iesExplode, iesReplicatorLaser);  { 2D Grid helper for collision/occupancy }

  TBooleanGrid = array of array of Boolean;
  { Animation styles for the info panel }

  TInfoAnimationStyle = (iasBlurEdge, iasStatic, iasTransparent);
  { Type of zoom animation }

  TZoomAnimationType = (zatSlide, zatFade, zatZoom, zatBounce);
  { Navigation actions for spatial selection }

  TSmartImageAction = (siaSelectNorth, siaSelectSouth, siaSelectWest, siaSelectEast);
  { Corner positions for small overlay icons (e.g., rotate handle) }

  TSmallPicPosition = (spTopLeft, spTopRight, spBottomLeft, spBottomRight);
  { Record storing the physical properties of an image on the canvas }

  TImagePosition = record
    FileName: string;
    Caption: string;
    Path: string;
    Hint: string;
    Left: Integer;
    Top: Integer;
    Width: Integer;
    Height: Integer;
    Rotation: Single;
  end;

  TImagePositions = array of TImagePosition;
  { ===================================================================
    TImageItem
    =================================================================== }
  { Internal data class representing a single image in the view.
    Handles current and target states for interpolation. }

  TImageItem = class
  private
    FSkImage: ISkImage;
    FImageIndex: Integer;
    FCaption: string;
    FPath: string;
    FCurrentRect: TRect;
    FTargetRect: TRect;
    FStartRect: TRect;
    FAnimationProgress: Double;
    FAnimating: Boolean;
    FDirection: TImageEntryStyle;
    FVisible: Boolean;
    FAlpha: Byte;
    FTargetAlpha: Byte;
    FFileName: string;
    FIsSelected: Boolean;
    FZoomProgress: Double;
    FHotZoom: Double;
    FHotZoomTarget: Double;
    FHint: string;
    FSmallPicIndex: Integer;
    OriginalTargetRect: TRect;
    FActualRotation: Single;
    FTargetRotation: Single;
    FGlitchIntensity: Single;
    FDominantColor: TAlphaColor;
    FInfoText: string;
    FIsInfoShowing: Boolean;
    FInfoProgress: Double;
    FHoverX: Single;      // Current X Offset from center
    FHoverY: Single;      // Current Y Offset from center
    FHoverVX: Single;     // Velocity X (Direction)
    FHoverVY: Single;     // Velocity Y (Direction)
    FGridSnapshot: ISkImage;
    FGridSnapshotSize: TSize;
    FCachedTextSnapshot: ISkImage;
    FCachedTextHash: Cardinal;
    FHasCustomPos: Boolean; // True once the user dragged the item away from its calculated grid position
    FEntryCompleted: Boolean; // True once the first entry (fly/laser) animation fully finished
  public
    constructor Create;
    destructor Destroy; override;

    { Image Data }
    property SkImage: ISkImage read FSkImage write FSkImage;
    property GridSnapshot: ISkImage read FGridSnapshot;
    property ImageIndex: Integer read FImageIndex write FImageIndex;
    property FileName: string read FFileName write FFileName;
    property Path: string read FPath write FPath;
    property DominantColor: TAlphaColor read FDominantColor write FDominantColor;

    { Position & Animation }
    property CurrentRect: TRect read FCurrentRect write FCurrentRect;
    property TargetRect: TRect read FTargetRect write FTargetRect;
    property StartRect: TRect read FStartRect write FStartRect;
    property AnimationProgress: Double read FAnimationProgress write FAnimationProgress;
    property Animating: Boolean read FAnimating write FAnimating;
    property Direction: TImageEntryStyle read FDirection write FDirection;
    property ZoomProgress: Double read FZoomProgress write FZoomProgress;

    { Visual State }
    property Visible: Boolean read FVisible write FVisible;
    property Alpha: Byte read FAlpha write FAlpha;
    property TargetAlpha: Byte read FTargetAlpha write FTargetAlpha;
    property IsSelected: Boolean read FIsSelected write FIsSelected;
    property ActualRotation: Single read FActualRotation write FActualRotation;
    property GlitchIntensity: Single read FGlitchIntensity write FGlitchIntensity;
    property HotZoom: Double read FHotZoom write FHotZoom;

    { Text Data }
    property Caption: string read FCaption write FCaption;
    property Hint: string read FHint write FHint;
    property InfoText: string read FInfoText write FInfoText;

    { UI Elements }
    property SmallPicIndex: Integer read FSmallPicIndex write FSmallPicIndex;
  end;
  { ===================================================================
    Event Types
    =================================================================== }

  TOnSelectedItemMouseDown = procedure(Sender: TObject; ImageItem: TImageItem; Index, X, Y: Integer; Button: TMouseButton; Shift: TShiftState) of object;

  TOnAllAnimationsFinished = procedure(Sender: TObject) of object;

  TOnSelectedImageDblClick = procedure(Sender: TObject; ImageItem: TImageItem; Index: Integer) of object;

  TImageSelectEvent = procedure(Sender: TObject; ImageItem: TImageItem; Index: Integer) of object;

  TOnCaptionClick = procedure(Sender: TObject; ImageItem: TImageItem; Index: Integer) of object;

  TSmallPicClickEvent = procedure(Sender: TObject; ImageItem: TImageItem; Index: Integer) of object;

  TImageLoadFailedEvent = procedure(Sender: TObject; const FileName: string; const ErrorMsg: string) of object;

  TImageHoverEvent = procedure(Sender: TObject; ImageItem: TImageItem; Index: Integer) of object;

  TImageFullscreenEvent = procedure(Sender: TObject; ImageItem: TImageItem; Index: Integer) of object;

  TActivationZone = record
    Name: string;
    Rect: TRectF;
  end;

  TSelectedImageEnterZoneEvent = procedure(Sender: TObject; ImageItem: TImageItem; const ZoneName: string) of object;
  { ===================================================================
    TFlowMasterItem - Virtual Item Access
    =================================================================== }
  { Provides direct array-like access to all items (including those not currently
    on screen) via the AllImageItems property. Changes here propagate to the
    master lists and the visual representation if visible. }

  TFlowMasterItem = class
  private
    FOwner: TObject;
    FIndex: Integer;
    procedure SetCaption(const Value: string);
    function GetCaption: string;
    procedure SetHint(const Value: string);
    function GetHint: string;
    procedure SetSmallPicIndex(const Value: Integer);
    function GetSmallPicIndex: Integer;
  public
    constructor Create(AOwner: TObject);
    property Caption: string read GetCaption write SetCaption;
    property Hint: string read GetHint write SetHint;
    property SmallPicIndex: Integer read GetSmallPicIndex write SetSmallPicIndex;
  end;
  { ===================================================================
    TImageLoadThread
    =================================================================== }
  { Background thread for decoding and resizing images off the UI thread }

  TImageLoadThread = class(TThread)
  private
    FCaption: string;
    FPath: string;
    FFileName: string;
    FSkImage: ISkImage;
    FHint: string;
    FOwner: TComponent;
    FSuccess: Boolean;
    FIndex: Integer;
    FSmallPicIndex: Integer;
    FInfoText: string;
    procedure SyncAddImage;
  protected
    procedure Execute; override;
  public
    constructor Create(const AFileName, ACaption, APath, AHint, AInfoText: string; AOwner: TComponent; AIndex: Integer; ASmallPicIndex: Integer = -1);
  end;
  { ===================================================================
    TAnimationThread
    =================================================================== }
  { Main physics loop thread. Updates animation states and triggers repaints. }

  TAnimationThread = class(TThread)
  private
    FOwner: TComponent;
    FLastTick: Cardinal;
    FStopRequested: Boolean;
  protected
    procedure Execute; override;
  public
    constructor Create(AOwner: TComponent);
    destructor Destroy; override;
    procedure Stop;
  end;
  { ===================================================================
    TSkFlowmotion
    =================================================================== }

  TSkFlowmotion = class(TSkCustomControl)
  private
    { --- Core Data Management --- }
    FImages: TList;                    { List of currently visible TImageItems (Paged) }
    FAllFiles: TStringList;            { Master list of all filenames }
    FAllCaptions: TStringList;         { Master list of all captions }
    FAllPaths: TStringList;            { Master list of all paths }
    FAllHints: TStringList;            { Master list of all hints }
    FAllSmallPicIndices: TList;        { Master list of SmallPic indices }
    FAllInfoTexts: TStringList;        { Master list of info texts }
    FMasterItem: TFlowMasterItem;       { Virtual item for property access }
    FMaxInternalPicSize: Integer;       { Max dimension for resized cached bitmaps }
    FTargetFPS: Integer;

    { --- Threading --- }
    FNextLoaderCoreIndex: Integer;
    FAnimationThread: TAnimationThread;
    FLoadingThreads: TList;
    FLoadingCount: Integer;
    FPerfCheckTick: Cardinal;

    { --- Animation State --- }
    FAnimationSpeed: Integer;
    FAnimationEasing: Boolean;
    FInFallAnimation: Boolean;
    FFallingOut: Boolean;
    FPageOutProgress: Double;
    FImageEntryStyle: TImageEntryStyle;
    FEntryPoint: TPoint;
    FInfoPanelStyle: TInfoAnimationStyle;
    FFullscreenAngle: TFullscreenAngle;
    FHotZoomMaxFactor: Single;
    FInfoPanelDirection: TInfoPanelDirection;
    FHoverAliveOnFullscreen: Boolean;

    { --- Clearing Animation State --- }
    FIsClearing: Boolean;
    FClearingStyle: TImageEntryStyle;
    FClearingTargetPos: TPoint;
    FClearZoomSelected: Boolean;

    { --- Layout & Geometry --- }
    FFlowLayout: TFlowLayout;
    FKeepSpaceforZoomed: Boolean;
    FSpacing: Integer;
    FKeepAspectRatio: Boolean;
    FMaxColumns: Integer;
    FMaxRows: Integer;
    FSorted: Boolean;
    FLoadedPositions: TImagePositions;
    FDragOffset: TPoint;
    FIsZoomedToFill: Boolean;
    FPreviousRotation: Single;
    FPrevRect: TRect;
    FFreeFloat: Boolean;

    { --- AliveHighlighter Config --- }
    FAliveHighlighterStyle: TAliveStyle;
    FAliveHighlighterColor: TAlphaColor;
    FAliveHighlighterShadowColor: TAlphaColor;
    FAliveHighlighterShadowBlur: Single;
    FAliveHighlighterShadowOffset: TPointF;
    FAliveHighlighterGlowAmount: Single;
    FAliveHighlighterAllowMoodSwings: Boolean;
    FAliveHighlighterRageColor: TAlphaColor;

    { --- Picture Pipeline --- }
    // Swap Chain for Thread Safety
    FExternalImage_A: ISkImage;
    FExternalImage_B: ISkImage;
    FUsingImageA: Boolean;

    { --- Visuals & Style --- }
    FBackgroundSkImage: ISkImage;
    FBackgroundNEWSkImage: ISkImage;
    FBackgroundColor: TAlphaColor;
    FBackgroundFadestage: Integer;
    FHotTrackColor: TAlphaColor;
    FHotTrackWidth: Integer;
    FHotTrackZoom: Boolean;
    FIsMouseOverInfoIndicator: Boolean;
    FBreathingPhase: Double;
    FBreathRotationEnabled: Boolean;
    FBreathingEnabled: Boolean;
    FZoomSelectedtoCenter: Boolean;
    FGlowColor: TAlphaColor;
    FGlowWidth: Integer;
    FItemBorderColor: TAlphaColor;
    FMitchellQuality: Boolean;

    { Caption Properties }
    FCaptionFont: TFont;
    FCaptionColor: TAlphaColor;
    FCaptionBackground: TAlphaColor;
    FSelectedCaptionColor: TAlphaColor;
    FSelectedCaptionBackground: TAlphaColor;
    FCaptionAlpha: Byte;
    FCaptionOffsetY: Integer;
    FShowCaptions: Boolean;
    FCaptionOnHoverOnly: Boolean;

    { Small Pictures & Overlays }
    FShowSmallPicOnlyOnHover: Boolean;
    FKeepAreaFreeRect: TRect;
    FCornerRadius: Single;
    FRotationAllowed: Boolean;
    FAnimatedBackground: Boolean;
    FParticles: TList<uSkFlowEffects.TParticle>;
    FSmallPicParticles: TList<uSkFlowEffects.TSmallPicParticle>;
    FEnableParticlesOnMouseClick: Boolean;
    FIsRotating: Boolean;
    FRotatingImage: TImageItem;
    FLastMouseAngle: Single;
    FGridOffsetY: Single;
    FStartingAngle: Single;
    FParticleColor: TAlphaColor;
    FRotateHandlePosition: TSmallPicPosition;
    FRotateHandleSize: Integer;
    FSurfaceEffect: TSurfaceEffect;
    FRoundEdges: Integer;
    FPictureBorderType: TPictureBorderType;
    FRotateDotColor: TAlphaColor;
    FRotateDotHotColor: TAlphaColor;
    FRotateDotDownColor: TAlphaColor;
    FTechBracketWidth: Integer;

    { Info Panel }
    FInfoFont: TFont;
    FInfoTextColor: TAlphaColor;
    FInfoPanelWidthPercent: Single;
    FHoverAlive: Boolean;
    FHoverAliveRange: Integer;
    FHoverAliveSpeed: Single;
    FInfoIndicatorColor: TAlphaColor;
    FShowInfoIndicator: Boolean;
    FShowInfoIndicatoralways: Boolean;
    FInfoIndicatorHotColor: TAlphaColor;
    FInfoIndicatorOnlyOnHover: Boolean;

    { Background Effects }
    FScaledBgSkImage: ISkImage;
    FBackgroundEffect: TBackgroundEffect;
    FMatrixCols: TArray<uSkFlowEffects.TMatrixColumn>;
    FMatrixFont: TFont;
    FMatrixColor: TAlphaColor;
    FMatrixHeadColor: TAlphaColor;
    FMatrixSpeed: Single;
    FMatrixFontSize: Single;
    FSpawningSmallPics: Boolean;
    FNeuralLinks: TList<uSkFlowEffects.TNeuralLink>;
    FNeuralFont: TFont;
    FNeuralLinksMaxWidth: Single;
    FAliveHighlighter: TAliveHighlighter;

    { WAVE HOTZOOM }
    FWaveActive: Boolean;
    FWaveCenter: TPointF;
    FWaveRadius: Single;
    FWaveSpeed: Single;
    FWaveWidth: Single;

    { Selection & Interaction }
    FSelectedImage: TImageItem;
    FWasSelectedItem: TImageItem;
    FCurrentSelectedIndex: Integer;
    FMaxZoomSize: Integer;
    FZoomAnimationType: TZoomAnimationType;
    FSelectedMovable: Boolean;
    FDraggingSelected: Boolean;
    FDraggingImage: Boolean;
    FDraggedImage: TImageItem;
    FHotItem: TImageItem;
    FActivationZones: array of TActivationZone;
    FOnCaptionClick: TOnCaptionClick;
    FAlphaStatic: Integer;
    FAlphaHotPhase: Integer;
    FAlphaHotSelected: Integer;
    FIsMouseOverHandle: Boolean;
    FShowInfoOnMiddleClick: Boolean;
    FOnFullscreenEnterFired: Boolean;
    FGestureStartPos: TPointF;
    FGestureActive: Boolean;
    FIsGestureZoomed: Boolean;
    FGestureZoomFactor: Single;
    FAlwaysShowInfo: Boolean;
    FDeleteClicked: Boolean;

    { --- Paging --- }
    FPageSize: Integer;
    FCurrentPage: Integer;
    FPageChangeInProgress: Boolean;
    FAutoScrollPageForNewAdded: Boolean;
    FTargetPage: Integer;

    { --- State --- }
    FActive: Boolean;

    {$IFDEF MSWINDOWS}
    FThreadPriority: TThreadPriority;
    {$ENDIF}

    { --- SmallPic Support --- }
    FSmallPicImageList: TImageList;
    FSmallPicPosition: TSmallPicPosition;
    FSmallPicVisible: Boolean;
    FSmallpicMargin: Integer;

    { --- Events --- }
    FOnImageLoad: TProc<TObject, string, Boolean>;
    FOnItemSelected: TImageSelectEvent;
    FOnSelectedItemMouseDown: TOnSelectedItemMouseDown;
    FOnAllAnimationsFinished: TOnAllAnimationsFinished;
    FOnSelectedImageDblClick: TOnSelectedImageDblClick;
    FOnSelectedImageEnterZone: TSelectedImageEnterZoneEvent;
    FOnImageLoadFailed: TImageLoadFailedEvent;
    FOnImageMouseEnter: TImageHoverEvent;
    FOnImageMouseLeave: TImageHoverEvent;
    FOnSmallPicClick: TSmallPicClickEvent;
    FOnFullscreenEnter: TImageFullscreenEvent;

    { --- Internal Methods - Animation --- }
    procedure StartAnimationThread;
    procedure StopAnimationThread;
    procedure ThreadSafeInvalidate;
    procedure ThreadSafeRepaint;
    procedure ThreadSafeFireAllAnimationsFinished;
    procedure PerformAnimationUpdate(DeltaMS: Cardinal);
    function AnimationsRunning: Boolean;
    function EaseInOutQuad(t: Double): Double;
    function GetEntryDirection: TImageEntryStyle;
    procedure FreeAllImagesAndClearLists;
    procedure UpdateGridSnapshot(ImageItem: TImageItem; const TargetSize: TSize);
    procedure AnimateImage(ImageItem: TImageItem; EntryStyle: TImageEntryStyle; UseSavedPosition: Boolean; SavedTargetRect: TRect);
    procedure StartZoomAnimation(ImageItem: TImageItem; ZoomIn: Boolean);
    procedure DrawImageWithEffect(const ACanvas: ISkCanvas; const ImageItem: TImageitem; const DstRect: TRectF; const BasePaint: ISkPaint);
    function CalculateClearingTarget(ImageItem: TImageItem; FallingTargetPos: TRect; FallingStyle: TImageEntryStyle; ZoominSelected: Boolean; SelectedTargetPos: TRect; Index: Integer): TRect;
    procedure DrawFluidInfo(const AItem: TImageItem; const VisualRect: TRectF; ACanvas: ISkCanvas);
    procedure DrawFluidInfo_Static(const AItem: TImageItem; const VisualRect: TRectF; ACanvas: ISkCanvas; TextSnapshot: ISkImage; const CurrentPanelLeft, CurrentPanelRight, CurrentPanelTop, CurrentPanelBottom: Single; const BreathingPulse: Single; const ZoomFactor: Single; const InfoLines: TStringList; const LineSpacing: Single; const Paint: ISkPaint; const SkFont: ISkFont; const MaxLines: Integer; const ActualDirection: TInfoPanelDirection);
    procedure DrawFluidInfo_BlurEdge(const AItem: TImageItem; const VisualRect: TRectF; ACanvas: ISkCanvas; TextSnapshot: ISkImage; const CurrentPanelLeft, CurrentPanelRight, CurrentPanelTop, CurrentPanelBottom: Single; const WaveX, WaveY: Single; const BreathingPulse, ZoomFactor: Single; const InfoLines: TStringList; const LineSpacing: Single; const Paint: ISkPaint; const SkFont: ISkFont; const MaxLines: Integer; const ActualDirection: TInfoPanelDirection);
    procedure DrawFluidInfo_Transparent(const AItem: TImageItem; const VisualRect: TRectF; ACanvas: ISkCanvas; TextSnapshot: ISkImage; const CurrentPanelLeft, CurrentPanelRight, CurrentPanelTop, CurrentPanelBottom: Single; const BreathingPulse: Single; const ZoomFactor: Single; const InfoLines: TStringList; const LineSpacing: Single; const Paint: ISkPaint; const SkFont: ISkFont; const MaxLines: Integer; const ActualDirection: TInfoPanelDirection);
    procedure DrawInfoIndicator(ACanvas: ISkCanvas; const VisualRect: TRectF; const AItem: TImageItem);
    procedure CalculateLayout;
    procedure CalculateLayoutSorted;
    procedure CalculateLayoutPLACEHOLDER;
    function IsAreaFree(const Grid: TBooleanGrid; Row, Col, SpanRows, SpanCols: Integer): Boolean;
    procedure MarkAreaOccupied(var Grid: TBooleanGrid; Row, Col, SpanRows, SpanCols: Integer);
    function PlaceImage(ImageItem: TImageItem; var Grid: TBooleanGrid; Row, Col, SpanRows, SpanCols: Integer; BaseCellWidth, BaseCellHeight: Integer): Boolean;
    function GetOptimalSize(const OriginalWidth, OriginalHeight: Integer; const MaxWidth, MaxHeight: Double): TSize;
    procedure DrawBackgroundEffects(const ACanvas: ISkCanvas; const ADest: TRectF; const Paint: ISkPaint);
    procedure GenerateNeuralLinks;
    procedure InitMatrix;
    function GetLiveImageDataString(ImgIdx: Integer): string;
    procedure DrawSmallPicOverlay(const Item: TImageItem; const BaseRect: TRectF; ACanvas: ISkCanvas; Paint: ISkPaint);
    procedure DrawAndAnimateParticles(const ACanvas: ISkCanvas);

    { --- Internal Methods - Paging --- }
    function GetPageCount: Integer;
    function GetPageStartIndex: Integer;
    function GetPageEndIndex: Integer;
    procedure ShowPage(Page: Integer);
    procedure NextPage;
    procedure PrevPage;

    { --- Internal Methods - Threading --- }
    procedure ThreadFinished(Thread: TImageLoadThread);

    { --- Internal Methods - Utilities --- }
    procedure SetSelectedImage(ImageItem: TImageItem; Index: Integer);
    function GetImageItem(Index: Integer): TImageItem;
    function GetImageCount: Integer;
    function GetRotateHandleRect(const ItemRect: TRect): TRect;
    function GetLoadingCount: Integer;
    function BitmapToSkImage(Bmp: TBitmap): ISkImage;
    function GetMasterItem(Index: Integer): TFlowMasterItem;
    function GetSmallPicBitmap(const Index: Integer): TBitmap;
    function GetVisualRect(ImageItem: TImageItem): TRectF;
    function GetLocalPoint(const P: TPointF; const Rect: TRectF; AngleDeg: Single): TPointF;
    function ResizeImageIfNeeded(const Source: ISkImage): ISkImage;
    function GetInfoPanelRect(const AItem: TImageItem; const VisualRect: TRectF): TRectF;
    procedure UpdateHighlighter(DeltaTime: Single);

    { --- Property Setters --- }
    procedure SetActive(Value: Boolean);
    procedure SetSelectedMovable(Value: Boolean);
    procedure SetHotZoomMaxFactor(const Value: Single);
    procedure SetSorted(Value: Boolean);
    procedure SetKeepSpaceforZoomed(Value: Boolean);
    {$IFDEF MSWINDOWS}
    procedure SetThreadPriority(Value: TThreadPriority);
    {$ENDIF}
    procedure SetMaxZoomSize(Value: Integer);
    procedure SetHotTrackColor(Value: TAlphaColor);
    procedure SetGlowColor(Value: TAlphaColor);
    procedure SetGlowWidth(Value: Integer);
    procedure SetHotTrackWidth(Value: Integer);
    procedure SetAnimationSpeed(const Value: Integer);
    procedure SetSpacing(const Value: Integer);
    procedure SetKeepAspectRatio(const Value: Boolean);
    procedure SetHotTrackZoom(const Value: Boolean);
    procedure SetZoomSelectedtoCenter(Value: Boolean);
    procedure SetBreathingEnabled(Value: Boolean);
    procedure SetBackgroundColor(const Value: TAlphaColor);
    procedure SetMaxColumns(const Value: Integer);
    procedure SetMaxRows(const Value: Integer);
    procedure SetCaptionFont(Value: TFont);
    procedure SetCaptionColor(Value: TAlphaColor);
    procedure SetCaptionBackground(Value: TAlphaColor);
    procedure SetCaptionAlpha(Value: Byte);
    procedure SetCaptionOffsetY(Value: Integer);
    procedure SetShowCaptions(Value: Boolean);
    procedure SetCaptionOnHoverOnly(Value: Boolean);
    procedure SetShowSmallPicOnlyOnHover(const Value: Boolean);
    procedure SetSelectedCaptionColor(Value: TAlphaColor);
    procedure SetRotateDotColor(Value: TAlphaColor);
    procedure SetRotateDotHotColor(Value: TAlphaColor);
    procedure SetRotateDotDownColor(Value: TAlphaColor);
    procedure SetSelectedCaptionBackground(Value: TAlphaColor);
    procedure SetKeepAreaFreeRect(const Value: TRect);
    procedure SetAutoScrollPageForNewAdded(Value: Boolean);
    procedure SetInfoPanelDirection(const Value: TInfoPanelDirection);
    procedure SetSmallPicVisible(const Value: Boolean);
    procedure SetEnableParticlesOnMouseClick(const Value: Boolean);
    procedure SetPageSize(Value: Integer);
    procedure SetHoverAlive(const Value: Boolean);
    procedure SetHoverAliveRange(const Value: Integer);
    procedure SetCornerRadius(const Value: Single);
    procedure SetRotationAllowed(const Value: Boolean);
    procedure SetAnimatedBackground(const Value: Boolean);
    procedure SetInfoIndicatorColor(const Value: TAlphaColor);
    procedure SetBackgroundEffect(const Value: TBackgroundEffect);
    procedure SetMatrixColor(const Value: TAlphaColor);
    procedure SetMatrixHeadColor(const Value: TAlphaColor);
    procedure SetMatrixFontSize(const Value: Single);
    procedure SetMatrixSpeed(const Value: Single);
    procedure SetParticleColor(const Value: TAlphaColor);
    procedure SetStartingAngle(const Value: Single);
    procedure SetSurfaceEffect(const Value: TSurfaceEffect);
    procedure SetRoundEdges(const Value: Integer);
    procedure SetPictureBorderType(const Value: TPictureBorderType);
    procedure SetOnSmallPicClick(const Value: TSmallPicClickEvent);
    procedure SetTechBracketWidth(const Value: Integer);
    procedure SetBreathRotationEnabled(const Value: Boolean);
    procedure SetInfoFont(Value: TFont);
    procedure SetInfoTextColor(Value: TAlphaColor);
    procedure SetInfoPanelWidthPercent(Value: Single);
    procedure SetRotateHandleSize(const Value: Integer);
    procedure SetInfoPanelStyle(const Value: TInfoAnimationStyle);
    procedure SetInfoIndicatorHotColor(const Value: TAlphaColor);
    procedure SetShowInfoOnMiddleClick(const Value: Boolean);
    procedure SetAlwaysShowInfo(const Value: Boolean);
    procedure SetDeleteClicked(const Value: Boolean);
    procedure SetItemBorderColor(const Value: TAlphaColor);
    procedure SetTargetFPS(const Value: Integer);
    procedure SetMitchellQuality(const Value: Boolean);
    procedure SetInfoIndicatorOnlyOnHover(const Value: Boolean);
    procedure SetExternalStreamImage(const Value: ISkImage);
    procedure SetAliveHighlighterStyle(const Value: TAliveStyle);
    procedure SetAliveHighlighterColor(const Value: TAlphaColor);
    procedure SetAliveHighlighterShadowColor(const Value: TAlphaColor);
    procedure SetAliveHighlighterShadowBlur(const Value: Single);
    procedure SetAliveHighlighterShadowOffset(const Value: TPointF);
    procedure SetAliveHighlighterGlowAmount(const Value: Single);
    procedure SetAliveHighlighterAllowMoodSwings(const Value: Boolean);
    procedure SetAliveHighlighterRageColor(const Value: TAlphaColor);
    procedure SetWaveActive(const Value: Boolean);
  protected
    { Paint Overrides }
    procedure Draw(const ACanvas: ISkCanvas; const ADest: TRectF; const AOpacity: Single); override;
    procedure Resize; override;

    { Event Handlers }
    procedure DoImageLoad(const FileName: string; Success: Boolean);
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Single); override;
    procedure KeyDown(var Key: Word; var KeyChar: WideChar; Shift: TShiftState); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Single); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Single); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { --- Layout Management --- }
    { Sets the layout mode and recalculates positions }
    procedure SetFlowLayout(Value: TFlowLayout);

    { Position Persistence }
    procedure SavePositionsToFile(const FileName: string);
    procedure LoadPositionsFromFile(const FileName: string);
    procedure SavePositionsToStream(Stream: TStream);
    procedure LoadPositionsFromStream(Stream: TStream);

    { Advanced Positioning }
    procedure AddImagesWithPositions(const FileNames, Captions, Paths, Hints, Infos, Rotations: TStringList; const Positions: array of TImagePosition);
    function GetCurrentPositions: TImagePositions;
    procedure ResetPositions;
    procedure ResetAllRotations;

    { --- Image Management --- }
    { Adds a single image synchronously }
    procedure AddImage(const FileName: string; const AHint: string = ''; ASmallPicIndex: Integer = -1); overload;

    { Adds a single image with full metadata }
    procedure AddImage(const FileName, ACaption, APath, AHint, AInfoText: string; ASmallPicIndex: Integer = -1); overload;

    { Adds a bitmap directly }
    procedure AddImage(Bitmap: TBitmap); overload;

    { Adds a file asynchronously }
    procedure AddImageAsync(const FileName: string; const ACaption: string = ''; const APath: string = ''; const AHint: string = ''; const AInfo: string = ''; ASmallPicIndex: Integer = -1);

    { Adds multiple images synchronously }
    procedure AddImages(const FileNames, Captions, Paths, Hints, Infos: TStringList; const SmallPicIndices: TList = nil);

    { Adds multiple images asynchronously }
    procedure AddImagesAsync(const FileNames, Captions, Paths, Hints, Infotxts: TStringList; const SmallPicIndices: TList = nil);

    { Inserts an image at a specific spot }
    procedure InsertImage(Pic: TBitmap; const XFileName, XCaption, XPath, XHint, XInfo: string; ASmallPicIndex: Integer = -1);
    procedure InsertImageAsync(const FileName, Caption, Path, Hint, Info: string; ASmallPicIndex: Integer = -1);

    { Replaces an image at Index }
    procedure SetImage(Index: Integer; Bitmap: TBitmap);

    { Removes image with animation }
    procedure RemoveImage(Index: Integer; Animated: Boolean = True); overload;
    procedure RemoveImage(Index: Integer; Animated: Boolean; FallingTargetPos: TRect; FallingStyle: TImageEntryStyle); overload;

    { Clears all images }
    procedure Clear(animated: Boolean; ZoominSelected: Boolean; SelectedTargetPos, FallingTargetPos: TRect; FallingStyle: TImageEntryStyle = iesFromBottom); overload;
    procedure Clear(animated: Boolean; ZoominSelected: Boolean = false); overload;
    procedure ClearNonThreaded(animated: Boolean; ZoominSelected: Boolean; SelectedTargetPos, FallingTargetPos: TRect; FallingStyle: TImageEntryStyle = iesFromBottom; AndFree: Boolean = true);

    { Reorders images }
    procedure MoveImageToPos(RelIndexFrom, RelIndexTo: Integer);

    { --- Activation Zones --- }
    procedure AddActivationZone(const AName: string; const ARect: TRectF);
    procedure ClearActivationZones;

    { --- Navigation & Selection --- }
    procedure SelectNextImage;
    procedure SelectPreviousImage;
    procedure DeselectZoomedImage;
    procedure ScrollToIndex(Index: Integer; Animate: Boolean = True);
    procedure ZoomSelectedToFull;

    { Spatial Selection logic }
    function GetSpatialCandidate(CurrentImage: TImageItem; const Action: TSmartImageAction): TImageItem;
    procedure SelectNorth;
    procedure SelectSouth;
    procedure SelectWest;
    procedure SelectEast;

    { --- Search & Retrieval --- }
    function FindImageByPath(const Path: string): TImageItem;
    function FindImageByCaption(const Caption: string): TImageItem;
    function GetImageIndex(ImageItem: TImageItem): Integer;
    function GetImageAtPoint(X, Y: Single): TImageItem;

    { --- Utilities --- }
    function GetPicture(index: Integer): TBitmap;
    procedure SetBackgroundpicture(const Path: string);
    procedure WaitForAllLoads;
    procedure PutAllToAngle(const Angle: Single);
    procedure RotateAllBy(const AngleDelta: Single);
    procedure ShowInfoPanel(ImageItem: TImageItem);

    { --- AliveHighlighter --- }
    procedure SendAliveHighlighterToImage(Index: Integer);
    procedure ExitAliveHighlighter;

    { --- HotZoomWave --- }
    procedure TriggerHotZoomWave(const CenterX, CenterY: Single; Speed: Single = 500.0; Width: Single = 150.0);
    procedure TriggerHotZoomItem(const ItemIndex: Integer);

    { --- Public Properties --- }
    property MaxZoomSize: Integer read FMaxZoomSize write SetMaxZoomSize default DEFAULT_MAX_ZOOM_SIZE;
    property HotTrackColor: TAlphaColor read FHotTrackColor write SetHotTrackColor;
    property GlowColor: TAlphaColor read FGlowColor write SetGlowColor;
    property GlowWidth: Integer read FGlowWidth write SetGlowWidth;
    property ItemBorderColor: TAlphaColor read FItemBorderColor write SetItemBorderColor;
    property HotTrackWidth: Integer read FHotTrackWidth write SetHotTrackWidth;
    property ShowSmallPicOnlyOnHover: Boolean read FShowSmallPicOnlyOnHover write SetShowSmallPicOnlyOnHover default True;
    property CaptionOnHoverOnly: Boolean read FCaptionOnHoverOnly write SetCaptionOnHoverOnly default True;
    property PageCount: Integer read GetPageCount;
    property CurrentSelectedIndex: Integer read FCurrentSelectedIndex;
    property ImageCount: Integer read GetImageCount;
    property LoadingCount: Integer read GetLoadingCount;
    property SelectedImage: TImageItem read FSelectedImage;

    { Default property to access items by index }
    property Items[Index: Integer]: TImageItem read GetImageItem; default;
    property Images[Index: Integer]: TImageItem read GetImageItem;
    property AllImageItems[Index: Integer]: TFlowMasterItem read GetMasterItem;

    property TechBracketWidth: Integer read FTechBracketWidth write SetTechBracketWidth;
    property DeleteClicked: Boolean read FDeleteClicked write SetDeleteClicked;
    property GestureZoomFactor: Single read FGestureZoomFactor write FGestureZoomFactor;

  { --- Published Properties (Design Time) --- }
  published
    property FlowLayout: TFlowLayout read FFlowLayout write SetFlowLayout;
    property AnimationSpeed: Integer read FAnimationSpeed write SetAnimationSpeed default DEFAULT_ANIMATION_SPEED;
    property SelectedMovable: Boolean read FSelectedMovable write SetSelectedMovable default false;
    property Sorted: Boolean read FSorted write SetSorted default True;
    property FreeFloat: Boolean read FFreeFloat write FFreeFloat;
    property KeepSpaceforZoomed: Boolean read FKeepSpaceforZoomed write SetKeepSpaceforZoomed default false;
    property Spacing: Integer read FSpacing write SetSpacing default 0;
    property KeepAspectRatio: Boolean read FKeepAspectRatio write SetKeepAspectRatio default True;
    property HotTrackZoom: Boolean read FHotTrackZoom write SetHotTrackZoom default True;
    property BreathingEnabled: Boolean read FBreathingEnabled write SetBreathingEnabled default True;
    property ZoomSelectedtoCenter: Boolean read FZoomSelectedtoCenter write SetZoomSelectedtoCenter default True;
    property BackgroundColor: TAlphaColor read FBackgroundColor write SetBackgroundColor;
    property MaxColumns: Integer read FMaxColumns write SetMaxColumns default 0;
    property MaxRows: Integer read FMaxRows write SetMaxRows default 0;
    property AnimationEasing: Boolean read FAnimationEasing write FAnimationEasing default True;
    property ExternalStreamImage: ISkImage read FExternalImage_A write SetExternalStreamImage;

    { Events }
    property OnImageLoad: TProc<TObject, string, Boolean> read FOnImageLoad write FOnImageLoad;
    property OnItemSelected: TImageSelectEvent read FOnItemSelected write FOnItemSelected;
    property Active: Boolean read FActive write SetActive default True;
    {$IFDEF MSWINDOWS}
    property ThreadPriority: TThreadPriority read FThreadPriority write SetThreadPriority;
    {$ENDIF}
    property OnSelectedItemMouseDown: TOnSelectedItemMouseDown read FOnSelectedItemMouseDown write FOnSelectedItemMouseDown;
    property OnAllAnimationsFinished: TOnAllAnimationsFinished read FOnAllAnimationsFinished write FOnAllAnimationsFinished;
    property OnSelectedImageDblClick: TOnSelectedImageDblClick read FOnSelectedImageDblClick write FOnSelectedImageDblClick;

    property ZoomAnimationType: TZoomAnimationType read FZoomAnimationType write FZoomAnimationType default zatSlide;
    property PageSize: Integer read FPageSize write SetPageSize;
    property CurrentPage: Integer read FCurrentPage;
    property HoverAliveOnFullscreen: Boolean read FHoverAliveOnFullscreen write FHoverAliveOnFullscreen default True;
    property ImageEntryStyle: TImageEntryStyle read FImageEntryStyle write FImageEntryStyle default iesRandom;
    property EntryPoint: TPoint read FEntryPoint write FEntryPoint;
    property OnSelectedImageEnterZone: TSelectedImageEnterZoneEvent read FOnSelectedImageEnterZone write FOnSelectedImageEnterZone;

    { Captions }
    property ShowCaptions: Boolean read FShowCaptions write SetShowCaptions default false;
    property InfoFont: TFont read FInfoFont write SetInfoFont;
    property InfoTextColor: TAlphaColor read FInfoTextColor write SetInfoTextColor default TAlphaColors.Aqua;
    property InfoPanelWidthPercent: Single read FInfoPanelWidthPercent write SetInfoPanelWidthPercent;
    property CaptionFont: TFont read FCaptionFont write SetCaptionFont;
    property CaptionColor: TAlphaColor read FCaptionColor write SetCaptionColor;
    property CaptionBackground: TAlphaColor read FCaptionBackground write SetCaptionBackground;
    property CaptionAlpha: Byte read FCaptionAlpha write SetCaptionAlpha default 140;
    property CaptionOffsetY: Integer read FCaptionOffsetY write SetCaptionOffsetY default 8;
    property OnCaptionClick: TOnCaptionClick read FOnCaptionClick write FOnCaptionClick;

    { Rotate Handles / Dots }
    property RotateDotColor: TAlphaColor read FRotateDotColor write SetRotateDotColor;
    property RotateDotHotColor: TAlphaColor read FRotateDotHotColor write SetRotateDotHotColor;
    property RotateDotDownColor: TAlphaColor read FRotateDotDownColor write SetRotateDotDownColor;
    property SelectedCaptionColor: TAlphaColor read FSelectedCaptionColor write SetSelectedCaptionColor;
    property SelectedCaptionBackground: TAlphaColor read FSelectedCaptionBackground write SetSelectedCaptionBackground;

    { Layout Constraints }
    property KeepAreaFreeRect: TRect read FKeepAreaFreeRect write SetKeepAreaFreeRect;
    property AutoScrollPageForNewAdded: Boolean read FAutoScrollPageForNewAdded write SetAutoScrollPageForNewAdded default False;

    { Events }
    property OnImageLoadFailed: TImageLoadFailedEvent read FOnImageLoadFailed write FOnImageLoadFailed;
    property OnImageMouseEnter: TImageHoverEvent read FOnImageMouseEnter write FOnImageMouseEnter;
    property OnImageMouseLeave: TImageHoverEvent read FOnImageMouseLeave write FOnImageMouseLeave;

    { Small Pictures }
    property SmallPicImageList: TImageList read FSmallPicImageList write FSmallPicImageList;
    property SmallPicPosition: TSmallPicPosition read FSmallPicPosition write FSmallPicPosition;
    property SmallpicMargin: Integer read FSmallpicMargin write FSmallpicMargin;
    property SmallPicVisible: Boolean read FSmallPicVisible write SetSmallPicVisible default True;
    property OnSmallPicClick: TSmallPicClickEvent read FOnSmallPicClick write SetOnSmallPicClick;

    { Visuals }
    property CornerRadius: Single read FCornerRadius write SetCornerRadius;
    property RotateHandleSize: Integer read FRotateHandleSize write SetRotateHandleSize;
    property RotationAllowed: Boolean read FRotationAllowed write SetRotationAllowed default True;
    property RotateHandlePosition: TSmallPicPosition read FRotateHandlePosition write FRotateHandlePosition default spTopRight;
    property AnimatedBackground: Boolean read FAnimatedBackground write SetAnimatedBackground default False;
    property ParticleColor: TAlphaColor read FParticleColor write SetParticleColor;
    property StartingAngle: Single read FStartingAngle write SetStartingAngle;
    property EnableParticlesOnMouseClick: Boolean read FEnableParticlesOnMouseClick write SetEnableParticlesOnMouseClick default False;
    property SurfaceEffect: TSurfaceEffect read FSurfaceEffect write SetSurfaceEffect default sueNone;
    property RoundEdges: Integer read FRoundEdges write SetRoundEdges default 0;
    property PictureBorderType: TPictureBorderType read FPictureBorderType write SetPictureBorderType default btTech;
    property AlphaStatic: Integer read FAlphaStatic write FAlphaStatic;
    property AlphaHotPhase: Integer read FAlphaHotPhase write FAlphaHotPhase;
    property AlphaHotSelected: Integer read FAlphaHotSelected write FAlphaHotSelected;

    { Internal Constraints }
    property MaxInternalPicSize: Integer read FMaxInternalPicSize write FMaxInternalPicSize default 720;
    property TargetFPS: Integer read FTargetFPS write SetTargetFPS default 60;
    property BreathRotationEnabled: Boolean read FBreathRotationEnabled write SetBreathRotationEnabled default True;
    property FullscreenAngle: TFullscreenAngle read FFullscreenAngle write FFullscreenAngle;

    { Info Panel }
    property InfoPanelAnimationStyle: TInfoAnimationStyle read FInfoPanelStyle write SetInfoPanelStyle;
    property HotZoomMaxFactor: Single read FHotZoomMaxFactor write SetHotZoomMaxFactor;
    property InfoPanelDirection: TInfoPanelDirection read FInfoPanelDirection write SetInfoPanelDirection;
    property HoverAlive: Boolean read FHoverAlive write SetHoverAlive default False;
    property HoverAliveRange: Integer read FHoverAliveRange write SetHoverAliveRange default 8;
    property HoverAliveSpeed: Single read FHoverAliveSpeed write FHoverAliveSpeed;
    property InfoIndicatorColor: TAlphaColor read FInfoIndicatorColor write SetInfoIndicatorColor;
    property ShowInfoIndicator: Boolean read FShowInfoIndicator write FShowInfoIndicator;
    property ShowInfoIndicatoralways: Boolean read FShowInfoIndicatoralways write FShowInfoIndicatoralways;
    property InfoIndicatorHotColor: TAlphaColor read FInfoIndicatorHotColor write SetInfoIndicatorHotColor;
    property ShowInfoOnMiddleClick: Boolean read FShowInfoOnMiddleClick write SetShowInfoOnMiddleClick;
    property AlwaysShowInfo: Boolean read FAlwaysShowInfo write SetAlwaysShowInfo default False;
    property MitchellQuality: Boolean read FMitchellQuality write SetMitchellQuality default True;
    property InfoIndicatorOnlyOnHover: Boolean read FInfoIndicatorOnlyOnHover write SetInfoIndicatorOnlyOnHover default True;

    { Backgrounds }
    property BackgroundEffect: uSkFlowEffects.TBackgroundEffect read FBackgroundEffect write SetBackgroundEffect;
    property MatrixFont: TFont read FMatrixFont write FMatrixFont;
    property MatrixColor: TAlphaColor read FMatrixColor write SetMatrixColor;
    property MatrixHeadColor: TAlphaColor read FMatrixHeadColor write SetMatrixHeadColor;
    property MatrixSpeed: Single read FMatrixSpeed write SetMatrixSpeed;
    property MatrixFontSize: Single read FMatrixFontSize write SetMatrixFontSize;

    { AliveHighlighter Properties }
    property HighlighterStyle: TAliveStyle read FAliveHighlighterStyle write SetAliveHighlighterStyle default asSnake;
    property HighlighterColor: TAlphaColor read FAliveHighlighterColor write SetAliveHighlighterColor default TAlphaColors.Cyan;
    property HighlighterShadowColor: TAlphaColor read FAliveHighlighterShadowColor write SetAliveHighlighterShadowColor default TAlphaColors.Black;
    property HighlighterShadowBlur: Single read FAliveHighlighterShadowBlur write SetAliveHighlighterShadowBlur;
    property HighlighterShadowOffset: TPointF read FAliveHighlighterShadowOffset write SetAliveHighlighterShadowOffset;
    property HighlighterGlowAmount: Single read FAliveHighlighterGlowAmount write SetAliveHighlighterGlowAmount;
    property HighlighterAllowMoodSwings: Boolean read FAliveHighlighterAllowMoodSwings write SetAliveHighlighterAllowMoodSwings default True;
    property HighlighterRageColor: TAlphaColor read FAliveHighlighterRageColor write SetAliveHighlighterRageColor default TAlphaColors.Red;

    { Events }
    property OnFullscreenEnter: TImageFullscreenEvent read FOnFullscreenEnter write FOnFullscreenEnter;

    { Standard FMX Properties }
    property Align;
    property Anchors;
    property Enabled;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property TabOrder;
    property TabStop;
    property Visible;
    property OnClick;
    property OnDblClick;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnResize;
  end;

procedure Register;

implementation
{ *******************************************************************************
  GLOBAL VARIABLES & HELPERS
  ******************************************************************************* }

{
  Global pointer used in Sort comparison functions.
  Since generic sorters usually don't allow passing arbitrary contexts, we store
  the reference item here temporarily to compare against other items.
}

var
  GlobalSortHotItem: TImageItem;
  GlobalSortSelectedItem: TImageItem;
  GMinFrameTime: Cardinal;
{ -------------------------------------------------------------------------------
  COMPONENT REGISTRATION
  ------------------------------------------------------------------------------- }

procedure Register;
begin
  RegisterComponents('LaMita Components', [TSkFlowmotion]);
end;
{ -------------------------------------------------------------------------------
  CROSS-PLATFORM HELPER: GET TICK COUNT
  ------------------------------------------------------------------------------- }

function GetTickCount: Cardinal;
begin
  Result := TThread.GetTickCount;
end;
{ *******************************************************************************
  TFlowMasterItem IMPLEMENTATION
  ******************************************************************************* }

constructor TFlowMasterItem.Create(AOwner: TObject);
begin
  inherited Create;
  FOwner := AOwner;
  FIndex := -1;
end;

function TFlowMasterItem.GetCaption: string;
begin
  Result := (FOwner as TSkFlowmotion).FAllCaptions[FIndex];
end;

procedure TFlowMasterItem.SetCaption(const Value: string);
var
  Flow: TSkFlowmotion;
  PageStart, RelIndex: Integer;
begin
  Flow := TSkFlowmotion(FOwner);

  // 1. Update Master List (Persistent storage)
  if (FIndex >= 0) and (FIndex < Flow.FAllCaptions.Count) then
    Flow.FAllCaptions[FIndex] := Value;

  // 2. Update Visible Item (Real-time update if on screen)
  if Flow.Visible then
  begin
    PageStart := Flow.FCurrentPage * Flow.FPageSize;

    // Check if this item belongs to the currently visible page
    if (FIndex >= PageStart) and (FIndex < PageStart + Flow.FPageSize) then
    begin
      RelIndex := FIndex - PageStart;

      // Safety check to ensure the visual list has this item
      if (RelIndex >= 0) and (RelIndex < Flow.FImages.Count) then
      begin
        TImageItem(Flow.FImages[RelIndex]).Caption := Value;
        Flow.Repaint; // Trigger redraw to show change immediately
      end;
    end;
  end;
end;

procedure TFlowMasterItem.SetHint(const Value: string);
var
  Flow: TSkFlowmotion;
  PageStart, RelIndex: Integer;
begin
  Flow := TSkFlowmotion(FOwner);

  // 1. Update Master List (Persistent storage)
  if (FIndex >= 0) and (FIndex < Flow.FAllHints.Count) then
    Flow.FAllHints[FIndex] := Value;

  // 2. Update Visible Item (Real-time update if on screen)
  if Flow.Visible then
  begin
    PageStart := Flow.FCurrentPage * Flow.FPageSize;

    // Check if this item belongs to the currently visible page
    if (FIndex >= PageStart) and (FIndex < PageStart + Flow.FPageSize) then
    begin
      RelIndex := FIndex - PageStart;

      if (RelIndex >= 0) and (RelIndex < Flow.FImages.Count) then
      begin
        TImageItem(Flow.FImages[RelIndex]).Hint := Value;
        // Hint usually appears on hover, so Repaint is good to have ready
        Flow.Repaint;
      end;
    end;
  end;
end;

procedure TFlowMasterItem.SetSmallPicIndex(const Value: Integer);
var
  Flow: TSkFlowmotion;
  PageStart, RelIndex: Integer;
begin
  Flow := TSkFlowmotion(FOwner);

  // 1. Update Master List (Persistent storage)
  if (FIndex >= 0) and (FIndex < Flow.FAllSmallPicIndices.Count) then
    Flow.FAllSmallPicIndices[FIndex] := Pointer(Value);

  // 2. Update Visible Item (Real-time update if on screen)
  if Flow.Visible then
  begin
    PageStart := Flow.FCurrentPage * Flow.FPageSize;

    // Check if this item belongs to the currently visible page
    if (FIndex >= PageStart) and (FIndex < PageStart + Flow.FPageSize) then
    begin
      RelIndex := FIndex - PageStart;

      if (RelIndex >= 0) and (RelIndex < Flow.FImages.Count) then
      begin
        TImageItem(Flow.FImages[RelIndex]).SmallPicIndex := Value;
        Flow.Repaint; // Trigger redraw to show/hide new icon
      end;
    end;
  end;
end;

function TFlowMasterItem.GetHint: string;
begin
  Result := (FOwner as TSkFlowmotion).FAllHints[FIndex];
end;

function TFlowMasterItem.GetSmallPicIndex: Integer;
begin
  Result := Integer((FOwner as TSkFlowmotion).FAllSmallPicIndices[FIndex]);
end;
{ *******************************************************************************
  TAnimationThread IMPLEMENTATION
  ******************************************************************************* }

constructor TAnimationThread.Create(AOwner: TComponent);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FOwner := AOwner;
  FLastTick := GetTickCount;
  FStopRequested := False;

    {$IFDEF MSWINDOWS}
  if AOwner is TSkFlowmotion then
    Priority := (AOwner as TSkFlowmotion).FThreadPriority
  else
    Priority := tpNormal;
  {$ENDIF}
end;

destructor TAnimationThread.destroy;
begin
  inherited;
end;

procedure TAnimationThread.Stop;
begin
  FStopRequested := True;
end;

procedure TAnimationThread.Execute;
var
  NowTick, LastTick, ElapsedMS, SleepTime: Cardinal;
begin
  LastTick := GetTickCount;
  while not Terminated and not FStopRequested do
  begin
    { Perform animation calculations }
    if FOwner is TSkFlowmotion then
      (FOwner as TSkFlowmotion).PerformAnimationUpdate(GetTickCount - LastTick);

    { Maintain Frame Rate }
    NowTick := GetTickCount;
    ElapsedMS := NowTick - LastTick;
    LastTick := NowTick;
    SleepTime := 0;

    // Use the global GMinFrameTime
    if ElapsedMS < GMinFrameTime then
      SleepTime := 16 + GMinFrameTime - ElapsedMS;

    if FStopRequested then
      Break;

    if SleepTime > 0 then
      Sleep(SleepTime);
  end;
end;
{ *******************************************************************************
  TImageItem IMPLEMENTATION
  ******************************************************************************* }

constructor TImageItem.Create;
begin
  inherited Create;
  FAnimationProgress := 0;
  FAnimating := False;
  FVisible := False;
  FAlpha := START_ALPHA;
  FTargetAlpha := DEFAULT_ALPHA;
  FIsSelected := False;
  FZoomProgress := 0;
  FInfoText := '';
  FHotZoom := 1;
  FHotZoomTarget := 1;
  FIsInfoShowing := False;
  FInfoProgress := 0.0;
  FHoverX := 0;
  FHoverY := 0;
  FHoverVX := (Random - 0.5) * 0.3;
  FHoverVY := (Random - 0.5) * 0.3;
  FHasCustomPos := False;
  FEntryCompleted := False;
end;

destructor TImageItem.destroy;
begin
  FSkImage := nil;
  FGridSnapshot := nil;
  inherited;
end;
{ *******************************************************************************
  TImageLoadThread IMPLEMENTATION
  ******************************************************************************* }

constructor TImageLoadThread.Create(const AFileName, ACaption, APath, AHint, AInfoText: string; AOwner: TComponent; AIndex: Integer; ASmallPicIndex: Integer = -1);
begin
  inherited Create(False); // Starts automatically in AfterConstruction; owner frees the thread
  FreeOnTerminate := False;
  { Store parameters }
  FFileName := AFileName;
  FCaption := ACaption;
  FPath := APath;
  FOwner := AOwner;
  FHint := AHint;
  FIndex := AIndex;
  FInfoText := AInfoText;
  FSmallPicIndex := ASmallPicIndex;

  { Set priority }
  {$IFDEF MSWINDOWS}
  if AOwner is TSkFlowmotion then
    Priority := (AOwner as TSkFlowmotion).FThreadPriority
  else
    Priority := tpNormal;
  {$ENDIF}
end;


procedure TImageLoadThread.Execute;
begin
  FSuccess := False;
  try
    if TFile.Exists(FFileName) then
    begin
      FSkImage := TSkImage.MakeFromEncodedFile(FFileName);
      if Assigned(FSkImage) then
        FSuccess := True
      else
        FSuccess := False;
    end;
  except
    FSuccess := False;
  end;

  if (not Terminated) and FSuccess then
    Synchronize(SyncAddImage);

  if not Terminated then
  begin
    try
      if FOwner is TSkFlowmotion then
      begin
        { Resize internal cache to max size to save memory }
        FSkImage := (FOwner as TSkFlowmotion).ResizeImageIfNeeded(FSkImage);

        { Notify owner of load completion }
        (FOwner as TSkFlowmotion).DoImageLoad(FFileName, FSuccess);

        if not FSuccess then
        begin
          if Assigned((FOwner as TSkFlowmotion).FOnImageLoadFailed) then
            (FOwner as TSkFlowmotion).FOnImageLoadFailed(Self, FFileName, 'Failed to decode image or file not found.');
        end;
      end;
    except
    end;
  end;

  { --- Notify owner to remove us from list and Free us --- }
  if (not Terminated) and (FOwner is TSkFlowmotion) then
    (FOwner as TSkFlowmotion).ThreadFinished(Self);
end;

procedure TImageLoadThread.SyncAddImage;
var
  NewItem: TImageItem;
  AbsIndex, PageStart, PageEnd: Integer;
  SmallIdxFromMaster: Integer;
begin
  try
    if Assigned(FOwner) and (FOwner is TSkFlowmotion) then
    begin
      with TSkFlowmotion(FOwner) do
      begin
        AbsIndex := FIndex;

        { Check if page is changing or clearing }
        if FPageChangeInProgress or FisClearing then
          Exit;

        { ==========================================================
             BOUNDARY CHECK FOR SmallPicIndex
             ========================================================== }
        if AbsIndex < FAllSmallPicIndices.Count then
          SmallIdxFromMaster := Integer(FAllSmallPicIndices[AbsIndex])
        else
          SmallIdxFromMaster := -1; // Fallback

        { Check if image belongs to current page }
        PageStart := GetPageStartIndex;
        PageEnd := GetPageEndIndex;

        if (AbsIndex >= PageStart) and (AbsIndex <= PageEnd) then
        begin
          NewItem := TImageItem.Create;
          NewItem.SkImage := FSkImage;
          NewItem.SkImage := ResizeImageIfNeeded(NewItem.SkImage);
          NewItem.Caption := FCaption;
          NewItem.Path := FPath;
          NewItem.Hint := FHint;
         // NewItem.FHotZoom := 0;
          NewItem.InfoText := FInfoText;
          NewItem.ImageIndex := AbsIndex;
          NewItem.FileName := FFileName;
          NewItem.Direction := GetEntryDirection;
          NewItem.SmallPicIndex := SmallIdxFromMaster;
          NewItem.DominantColor := uSkFlowEffects.GetDominantColor(FSkImage);
          NewItem.Visible := False;

          FImages.Add(NewItem);

          { Start animation if visible }
          if Visible then
          begin
            CalculateLayout;
            AnimateImage(NewItem, NewItem.Direction, false, Rect(0, 0, 0, 0));
            NewItem.Visible := True;
          end;
        end;
      end;
    end;
  finally
    if FOwner is TSkFlowmotion then
      TSkFlowmotion(FOwner).ThreadSafeInvalidate;
  end;
end;


// -----------------------------------------------------------------------------
// TSkFlowmotion: Main Control Implementation
// -----------------------------------------------------------------------------
// -----------------------------------------------------------------------------
// LIFECYCLE: CONSTRUCTOR & DESTRUCTOR
// -----------------------------------------------------------------------------

constructor TSkFlowmotion.Create(AOwner: TComponent);
var
  LParent: TFMXObject;
begin
  inherited Create(AOwner);

  //Put form quality to high performance
  if not (csDesigning in ComponentState) then
  begin
    // 1. Try Owner first (Most of the time, Owner is the Form)
    if (AOwner <> nil) and (AOwner is TCommonCustomForm) then
    begin
      TCustomForm(AOwner).Quality := TCanvasQuality.HighPerformance;
    end
    else
    begin
      // 2. If Owner isn't the form, walk up the visual Parent chain
      LParent := Self.Parent;
      while Assigned(LParent) and not (LParent is TCommonCustomForm) do
        LParent := LParent.Parent;

      if Assigned(LParent) and (LParent is TCommonCustomForm) then
        TCustomForm(LParent).Quality := TCanvasQuality.HighPerformance;
    end;
  end;

  { --- Initialize Fonts and Colors --- }
  FCaptionFont := TFont.Create;
  FCaptionFont.Family := 'Segoe UI';
  FCaptionFont.Size := 10;
  FCaptionFont.Style := [TFontStyle.fsBold];
  FCaptionColor := TAlphaColors.White;
  FCaptionBackground := TAlphaColors.Black;
  FSelectedCaptionColor := TAlphaColors.Black;
  FSelectedCaptionBackground := TAlphaColors.Aqua;
  FCaptionAlpha := 140;
  FShowCaptions := true;
  FAutoScrollPageForNewAdded := False;
  FShowSmallPicOnlyOnHover := True;
  FCaptionOnHoverOnly := True;
  FCaptionOffsetY := 8;
  // === INITIALIZE INFO FONT ===
  FInfoFont := TFont.Create;
  FInfoFont.Family := 'Segoe UI';
  FInfoFont.Size := 22; // MUCH LARGER DEFAULT
  FInfoFont.Style := [TFontStyle.fsBold]; // BOLD BY DEFAULT
  FInfoTextColor := TAlphaColors.Aqua; // DEFAULT COLOR
  FInfoPanelWidthPercent := 0.3; // COVERS 30% OF IMAGE
  { --- Defaults - AliveHighlighter --- }
  FAliveHighlighterStyle := asSnake;    //asSnake, asEnergyBeam, asFirefly
  FAliveHighlighterColor := TAlphaColors.Aqua;
  FAliveHighlighterShadowColor := TAlphaColors.Black;
  FAliveHighlighterShadowBlur := 4.0;
  FAliveHighlighterShadowOffset := TPointF.Create(6.0, 6.0);
  FAliveHighlighterGlowAmount := 5.0;
  FAliveHighlighterAllowMoodSwings := True;
  FAliveHighlighterRageColor := TAlphaColors.Red;
  { --- Initialize Lists --- }
  FImages := TList.Create;
  FLoadingThreads := TList.Create;
  FAllFiles := TStringList.Create;
  FAllCaptions := TStringList.Create;
  FAllPaths := TStringList.Create;
  FAllHints := TStringList.Create;
  FAllInfoTexts := TStringList.Create;
  FAllSmallPicIndices := TList.Create; // Init Master List
  SetLength(FLoadedPositions, 0);
  FMasterItem := TFlowMasterItem.Create(Self); // Init Master Item
  { --- Defaults - State --- }
  FNextLoaderCoreIndex := 0;
  FPerfCheckTick := 0;
  FisClearing := False;
  FBreathingPhase := 0.0;
  FBreathRotationEnabled := False;
  FAnimationThread := nil;
  FImageEntryStyle := iesRandom;
  FInfoPanelStyle := iasTransparent;   //iasBlurEdge, iasStatic, iasTransparent
  FEntryPoint := TPoint.Create(-1000, -1000);
  FIsRotating := False;
  FShowInfoOnMiddleClick := True;
  FOnFullscreenEnterFired := False;
  FBackgroundFadestage := 255;
  FExternalImage_A := nil;
  FExternalImage_B := nil;
  FUsingImageA := True;
  { --- Defaults - Layout --- }
  FFlowLayout := flSorted;
  FKeepSpaceforZoomed := false;
  FAnimationSpeed := DEFAULT_ANIMATION_SPEED;
  FSpacing := 0;
  FFreeFloat := False;
  FKeepAspectRatio := True;
  { --- Defaults - Visuals --- }
  FHotZoomMaxFactor := 1.3;
  FFullscreenAngle := fsa0;  //fsa0, fsa90, fsa180, fsa270);
  FBackgroundColor := TAlphaColors.Black;
  FHotTrackColor := TAlphaColors.Teal;
  FHotTrackZoom := true;
  FMaxColumns := 0;
  FMaxRows := 0;
  FAlwaysShowInfo := False;
  FInfoIndicatorColor := TAlphaColors.Darkorange;
  FInfoIndicatorHotColor := TAlphaColors.Aqua;
  FShowInfoIndicator := True;
  FShowInfoIndicatoralways := True;
  FMitchellQuality := False;
  FInfoIndicatorOnlyOnHover := True;
  FEnableParticlesOnMouseClick := True;
  FGlowColor := TAlphaColors.Aqua;
  FItemBorderColor := TAlphaColor($FF373737);
  FGlowWidth := DEFAULT_GLOW_WIDTH;
  FHotTrackWidth := DEFAULT_HOTTRACK_WIDTH;
  FParticles := TList<TParticle>.Create;
  FCornerRadius := 0.0;
  FRotationAllowed := True;
  FAnimatedBackground := False;
  FGridOffsetY := 0;
  FParticleColor := TAlphaColors.Aqua;
  FRotateHandlePosition := spTopRight;
  FStartingAngle := -1;  //-1 is some random
  FSurfaceEffect := sueShadow;   //sueNone, sueShadow, sueGlow, sueAmbient
  FPictureBorderType := btFull; //btFull, btTech
  FRoundEdges := 10;
  FAlphaStatic := 220;
  FAlphaHotPhase := 255;
  FAlphaHotSelected := 210;
  FSmallpicMargin := 8;
  FTechBracketWidth := 25;
  FRotateHandleSize := 18;
  FRotateDotColor := TAlphaColors.Teal;
  RotateDotDownColor := TAlphaColors.Orange;
  FRotateDotHotColor := TAlphaColors.Aqua;
  FHoverAlive := True;
  FHoverAliveRange := 8;
  FHoverAliveSpeed := 20.0;
  FHoverAliveOnFullscreen := True;
  FBackgroundEffect := beRealMatrix; //beHolographic, beRealMatrix, beFade
  FMatrixFont := TFont.Create;
  FMatrixFont.Family := 'Consolas';
  FMatrixFont.Size := 22;
  FMatrixColor := TAlphaColors.Teal;
  FMatrixHeadColor := TAlphaColors.Black;
  FMatrixSpeed := 10.0;
  FMatrixFontSize := 14.0;
  SetLength(FMatrixCols, 0);
  GMinFrameTime := 1000 div 40;
  FNeuralLinks := TList<uSkFlowEffects.TNeuralLink>.Create;
  FNeuralFont := TFont.Create;
  FNeuralFont.Family := 'Segoe UI';
  FNeuralLinksMaxWidth := 2.0;
  { --- Defaults - Selection --- }
  FSelectedImage := nil;
  FWasSelectedItem := nil;
  FZoomAnimationType := zatSlide;
  FSelectedMovable := False;
  FDraggingSelected := False;
  FSorted := True;
  FAnimationEasing := True;
  FLoadingCount := 0;
  FDeleteClicked := False;
  FIsGestureZoomed := False;
  FGestureZoomFactor := 3.0;
  { --- Defaults - Paging --- }
  FPageSize := 80;
  FCurrentPage := 0;
  FCurrentSelectedIndex := -1;
  FMaxZoomSize := DEFAULT_MAX_ZOOM_SIZE;
  { --- Defaults - System --- }
  FActive := True;

  {$IFDEF MSWINDOWS}
  FThreadPriority := tpNormal;
  {$ENDIF}

  TabStop := True;
  Width := 400;
  Height := 300;
  FBreathingEnabled := True;
  FZoomSelectedtoCenter := True;
  Self.HitTest := True;
  FMaxInternalPicSize := 720;
  FTargetFPS := 60;
end;

destructor TSkFlowmotion.destroy;
var
  i: Integer;
  StartTime: Cardinal;
begin
  try
    { --- Cleanup Animation Thread --- }
    if FAnimationThread <> nil then
    begin
      FAnimationThread.Stop;
      FAnimationThread.WaitFor;
      FreeAndNil(FAnimationThread);
    end;
    { --- Terminate Load Threads --- }
    for i := 0 to FLoadingThreads.Count - 1 do
    begin
      try
        TImageLoadThread(FLoadingThreads[i]).Terminate;
      except
      end;
    end;
   { --- Wait briefly for them to finish naturally --- }
    StartTime := GetTickCount;
    while (FLoadingThreads.Count > 0) and ((GetTickCount - StartTime) < 1000) do
    begin
      CheckSynchronize(10);
      Sleep(5);
    end;
    { --- Force kill any remaining threads --- }
    // Since FreeOnTerminate is False, we MUST free them here to avoid leak
    for i := 0 to FLoadingThreads.Count - 1 do
    begin
      try
        TImageLoadThread(FLoadingThreads[i]).Free;
      except
      end;
    end;

    FLoadingThreads.Clear; // Now pointers are safe to clear
    FLoadingThreads.Free;
    { --- Free Image Items --- }
    for i := 0 to FImages.Count - 1 do
      TImageItem(FImages[i]).Free;
    FImages.Free;
    { --- Free Master Lists --- }
    FAllFiles.Free;
    FAllCaptions.Free;
    FAllPaths.Free;
    FAllHints.Free;
    FAllInfoTexts.Free;
    FAllSmallPicIndices.Free;
    { --- Free Other Objects --- }
    if Assigned(FAliveHighlighter) then
      FreeAndNil(FAliveHighlighter);
    if Assigned(FNeuralLinks) then
      FreeAndNil(FNeuralLinks);
    if Assigned(FNeuralFont) then
      FNeuralFont.Free;
    if Assigned(FCaptionFont) then
      FCaptionFont.Free;
    if Assigned(FInfoFont) then
      FInfoFont.Free;
    if Assigned(FMasterItem) then
      FMasterItem.Free;
    if Assigned(FParticles) then
      FParticles.Free;
    if Assigned(FSmallPicParticles) then
      FreeAndNil(FSmallPicParticles);
    if Assigned(FLoadedPositions) then
      SetLength(FLoadedPositions, 0);
  except
    { Ensure we don't leak even if destructor crashes }
  end;
  inherited Destroy;
end;
// -----------------------------------------------------------------------------
// INTERNAL METHODS: THREADING & SYNCHRONIZATION
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.ThreadSafeInvalidate;
begin
  TThread.Queue(nil,
    procedure
    begin
      Self.Repaint;
    end);
end;

procedure TSkFlowmotion.ThreadSafeRepaint;
begin
  ThreadSafeInvalidate;
end;

procedure TSkFlowmotion.ThreadSafeFireAllAnimationsFinished;
begin
  if Assigned(FOnAllAnimationsFinished) then
    TThread.Synchronize(nil,
      procedure
      begin
        FOnAllAnimationsFinished(Self);
      end);
end;

procedure TSkFlowmotion.StartAnimationThread;
begin
  if FAnimationThread = nil then
    FAnimationThread := TAnimationThread.Create(Self);
  if FAnimationThread.Suspended then
    FAnimationThread.Start;
end;

procedure TSkFlowmotion.StopAnimationThread;
begin
  if FAnimationThread <> nil then
  begin
    FAnimationThread.Stop;
    FAnimationThread.WaitFor;
    FreeAndNil(FAnimationThread);
  end;
end;

procedure TSkFlowmotion.ThreadFinished(Thread: TImageLoadThread);
begin
  FLoadingThreads.Remove(Thread);
  Dec(FLoadingCount);
end;
// -----------------------------------------------------------------------------
// INTERNAL METHODS: PROPERTY SETTERS
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.SetWaveActive(const Value: Boolean);
begin
  if FWaveActive <> Value then
  begin
    FWaveActive := Value;
    // If we stop the wave, we don't need to immediately reset targets,
    // the physics loop will naturally decay them back to 1.0
    if FWaveActive then
      StartAnimationThread; // Ensure thread is running
  end;
end;

procedure TSkFlowmotion.TriggerHotZoomWave(const CenterX, CenterY: Single; Speed: Single; Width: Single);
begin
  FWaveCenter := TPointF.Create(CenterX, CenterY);
  FWaveRadius := 0; // Start from center
  FWaveSpeed := Speed; // Pixels per second
  FWaveWidth := Width; // The "band" of zoom
  FWaveActive := True;

  StartAnimationThread;
end;

procedure TSkFlowmotion.TriggerHotZoomItem(const ItemIndex: Integer);
var
  TargetItem: TImageItem;
begin
  if (ItemIndex < 0) or (ItemIndex >= FImages.Count) then
    Exit;
  TargetItem := TImageItem(FImages[ItemIndex]);
  if not Assigned(TargetItem) or not TargetItem.Visible then
    Exit;

  FWaveCenter := TPointF.Create((TargetItem.CurrentRect.Left + TargetItem.CurrentRect.Right) / 2, (TargetItem.CurrentRect.Top + TargetItem.CurrentRect.Bottom) / 2);

  // Radius = -1 means "Single Item, Do Not Expand"
  FWaveRadius := -1.0;
  FWaveActive := True;

  StartAnimationThread;
end;

procedure TSkFlowmotion.SetAliveHighlighterStyle(const Value: TAliveStyle);
begin
  if FAliveHighlighterStyle <> Value then
  begin
    FAliveHighlighterStyle := Value;
    // Optional: Update live instance if active
    if Assigned(FAliveHighlighter) then
      FAliveHighlighter.Style := Value;
  end;
end;

procedure TSkFlowmotion.SetAliveHighlighterColor(const Value: TAlphaColor);
begin
  if FAliveHighlighterColor <> Value then
  begin
    FAliveHighlighterColor := Value;
    if Assigned(FAliveHighlighter) then
    begin
      FAliveHighlighter.Color := Value;
    end;
  end;
end;

procedure TSkFlowmotion.SetAliveHighlighterAllowMoodSwings(const Value: Boolean);
begin
  if FAliveHighlighterAllowMoodSwings <> Value then
  begin
    FAliveHighlighterAllowMoodSwings := Value;
    if Assigned(FAliveHighlighter) then
      FAliveHighlighter.AllowMoodSwings := Value;
  end;
end;

procedure TSkFlowmotion.SetAliveHighlighterRageColor(const Value: TAlphaColor);
begin
  if FAliveHighlighterRageColor <> Value then
  begin
    FAliveHighlighterRageColor := Value;
    if Assigned(FAliveHighlighter) then
      FAliveHighlighter.RageColor := Value;
  end;
end;

procedure TSkFlowmotion.SetAliveHighlighterShadowColor(const Value: TAlphaColor);
begin
  if FAliveHighlighterShadowColor <> Value then
  begin
    FAliveHighlighterShadowColor := Value;
    if Assigned(FAliveHighlighter) then
      FAliveHighlighter.ShadowColor := Value;
  end;
end;

procedure TSkFlowmotion.SetAliveHighlighterShadowBlur(const Value: Single);
begin
  if FAliveHighlighterShadowBlur <> Value then
  begin
    FAliveHighlighterShadowBlur := Value;
    if Assigned(FAliveHighlighter) then
      FAliveHighlighter.ShadowBlur := Value;
  end;
end;

procedure TSkFlowmotion.SetAliveHighlighterShadowOffset(const Value: TPointF);
begin
  if (FAliveHighlighterShadowOffset.X <> Value.X) or (FAliveHighlighterShadowOffset.Y <> Value.Y) then
  begin
    FAliveHighlighterShadowOffset := Value;
    if Assigned(FAliveHighlighter) then
      FAliveHighlighter.ShadowOffset := Value;
  end;
end;

procedure TSkFlowmotion.SetAliveHighlighterGlowAmount(const Value: Single);
begin
  if FAliveHighlighterGlowAmount <> Value then
  begin
    FAliveHighlighterGlowAmount := Value;
    if Assigned(FAliveHighlighter) then
      FAliveHighlighter.GlowAmount := Value;
  end;
end;

procedure TSkFlowmotion.SetExternalStreamImage(const Value: ISkImage);
begin
  // ENTER CRITICAL SECTION
  // We only lock for the micro-second it takes to swap pointers and flip a flag.
  // We DO NOT resize here to prevent CPU blocking at 30fps.
  TMonitor.Enter(Self);
  try
    // Double Buffer Logic: Write to the inactive buffer
    if FUsingImageA then
    begin
      // Currently Reading A -> Write to B
      FExternalImage_B := Value;
      // Flip flag so Draw() will read B next frame
      FUsingImageA := False;
    end
    else
    begin
      // Currently Reading B -> Write to A
      FExternalImage_A := Value;
      // Flip flag so Draw() will read A next frame
      FUsingImageA := True;
    end;
  finally
    TMonitor.Exit(Self);
  end;

  // We do NOT call Repaint/Invalidate here.
  // The animation loop (PerformAnimationUpdate) runs continuously and will
  // automatically pick up the new buffer at the next VSync/Frame tick.
end;

procedure TSkFlowmotion.SetMitchellQuality(const Value: Boolean);
begin
  if FMitchellQuality <> Value then
  begin
    FMitchellQuality := Value;
  end;
end;

procedure TSkFlowmotion.SetInfoIndicatorOnlyOnHover(const Value: Boolean);
begin
  if FInfoIndicatorOnlyOnHover <> Value then
  begin
    FInfoIndicatorOnlyOnHover := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetTargetFPS(const Value: Integer);
begin
  if (Value > 0) and (FTargetFPS <> Value) then
  begin
    FTargetFPS := Value;
    // Update the global variable that the animation thread reads
    GMinFrameTime := 1000 div FTargetFPS;
  end;
end;

procedure TSkFlowmotion.SetItemBorderColor(const Value: TAlphaColor);
begin
  if FItemBorderColor <> Value then
  begin
    FItemBorderColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetDeleteClicked(const Value: Boolean);
begin
  if FDeleteClicked <> Value then
  begin
    FDeleteClicked := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetAlwaysShowInfo(const Value: Boolean);
begin
  if FAlwaysShowInfo <> Value then
  begin
    FAlwaysShowInfo := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetShowInfoOnMiddleClick(const Value: Boolean);
begin
  if FShowInfoOnMiddleClick <> Value then
    FShowInfoOnMiddleClick := Value;
end;

procedure TSkFlowmotion.SetInfoIndicatorHotColor(const Value: TAlphaColor);
begin
  if FInfoIndicatorHotColor <> Value then
  begin
    FInfoIndicatorHotColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetBackgroundEffect(const Value: uSkFlowEffects.TBackgroundEffect);
begin
  if FBackgroundEffect <> Value then
  begin
    FBackgroundEffect := Value;

    // Init Matrix if needed
    if FBackgroundEffect = uSkFlowEffects.beRealMatrix then
      InitMatrix;

    // Init Neural Links if needed
    if FBackgroundEffect = uSkFlowEffects.beNeuralLinks then
    begin
      if FNeuralLinks = nil then
        FNeuralLinks := TList<uSkFlowEffects.TNeuralLink>.Create;
      GenerateNeuralLinks;
    end;

    Repaint;
  end;
end;

procedure TSkFlowmotion.SetMatrixColor(const Value: TAlphaColor);
begin
  if FMatrixColor <> Value then
  begin
    FMatrixColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetMatrixHeadColor(const Value: TAlphaColor);
begin
  if FMatrixHeadColor <> Value then
  begin
    FMatrixHeadColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetMatrixSpeed(const Value: Single);
begin
  if FMatrixSpeed <> Value then
  begin
    FMatrixSpeed := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetMatrixFontSize(const Value: Single);
begin
  if FMatrixFontSize <> Value then
  begin
    FMatrixFontSize := Value;
    if FBackgroundEffect = beRealMatrix then
      InitMatrix;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetInfoIndicatorColor(const Value: TAlphaColor);
begin
  if FInfoIndicatorColor <> Value then
  begin
    FInfoIndicatorColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetHoverAlive(const Value: Boolean);
begin
  if FHoverAlive <> Value then
  begin
    FHoverAlive := Value;
    // Reset positions if turned off so they snap back cleanly?
    if not Value then
    begin
      var i: Integer;
      for i := 0 to FImages.Count - 1 do
      begin
        TImageItem(FImages[i]).FHoverX := 0;
        TImageItem(FImages[i]).FHoverY := 0;
      end;
    end;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetHoverAliveRange(const Value: Integer);
begin
  if FHoverAliveRange <> Value then
  begin
    FHoverAliveRange := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetEnableParticlesOnMouseClick(const Value: Boolean);
begin
  if FEnableParticlesOnMouseClick <> Value then
  begin
    FEnableParticlesOnMouseClick := Value;
    // No need to repaint, this is a state flag
  end;
end;

procedure TSkFlowmotion.SetInfoPanelDirection(const Value: TInfoPanelDirection);
begin
  if FInfoPanelDirection <> Value then
  begin
    FInfoPanelDirection := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetHotZoomMaxFactor(const Value: Single);
begin
  if FHotZoomMaxFactor <> Value then
  begin
    FHotZoomMaxFactor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetInfoPanelStyle(const Value: TInfoAnimationStyle);
begin
  if FInfoPanelStyle <> Value then
  begin
    FInfoPanelStyle := Value;
    Repaint; // Update screen immediately to show change
  end;
end;

procedure TSkFlowmotion.SetRotateHandleSize(const Value: Integer);
begin
  if FRotateHandleSize <> Value then
  begin
    FRotateHandleSize := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetInfoFont(Value: TFont);
begin
  FInfoFont.Assign(Value);
  Repaint;
end;

procedure TSkFlowmotion.SetInfoTextColor(Value: TAlphaColor);
begin
  if FInfoTextColor <> Value then
  begin
    FInfoTextColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetInfoPanelWidthPercent(Value: Single);
begin
  if (Value < 0) or (Value > 1.0) then
    Exit; // 0 to 1.0
  if FInfoPanelWidthPercent <> Value then
  begin
    FInfoPanelWidthPercent := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetBreathRotationEnabled(const Value: Boolean);
begin
  if FBreathRotationEnabled <> Value then
  begin
    FBreathRotationEnabled := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetTechBracketWidth(const Value: Integer);
begin
  if FTechBracketWidth <> Value then
  begin
    FTechBracketWidth := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetOnSmallPicClick(const Value: TSmallPicClickEvent);
begin
  FOnSmallPicClick := Value;
end;

procedure TSkFlowmotion.SetPictureBorderType(const Value: TPictureBorderType);
begin
  if FPictureBorderType <> Value then
  begin
    FPictureBorderType := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetRoundEdges(const Value: Integer);
begin
  if FRoundEdges <> Value then
  begin
    FRoundEdges := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetSurfaceEffect(const Value: TSurfaceEffect);
begin
  if FSurfaceEffect <> Value then
  begin
    FSurfaceEffect := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetParticleColor(const Value: TAlphaColor);
begin
  if FParticleColor <> Value then
  begin
    FParticleColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetStartingAngle(const Value: Single);
begin
  if FStartingAngle <> Value then
  begin
    FStartingAngle := Value;
  end;
end;

procedure TSkFlowmotion.SetActive(Value: Boolean);
begin
  FActive := Value;
end;

procedure TSkFlowmotion.SetSelectedMovable(Value: Boolean);
begin
  FSelectedMovable := Value;
end;

procedure TSkFlowmotion.SetSorted(Value: Boolean);
begin
  if FSorted <> Value then
  begin
    FSorted := Value;
    CalculateLayout;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetKeepSpaceforZoomed(Value: Boolean);
begin
  if FKeepSpaceforZoomed <> Value then
  begin
    FKeepSpaceforZoomed := Value;
    CalculateLayout;
    Repaint;
  end;
end;

  {$IFDEF MSWINDOWS}

procedure TSkFlowmotion.SetThreadPriority(Value: TThreadPriority);
begin
  FThreadPriority := Value;
  if Assigned(FAnimationThread) then
    FAnimationThread.Priority := Value;
end;

  {$ENDIF}

procedure TSkFlowmotion.SetMaxZoomSize(Value: Integer);
begin
  if FMaxZoomSize <> Value then
  begin
    FMaxZoomSize := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetHotTrackColor(Value: TAlphaColor);
begin
  if FHotTrackColor <> Value then
  begin
    FHotTrackColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetGlowColor(Value: TAlphaColor);
begin
  if FGlowColor <> Value then
  begin
    FGlowColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetGlowWidth(Value: Integer);
begin
  if FGlowWidth <> Value then
  begin
    FGlowWidth := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetHotTrackWidth(Value: Integer);
begin
  if FHotTrackWidth <> Value then
  begin
    FHotTrackWidth := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetAnimationSpeed(const Value: Integer);
begin
  if (Value > 0) and (Value <= 100) then
    FAnimationSpeed := Value;
end;

procedure TSkFlowmotion.SetSpacing(const Value: Integer);
begin
  if FSpacing <> Value then
  begin
    FSpacing := Value;
    CalculateLayout;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetKeepAspectRatio(const Value: Boolean);
begin
  if FKeepAspectRatio <> Value then
  begin
    FKeepAspectRatio := Value;
    CalculateLayout;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetHotTrackZoom(const Value: Boolean);
var
  i: Integer;
begin
  if FHotTrackZoom <> Value then
  begin
    FHotTrackZoom := Value;
    if not FHotTrackZoom then
    begin
      if FHotItem <> nil then
      begin
        if FHotItem <> FSelectedImage then
          FHotItem.FHotZoomTarget := 1.0;
        FHotItem := nil;
      end;
      for i := 0 to FImages.Count - 1 do
        if (TImageItem(FImages[i]).FHotZoom > 1.0) and (TImageItem(FImages[i]) <> FSelectedImage) then
          TImageItem(FImages[i]).FHotZoomTarget := 1.0;
    end;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetZoomSelectedtoCenter(Value: Boolean);
begin
  if FZoomSelectedtoCenter = Value then
    Exit;
  FZoomSelectedtoCenter := Value;
  CalculateLayout;
  Repaint;
end;

procedure TSkFlowmotion.SetBreathingEnabled(Value: Boolean);
begin
  if FBreathingEnabled = Value then
    Exit;
  FBreathingEnabled := Value;
  if not FBreathingEnabled and (FSelectedImage <> nil) and (FSelectedImage = FHotItem) then
  begin
    FSelectedImage.FHotZoomTarget := 1.0;
    FBreathingPhase := 0.0;
  end;
  Repaint;
end;

procedure TSkFlowmotion.SetBackgroundColor(const Value: TAlphaColor);
begin
  if FBackgroundColor <> Value then
  begin
    FBackgroundColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetMaxColumns(const Value: Integer);
begin
  if FMaxColumns <> Value then
  begin
    FMaxColumns := Value;
    CalculateLayout;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetMaxRows(const Value: Integer);
begin
  if FMaxRows <> Value then
  begin
    FMaxRows := Value;
    CalculateLayout;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetCaptionFont(Value: TFont);
begin
  FCaptionFont.Assign(Value);
  Repaint;
end;

procedure TSkFlowmotion.SetCaptionColor(Value: TAlphaColor);
begin
  if FCaptionColor <> Value then
  begin
    FCaptionColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetCaptionBackground(Value: TAlphaColor);
begin
  if FCaptionBackground <> Value then
  begin
    FCaptionBackground := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetCaptionAlpha(Value: Byte);
begin
  if FCaptionAlpha <> Value then
  begin
    FCaptionAlpha := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetCaptionOffsetY(Value: Integer);
begin
  if FCaptionOffsetY <> Value then
  begin
    FCaptionOffsetY := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetShowCaptions(Value: Boolean);
begin
  if FShowCaptions <> Value then
  begin
    FShowCaptions := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetShowSmallPicOnlyOnHover(const Value: Boolean);
begin
  if FShowSmallPicOnlyOnHover <> Value then
  begin
    FShowSmallPicOnlyOnHover := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetCaptionOnHoverOnly(Value: Boolean);
begin
  if FCaptionOnHoverOnly <> Value then
  begin
    FCaptionOnHoverOnly := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetRotateDotColor(Value: TAlphaColor);
begin
  if FRotateDotColor <> Value then
  begin
    FRotateDotColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetRotateDotDownColor(Value: TAlphaColor);
begin
  if FRotateDotDownColor <> Value then
  begin
    FRotateDotDownColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetRotateDotHotColor(Value: TAlphaColor);
begin
  if FRotateDotHotColor <> Value then
  begin
    FRotateDotHotColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetSelectedCaptionColor(Value: TAlphaColor);
begin
  if FSelectedCaptionColor <> Value then
  begin
    FSelectedCaptionColor := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetSelectedCaptionBackground(Value: TAlphaColor);
begin
  if FSelectedCaptionBackground <> Value then
  begin
    FSelectedCaptionBackground := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetKeepAreaFreeRect(const Value: TRect);
begin
  if not EqualRect(FKeepAreaFreeRect, Value) then
  begin
    FKeepAreaFreeRect := Value;
    if Visible then
    begin
      CalculateLayout;
      Repaint;
    end;
  end;
end;

procedure TSkFlowmotion.SetAutoScrollPageForNewAdded(Value: Boolean);
begin
  FAutoScrollPageForNewAdded := Value;
end;

procedure TSkFlowmotion.SetSmallPicVisible(const Value: Boolean);
begin
  if FSmallPicVisible <> Value then
  begin
    FSmallPicVisible := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetPageSize(Value: Integer);
begin
  if (Value > 0) and (Value <> FPageSize) then
  begin
    FPageSize := Value;
    ShowPage(0);
  end;
end;

procedure TSkFlowmotion.ExitAliveHighlighter;
begin
  if Assigned(FAliveHighlighter) then
    FAliveHighlighter.ExitToVoid;
end;

procedure TSkFlowmotion.SendAliveHighlighterToImage(Index: Integer);
var
  TargetItem: TImageItem;
begin
  // Safety check
  if (Index < 0) or (Index >= FImages.Count) then
    Exit;

  // 1. Lazy Creation
  if FAliveHighlighter = nil then
    FAliveHighlighter := TAliveHighlighter.Create;

  // 2. APPLY CONFIGURATION FROM MAIN COMPONENT
  // This ensures the highlighter uses the colors/styles set in the Main Unit
  FAliveHighlighter.Style := FAliveHighlighterStyle;
  FAliveHighlighter.Color := FAliveHighlighterColor;
  FAliveHighlighter.ShadowColor := FAliveHighlighterShadowColor;
  FAliveHighlighter.ShadowBlur := FAliveHighlighterShadowBlur;
  FAliveHighlighter.ShadowOffset := FAliveHighlighterShadowOffset;
  FAliveHighlighter.GlowAmount := FAliveHighlighterGlowAmount;
  FAliveHighlighter.AllowMoodSwings := FAliveHighlighterAllowMoodSwings;
  FAliveHighlighter.RageColor := FAliveHighlighterRageColor;

  // 3. Get the item
  TargetItem := TImageItem(FImages[Index]);

  // 4. Send the RECT (The Box)
  if Assigned(TargetItem) then
    FAliveHighlighter.SendToRect(TargetItem.CurrentRect);
end;

procedure TSkFlowmotion.UpdateHighlighter(DeltaTime: Single);
var
  I: Integer;
  Obstacles: TArray<TObstacle>;
  ImgItem: TImageItem;
  LocalMousePos: TPointF;
begin
  if (FAliveHighlighter = nil) or (not FAliveHighlighter.Active) then
    Exit;

  // 1. Update Bounds (Screen Size)
  FAliveHighlighter.SetBounds(Self.Width, Self.Height);

  // 2. Get Mouse Position (FMX Way)
  // We take the global screen mouse position and adjust it to our control's coordinates
  // Screen.MousePos is global in FMX
  LocalMousePos := AbsoluteToLocal(Screen.MousePos);

  // 3. Pass Mouse Position to Snake
  FAliveHighlighter.UpdateMousePos(LocalMousePos.X, LocalMousePos.Y);

  // 4. Build Obstacles
  SetLength(Obstacles, FImages.Count);
  for I := 0 to FImages.Count - 1 do
  begin
    ImgItem := TImageItem(FImages[I]);
    Obstacles[I].Rect := ImgItem.CurrentRect;
  end;

  // 5. Update Snake
  FAliveHighlighter.Update(DeltaTime, Obstacles);
end;

procedure TSkFlowmotion.ShowInfoPanel(ImageItem: TImageItem);
begin
  if ImageItem = nil then
    Exit;

  // Toggle the state (ON or OFF)
  ImageItem.FIsInfoShowing := not ImageItem.FIsInfoShowing;

  // Wake up the engine
  StartAnimationThread;
end;
// -----------------------------------------------------------------------------
// PutAllToAngle
// Sets the rotation angle of ALL visible images to a specific value.
// Example: PutAllToAngle(45) makes them all diagonal.
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.PutAllToAngle(const Angle: Single);
var
  i: Integer;
  ImageItem: TImageItem;
begin
  if FImages.Count = 0 then
    Exit;

  for i := 0 to FImages.Count - 1 do
  begin
    ImageItem := TImageItem(FImages[i]);
    if Assigned(ImageItem) then
    begin
      // 1. Set the Target (The goal)
      ImageItem.FTargetRotation := Angle;

      // 2. Mark as animating so the thread runs and repaints
      ImageItem.Animating := True;
    end;
  end;

  // 3. Wake up the thread so we can see them spin
  StartAnimationThread;
end;
// -----------------------------------------------------------------------------
// RotateAllBy
// Adds 'AngleDelta' to the CURRENT rotation of all images.
// Useful for Physics/Sensor effects (e.g. Phone Tilting).
// If Image A is at 10 deg and we call RotateAllBy(5), it becomes 15 deg.
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.RotateAllBy(const AngleDelta: Single);
var
  i: Integer;
  ImageItem: TImageItem;
begin
  if FImages.Count = 0 then
    Exit;

  for i := 0 to FImages.Count - 1 do
  begin
    ImageItem := TImageItem(FImages[i]);
    if Assigned(ImageItem) then
    begin
      // 1. Update the Target (Current Target + Delta)
      // This keeps the relative rotation between images intact
      ImageItem.FTargetRotation := ImageItem.FTargetRotation + AngleDelta;

      // 2. Mark as animating so the smoothing engine runs
      ImageItem.Animating := True;
    end;
  end;

  // 3. Wake up the thread
  StartAnimationThread;
end;
// -----------------------------------------------------------------------------
// INTERNAL METHODS: UTILITIES
// -----------------------------------------------------------------------------

function TSkFlowmotion.GetImageItem(Index: Integer): TImageItem;
begin
  if (Index >= 0) and (Index < FImages.Count) then
    Result := TImageItem(FImages[Index])
  else
    Result := nil;
end;

function TSkFlowmotion.GetImageCount: Integer;
begin
  Result := FImages.Count;
end;


  //with rotation calculation but...making problems still, top bottom calc wrong left right works fine and then ...
  //we get more to do at rotate itself and on layout some lay above then too, so atm we not use but save
{
function TSkFlowmotion.GetVisualRect(ImageItem: TImageItem): TRectF;
var
  // Use a Local BaseRect (Copy) to avoid overwriting Animated state
  BaseRect: TRectF;
  CenterX, CenterY, BaseW, BaseH, NewW, NewH: Single;
  ZoomFactor: Double;
  ShiftX, ShiftY: Single;
  // Rotation & Bounding Box vars
  VisualAngle: Single;
  Rad, SinA, CosA: Single;
  HW, HH: Single;
  CornerX, CornerY: Single;
  MinX, MinY, MaxX, MaxY: Single;
  i: Integer;
 // Helper Lambda to update corners based on current Result
  procedure UpdateCorners;
  var
  i: Integer;
  begin
    // Re-Calculate HW/HH based on current Result size
    HW := (Result.Width) / 2;
    HH := (Result.Height) / 2;
    // Re-Calculate Center
    CenterX := (Result.Left + Result.Right) / 2;
    CenterY := (Result.Top + Result.Bottom) / 2;
    Rad := VisualAngle * (PI / 180);
    SinA := Sin(Rad);
    CosA := Cos(Rad);
    // Loop through 4 corners to find Min/Max
    MinX := 0; MinY := 0; MaxX := 0; MaxY := 0;
    for i := 0 to 3 do
    begin
      if (i = 0) or (i = 3) then // Left corners
        CornerX := -HW
      else // Right corners
        CornerX := HW;
      if (i = 0) or (i = 1) then // Top corners
        CornerY := -HH
      else // Bottom corners
        CornerY := HH;
      // Rotate vector
      CornerX := CenterX + (CornerX * CosA - CornerY * SinA);
      CornerY := CenterY + (CornerX * SinA + CornerY * CosA);
      // Update Min/Max
      if i = 0 then
      begin
        MinX := CornerX; MaxX := CornerX;
        MinY := CornerY; MaxY := CornerY;
      end
      else
      begin
        if CornerX < MinX then MinX := CornerX;
        if CornerX > MaxX then MaxX := CornerX;
        if CornerY < MinY then MinY := CornerY;
        if CornerY > MaxY then MaxY := CornerY;
      end;
    end;
  end;
begin
  if not ImageItem.Visible then
    Exit;
  // ==========================================
  // 1. IGNORE WALLS WHILE CLEARING
  // ==========================================
  if FIsClearing then
  begin
    Result := TRectF.Create(ImageItem.CurrentRect);
    Exit;
  end;
  // ==========================================
  // 2. COPY CURRENT STATE TO LOCAL
  // ==========================================
  if IsRectEmpty(ImageItem.CurrentRect) then
    BaseRect := ImageItem.TargetRect
  else
    BaseRect := ImageItem.CurrentRect;
  CenterX := (BaseRect.Left + BaseRect.Right) / 2;
  CenterY := (BaseRect.Top + BaseRect.Bottom) / 2;
  BaseW := BaseRect.Width;
  BaseH := BaseRect.Height;
  ZoomFactor := ImageItem.FHotZoom;
  // 3. CALCULATE VISUAL ANGLE (Sync with Draw)
  // We MUST use the same angle as Draw (ActualRotation + Wobble) to calculate corners correctly.
  VisualAngle := ImageItem.FActualRotation;
  if FBreathingEnabled and BreathRotationEnabled and (Abs(VisualAngle) > 0.1) then
    VisualAngle := VisualAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);
  // 4. CALCULATE UNBOUNDED ZOOMED RECT
  if Abs(ZoomFactor - 1.0) > 0.01 then
  begin
    NewW := BaseW * ZoomFactor;
    NewH := BaseH * ZoomFactor;
    Result := TRectF.Create(CenterX - NewW / 2, CenterY - NewH / 2, CenterX + NewW / 2, CenterY + NewH / 2);
  end
  else
    Result := BaseRect;
  // ==========================================================
  // 5. "HIT THE WALLS" LOGIC (Iterative Anchoring)
  // ==========================================================
  // We shift the image in steps to ensure all corners stay inside.
  // 1. Check Left/Right, Shift X.
  // 2. Recalculate Corners.
  // 3. Check Top/Bottom, Shift Y.
  // 4. Recalculate Corners.
  // --- CHECK LEFT WALL ---
  UpdateCorners;
  if MinX < 0 then
  begin
    ShiftX := -MinX; // Shift Right
    Result.Offset(ShiftX, 0);
  end;
  // --- CHECK TOP WALL ---
  UpdateCorners; // Re-calc because X shifted
  if MinY < 0 then
  begin
    ShiftY := -MinY; // Shift Down
    Result.Offset(0, ShiftY);
  end;
  // --- CHECK RIGHT WALL ---
  UpdateCorners; // Re-calc because Y shifted
  if MaxX > Width then
  begin
    ShiftX := Width - MaxX; // Shift Left
    // Safety: If image is wider than screen, we keep Left anchor (0).
    // We check current Left against 0. If Left < 0, we are wider than screen.
    // We don't force shift. We just let it clip (VCL behavior).
    if (Result.Left + ShiftX) >= 0 then
      Result.Offset(ShiftX, 0);
  end;
  // --- CHECK BOTTOM WALL ---
  UpdateCorners; // Re-calc because X shifted
  if MaxY > Height then
  begin
    ShiftY := Height - MaxY; // Shift Up
    // Safety: If image is taller than screen, we keep Top anchor (0).
    if (Result.Top + ShiftY) >= 0 then
      Result.Offset(0, ShiftY);
  end;
  // Result is the final Clamped Visual Rect
end;
 }

       //without rotataion calculated in:

// -----------------------------------------------------------------------------
// GetVisualRect
// Returns the Visual Rect of an image.
// IMPORTANT: Bypasses Wall Sliding if FIsZoomedToFill is True.
// -----------------------------------------------------------------------------

function TSkFlowmotion.GetVisualRect(ImageItem: TImageItem): TRectF;
var
  BaseRect: TRectF;
  CenterX, CenterY, BaseW, BaseH, NewW, NewH: Single;
  ZoomFactor: Double;
  ShiftX, ShiftY: Single;
begin
  if not ImageItem.Visible then
    Exit;
  // ==========================================
  // IGNORE WALLS WHILE CLEARING
  // ==========================================
  if FIsClearing then
  begin
    Result := TRectF.Create(ImageItem.CurrentRect);
    Exit;
  end;
  // ==========================================
  // 1. CALCULATE BASE DIMENSIONS
  // ==========================================
  // Determine if we should use CurrentRect (Animating) or TargetRect (Static/Idle)
  if (ImageItem.CurrentRect.Right > ImageItem.CurrentRect.Left) and (ImageItem.CurrentRect.Bottom > ImageItem.CurrentRect.Top) then
  begin
    // Normal Case: CurrentRect is valid (has size)
    BaseRect := TRectF.Create(ImageItem.CurrentRect);
    CenterX := (BaseRect.Left + BaseRect.Right) / 2;
    CenterY := (BaseRect.Top + BaseRect.Bottom) / 2;
    BaseW := BaseRect.Width;
    BaseH := BaseRect.Height;
  end
  else
  begin
    // Fallback Case
    // If we are animating, we MUST use CurrentRect even if it's 0 size (e.g., Point start).
    // Using TargetRect here causes "Flash at Target" bug.
    if ImageItem.Animating then
    begin
      BaseRect := TRectF.Create(ImageItem.CurrentRect);
      CenterX := (BaseRect.Left + BaseRect.Right) / 2;
      CenterY := (BaseRect.Top + BaseRect.Bottom) / 2;
      BaseW := BaseRect.Width;
      BaseH := BaseRect.Height;
    end
    else
    begin
      // Static Case: If CurrentRect is empty/invalid but not animating, use TargetRect
      BaseRect := TRectF.Create(ImageItem.TargetRect);
      CenterX := (BaseRect.Left + BaseRect.Right) / 2;
      CenterY := (BaseRect.Top + BaseRect.Bottom) / 2;
      BaseW := BaseRect.Right - BaseRect.Left;
      BaseH := BaseRect.Bottom - BaseRect.Top;
    end;
    if BaseW = 0 then
      BaseW := 1;
    if BaseH = 0 then
      BaseH := 1;
  end;
  // ==========================================================
  // 2. CALCULATE ZOOM FACTOR & STRICT FITTING
  // ==========================================================
  ZoomFactor := ImageItem.FHotZoom;

  // Calculate intended size
  NewW := BaseW * ZoomFactor;
  NewH := BaseH * ZoomFactor;

  // ==========================================================
  // RESTRICT MAX SIZE TO SCREEN
  // ==========================================================
  if NewW > Self.Width then
    ZoomFactor := Self.Width / BaseW;
  if NewH > Self.Height then
  begin
    ZoomFactor := Min(ZoomFactor, Self.Height / BaseH);
  end;

  // Recalculate strict size
  NewW := BaseW * ZoomFactor;
  NewH := BaseH * ZoomFactor;
  // Create Unbounded Rect
  Result := TRectF.Create(CenterX - NewW / 2, CenterY - NewH / 2, CenterX + NewW / 2, CenterY + NewH / 2);
  // ==========================================================
  // 3. WALL SLIDING / ANCHORING
  // ==========================================================
  // While the selected image is flying to the center (ZoomSelectedtoCenter),
  // we must NOT clamp it to the walls and must not add the hover offset,
  // otherwise the straight flight path is distorted and the animation stutters.
  if (ImageItem = FSelectedImage) and FZoomSelectedtoCenter and (ImageItem.ZoomProgress < 0.99) then
    Exit;
  ShiftX := 0;
  ShiftY := 0;
  // Anchor Left (Don't go < 0)
  if Result.Left < 0 then
    ShiftX := -Result.Left;
  // Anchor Top (Don't go < 0)
  if Result.Top < 0 then
    ShiftY := -Result.Top;
  // Anchor Right (Don't go > Width)
  if Result.Right > Self.Width then
    ShiftX := Self.Width - Result.Right;
  // Anchor Bottom (Don't go > Height)
  if Result.Bottom > Self.Height then
    ShiftY := Self.Height - Result.Bottom;
  // Apply calculated shifts
  if (ShiftX <> 0) or (ShiftY <> 0) then
    Result.Offset(ShiftX, ShiftY);
  // ==========================================================
  // APPLY HOVER OFFSET (Micro-Movement)
  // ==========================================================
  if FHoverAlive then
  begin
    Result.Offset(ImageItem.FHoverX, ImageItem.FHoverY);
  end;
end;

function TSkFlowmotion.GetLoadingCount: Integer;
begin
  Result := FLoadingCount;
end;

function TSkFlowmotion.GetMasterItem(Index: Integer): TFlowMasterItem;
begin
  FMasterItem.FIndex := Index;
  Result := FMasterItem;
end;
// --- Activation Zones ---

procedure TSkFlowmotion.AddActivationZone(const AName: string; const ARect: TRectF);
begin
  SetLength(FActivationZones, Length(FActivationZones) + 1);
  FActivationZones[High(FActivationZones)].Name := AName;
  FActivationZones[High(FActivationZones)].Rect := ARect;
end;

procedure TSkFlowmotion.ClearActivationZones;
begin
  SetLength(FActivationZones, 0);
end;
// -----------------------------------------------------------------------------
// INTERNAL METHODS: IMAGE CONVERSION HELPERS
// -----------------------------------------------------------------------------
 {     //for later use
function TSkFlowmotion.SkImageToBitmap(Img: ISkImage): TBitmap;
var
  MS: TMemoryStream;
begin
  Result := nil;
  if not Assigned(Img) then
    Exit;
  MS := TMemoryStream.Create;
  try
    // Encode the Skia image to a Stream
    // Using PNG format ensures transparency (Alpha) is preserved
    Img.EncodeToStream(MS, TSkEncodedImageFormat.PNG, 80);
    MS.Position := 0;
    // Create FMX Bitmap and load from the stream
    Result := TBitmap.Create;
    Result.LoadFromStream(MS);
  finally
    MS.Free;
  end;
end;
}

function TSkFlowmotion.BitmapToSkImage(Bmp: TBitmap): ISkImage;
var
  MS: TMemoryStream;
begin
  Result := nil;
  if not Assigned(Bmp) then
    Exit;
  MS := TMemoryStream.Create;
  try
    Bmp.SaveToStream(MS);
    MS.Position := 0;
    Result := TSkImage.MakeFromEncodedStream(MS);
  finally
    MS.Free;
  end;
end;

function TSkFlowmotion.ResizeImageIfNeeded(const Source: ISkImage): ISkImage;
var
  Info: TSkImageInfo;
  Surface: ISkSurface;
  NewW, NewH: Integer;
  Scale: Single;
begin
  Result := Source;

  // 1. Safety checks
  if not Assigned(Source) then
    Exit;
  if FMaxInternalPicSize <= 0 then
    Exit; // 0 means "Keep Original"

  // 2. Check if resizing is needed
  if (Source.Width <= FMaxInternalPicSize) and (Source.Height <= FMaxInternalPicSize) then
    Exit;

  // 3. Calculate new dimensions preserving Aspect Ratio
  if Source.Width > Source.Height then
    Scale := FMaxInternalPicSize / Source.Width
  else
    Scale := FMaxInternalPicSize / Source.Height;

  NewW := Round(Source.Width * Scale);
  NewH := Round(Source.Height * Scale);

  // 4. Create a temporary Surface to draw the scaled version
  // We use RGBA8888 and Premul Alpha which is standard for FMX/Skia
  Info := TSkImageInfo.Create(NewW, NewH, TSkColorType.RGBA8888, TSkAlphaType.Premul);
  Surface := TSkSurface.MakeRaster(Info);

  if Assigned(Surface) then
  begin
    Surface.Canvas.Clear(TAlphaColors.Null);
    // High quality filter ensures the resized picture looks good
    // Change to TSkSamplingOptions.Medium if loading is still too slow
    Surface.Canvas.DrawImageRect(Source, RectF(0, 0, Source.Width, Source.Height), RectF(0, 0, NewW, NewH), TSkSamplingOptions.High);

    // 5. Return the new, smaller image
    Result := Surface.MakeImageSnapshot;
  end;
end;

function TSkFlowmotion.GetOptimalSize(const OriginalWidth, OriginalHeight: Integer; const MaxWidth, MaxHeight: Double): TSize;
var
  ScaleX, ScaleY, Scale: Double;
begin
  if (OriginalWidth <= 0) or (OriginalHeight <= 0) or (MaxWidth <= 0) or (MaxHeight <= 0) then
  begin
    Result.Width := OriginalWidth;
    Result.Height := OriginalHeight;
    Exit;
  end;

  ScaleX := MaxWidth / OriginalWidth;
  ScaleY := MaxHeight / OriginalHeight;

  // Normale proportionale Skalierung
  Scale := Min(ScaleX, ScaleY);

  Result.Width := Round(OriginalWidth * Scale);
  Result.Height := Round(OriginalHeight * Scale);

  // ==================================================================
  // HARD-LIMIT FÜR MAXZOOMSIZE
  // Verhindert, dass das Bild in eine Richtung über das Limit ragt
  // ==================================================================
  if (Result.Width > MaxWidth) then
    Result.Width := Round(MaxWidth);

  if (Result.Height > MaxHeight) then
    Result.Height := Round(MaxHeight);
  // ==================================================================
end;


// --- SmallPic Helper ---

function TSkFlowmotion.GetSmallPicBitmap(const Index: Integer): TBitmap;
var
  Sz: TSize;
begin
  Result := nil;
  { 1. Basic checks }
  if (FSmallPicImageList = nil) then
    Exit;
  if (Index < 0) or (Index >= FSmallPicImageList.Count) then
    Exit;
  { 2. Determine size.
     WORKAROUND: We cannot reliably read FSmallPicImageList.Width across all FMX versions easily.
     For now, we hardcode a standard 16x16 icon size. }
  Sz := TSize.Create(16, 16);
  { 3. Get Bitmap using complex FMX logic }
  try
    { FMX expects TSizeF usually for GetBitmap in newer versions }
    Result := FSmallPicImageList.Bitmap(TSizeF.Create(Sz.cx, Sz.cy), Index);
  except
    { Fallback if it fails }
    Result := nil;
  end;
end;
// -----------------------------------------------------------------------------
// PAGING METHODS
// -----------------------------------------------------------------------------

function TSkFlowmotion.GetPageCount: Integer;
begin
  if FPageSize > 0 then
    Result := (FAllFiles.Count + FPageSize - 1) div FPageSize
  else
    Result := 1;
end;

function TSkFlowmotion.GetPageStartIndex: Integer;
begin
  Result := FCurrentPage * FPageSize;
end;

function TSkFlowmotion.GetPageEndIndex: Integer;
begin
  Result := Min((FCurrentPage + 1) * FPageSize, FAllFiles.Count) - 1;
end;

procedure TSkFlowmotion.DeselectZoomedImage;
var
  i: Integer;
begin
  FIsZoomedToFill := False;
  FOnFullscreenEnterFired := False;
  for i := 0 to FImages.Count - 1 do
  begin
    TImageItem(FImages[i]).FHotZoomTarget := 1.0;
  end;
  Hint := '';
  if FFreeFloat then
  begin
    if FSelectedImage <> nil then
    begin
      FSelectedImage.IsSelected := False;
      FSelectedImage := nil;
      FCurrentSelectedIndex := -1;
      FHotItem := nil;
    end;
    Repaint;
  end
  else
    SetSelectedImage(nil, -1);
end;

procedure TSkFlowmotion.ShowPage(Page: Integer);
var
  i, StartIdx, EndIdx: Integer;
  ImageItem: TImageItem;
  FileName: string;
  StartTime: Cardinal;
begin
  if (not visible) or (FAllFiles.Count = 0) then
    Exit;
  if FisClearing or FPageChangeInProgress then
    Exit;

  StopAnimationThread;
  FPageChangeInProgress := True;
  try
    { --- CLEANUP PREVIOUS PAGE --- }
    // Free any thread objects that are still alive
    for i := 0 to FLoadingThreads.Count - 1 do
    begin
      try
        TImageLoadThread(FLoadingThreads[i]).Free;
      except
        // Ignore errors if thread is already dead
      end;
    end;

    if FImages.Count > 0 then
      ClearNonThreaded(true, true, Rect(0, 0, 0, 0), Rect(0, 0, 0, 0), iesFromBottom, false);

    // We must explicitly free the ImageItem objects
    for i := 0 to FImages.Count - 1 do
      TImageItem(FImages[i]).Free;
    FImages.Clear;
    Freeandnil(FImages);
    FImages := TList.Create;

    FHotItem := nil;
    FSelectedImage := nil;
    FWasSelectedItem := nil;
    FCurrentSelectedIndex := -1;
    FBreathingPhase := 0.0;
    FRotatingImage := nil;
    FIsRotating := False;
    FDraggedImage := nil;
    FDraggingImage := False;
    FDraggingSelected := False;
    FIsMouseOverHandle := False;

    { Reset any leftover page-out state so no overlapping CalculateLayout
      calls are triggered while the new page is being built }
    FPageOutProgress := 0;
    FFallingOut := False;
    FInFallAnimation := False;
    FWaveActive := False;

    // Wait a brief moment for threads to finish naturally
    StartTime := GetTickCount;
    while (FLoadingThreads.Count > 0) and ((GetTickCount - StartTime) < 500) do
    begin
      CheckSynchronize(10);
      Sleep(10);
    end;

    FLoadingThreads.Clear;
    FLoadingCount := 0;

    { --- 3. LOAD NEW PAGE --- }
    StartIdx := Page * FPageSize;
    EndIdx := Min(StartIdx + FPageSize, FAllFiles.Count) - 1;
    FCurrentPage := Page;

    for i := StartIdx to EndIdx do
    begin
      FileName := FAllFiles[i];
      if TFile.Exists(FileName) then
      begin
        ImageItem := TImageItem.Create;
        ImageItem.SkImage := TSkImage.MakeFromEncodedFile(FileName);
        ImageItem.SkImage := ResizeImageIfNeeded(ImageItem.SkImage);
        ImageItem.Caption := FAllCaptions[i];
        ImageItem.Path := FAllPaths[i];
        ImageItem.Hint := FAllHints[i];
        ImageItem.FileName := FileName;
        ImageItem.InfoText := FAllInfoTexts[i];
        ImageItem.ImageIndex := i;
        ImageItem.DominantColor := uSkFlowEffects.GetDominantColor(ImageItem.SkImage);
        ImageItem.Direction := GetEntryDirection;

        { Retrieve SmallPic Index from Master List }
        if i < FAllSmallPicIndices.Count then
          ImageItem.SmallPicIndex := Integer(FAllSmallPicIndices[i])
        else
          ImageItem.SmallPicIndex := -1;

        ImageItem.Visible := False;
        FImages.Add(ImageItem);
      end;
    end;

    { --- 4. RECALCULATE AND ANIMATE --- }
    CalculateLayout;
    for i := 0 to FImages.Count - 1 do
    begin
      ImageItem := TImageItem(FImages[i]);
      if Assigned(ImageItem.SkImage) then
      begin
        AnimateImage(ImageItem, ImageItem.Direction, false, Rect(0, 0, 0, 0));
        ImageItem.Visible := True;
      end;
    end;

    StartAnimationThread;
    Repaint;
  finally
    FPageChangeInProgress := False;
  end;
end;

procedure TSkFlowmotion.SetFlowLayout(Value: TFlowLayout);
begin
  if not visible then
    Exit;
  if FFlowLayout <> Value then
  begin
    DeselectZoomedImage;
    FFlowLayout := Value;
    if FFlowLayout = flPlaceholder then
      CalculateLayoutPLACEHOLDER
    else
      CalculateLayout;
    Repaint;
  end;
end;

procedure TSkFlowmotion.NextPage;
begin
  if FInFallAnimation or FPageChangeInProgress then
    Exit;
  if FCurrentPage < GetPageCount - 1 then
    ShowPage(FCurrentPage + 1);
end;

procedure TSkFlowmotion.PrevPage;
begin
  if FInFallAnimation or FPageChangeInProgress then
    Exit;
  if FCurrentPage > 0 then
    ShowPage(FCurrentPage - 1);
end;
// -----------------------------------------------------------------------------
// ANIMATION LOGIC
// -----------------------------------------------------------------------------

function TSkFlowmotion.AnimationsRunning: Boolean;
var
  i: Integer;
begin
  Result := FInFallAnimation;
  if not Result then
    for i := 0 to FImages.Count - 1 do
      if TImageItem(FImages[i]).Animating then
      begin
        Result := True;
        Exit;
      end;
end;

procedure TSkFlowmotion.FreeAllImagesAndClearLists;
var
  i: Integer;
begin
  FisClearing := True;
  try

    { Free Visual Items }
    for i := 0 to FImages.Count - 1 do
      TImageItem(FImages[i]).Free;
    FImages.Clear;
    Freeandnil(FImages);
    FImages := TList.Create;

    { Clear Master Lists }
    FAllFiles.Clear;
    FAllCaptions.Clear;
    FAllPaths.Clear;
    FAllHints.Clear;
    FAllSmallPicIndices.Clear;
    FAllInfoTexts.Clear;

    { Reset State }
    FHotItem := nil;
    FSelectedImage := nil;
    FWasSelectedItem := nil;
    FCurrentSelectedIndex := -1;
    FCurrentPage := 0;
    FBreathingPhase := 0.0;
    FRotatingImage := nil;
    FIsRotating := False;
    FDraggedImage := nil;
    FDraggingImage := False;
    FDraggingSelected := False;
    FIsMouseOverHandle := False;
    FMatrixCols := nil;
  finally
    FisClearing := False;
    FInFallAnimation := False;
   // StopAnimationThread;
    Repaint;
  end;
end;

function TSkFlowmotion.EaseInOutQuad(t: Double): Double;
begin
  if t < 0.5 then
    Result := 2 * t * t
  else
    Result := -1 + (4 - 2 * t) * t;
end;

function TSkFlowmotion.GetEntryDirection: TImageEntryStyle;
begin
  Result := TImageEntryStyle(Ord(FImageEntryStyle));
end;

procedure TSkFlowmotion.UpdateGridSnapshot(ImageItem: TImageItem; const TargetSize: TSize);
var
  Info: TSkImageInfo;
  Surface: ISkSurface;
  HighQualityOpts: TSkSamplingOptions;
begin
  if not Assigned(ImageItem.FSkImage) then
    Exit;
  if (TargetSize.cx <= 0) or (TargetSize.cy <= 0) then
    Exit;
  // Check if update is needed...
  if (ImageItem.FGridSnapshotSize.cx = TargetSize.cx) and (ImageItem.FGridSnapshotSize.cy = TargetSize.cy) then
    Exit;
  Surface := nil; // Ensure local is nil before assignment
  try
    Info := TSkImageInfo.Create(TargetSize.cx, TargetSize.cy, TSkColorType.RGBA8888, TSkAlphaType.Premul);
    Surface := TSkSurface.MakeRaster(Info);
    if Assigned(Surface) then
    begin
      Surface.Canvas.Clear(TAlphaColors.Null);

      if FMitchellQuality then
      begin
        HighQualityOpts.UseCubic := True;
        HighQualityOpts := TSkSamplingOptions.High;
        HighQualityOpts.Cubic := TSkCubicResampler.Mitchell; // Super sharp
      end
      else
      begin
        HighQualityOpts.UseCubic := False;
        HighQualityOpts := TSkSamplingOptions.Medium;
      end;

      Surface.Canvas.DrawImageRect(ImageItem.FSkImage, RectF(0, 0, ImageItem.SkImage.Width, ImageItem.SkImage.Height), RectF(0, 0, TargetSize.cx, TargetSize.cy), HighQualityOpts); // Use the new opts
      ImageItem.FGridSnapshot := Surface.MakeImageSnapshot;
      ImageItem.FGridSnapshotSize := TargetSize;
      Surface := nil;
    end;
  except
    ImageItem.FGridSnapshot := nil;
    ImageItem.FGridSnapshotSize.cx := 0;
    ImageItem.FGridSnapshotSize.cy := 0;
    Surface := nil; // Ensure Surface is nil
  end;
end;

procedure TSkFlowmotion.AnimateImage(ImageItem: TImageItem; EntryStyle: TImageEntryStyle; UseSavedPosition: Boolean; SavedTargetRect: TRect);
var
  StartX, StartY, W, H: Integer;
  Target: TRect;
  EffectiveStyle: TImageEntryStyle;
  CenterX, CenterY: Integer;
  StartAngleCalc: Single;
begin
  if ImageItem = nil then
    Exit;

  { Determine target position }
  if UseSavedPosition then
    Target := SavedTargetRect
  else
    Target := ImageItem.TargetRect;

  W := Target.Right - Target.Left;
  H := Target.Bottom - Target.Top;

  EffectiveStyle := EntryStyle;
  if EffectiveStyle = iesRandom then
    EffectiveStyle := TImageEntryStyle(Random(8) + 1); // 1..8 = the eight side directions

  { Calculate Start Position based on animation style }
  case EffectiveStyle of
    iesFromLeft:
      begin
        StartX := -W - 100; // far outside left
        StartY := Target.Top + (Target.Bottom - Target.Top - H) div 2;
      end;
    iesFromRight:
      begin
        StartX := trunc(Width) + 100; // far outside right
        StartY := Target.Top + (Target.Bottom - Target.Top - H) div 2;
      end;
    iesFromTop:
      begin
        StartX := Target.Left + (Target.Right - Target.Left - W) div 2;
        StartY := -H - 100; // far above
      end;
    iesFromBottom:
      begin
        StartX := Target.Left + (Target.Right - Target.Left - W) div 2;
        StartY := trunc(Height) + 100; // far below
      end;
    iesFromTopLeft:
      begin
        StartX := -W - 100;
        StartY := -H - 100;
      end;
    iesFromTopRight:
      begin
        StartX := trunc(Width) + 100;
        StartY := -H - 100;
      end;
    iesFromBottomLeft:
      begin
        StartX := -W - 100;
        StartY := trunc(Height) + 100;
      end;
    iesFromBottomRight:
      begin
        StartX := trunc(Width) + 100;
        StartY := trunc(Height) + 100;
      end;
    iesFromCenter:
      begin
        CenterX := Target.Left + (Target.Right - Target.Left) div 2;
        CenterY := Target.Top + (Target.Bottom - Target.Top) div 2;
        StartX := CenterX;
        StartY := CenterY;
      end;
    iesFromPoint:
      begin
        CenterX := FEntryPoint.X;
        CenterY := FEntryPoint.Y;
        StartX := CenterX;
        StartY := CenterY;
      end;
    iesReplicatorLaser:
      begin
      // Start exactly at the target position (no flying in from sides)
        StartX := Target.Left;
        StartY := Target.Top;
      // We use a tiny single-pixel rect as the start size
      // so the system expands it to TargetRect smoothly.
        ImageItem.StartRect := Rect(StartX + (W div 2), StartY + (H div 2), StartX + (W div 2) + 1, StartY + (H div 2) + 1);
      end;
  else
    begin
      StartX := Target.Left;
      StartY := Target.Top;
    end;
  end;

  { Set Start Rect (scaled) }
  if (EffectiveStyle in [iesFromCenter, iesFromPoint]) then
    ImageItem.StartRect := Rect(StartX, StartY, StartX, StartY) // single pixel
  else
    ImageItem.StartRect := Rect(StartX + Round(W * (1 - START_SCALE) / 2), StartY + Round(H * (1 - START_SCALE) / 2), StartX + Round(W * START_SCALE) + Round(W * (1 - START_SCALE) / 2), StartY + Round(H * START_SCALE) + Round(H * (1 - START_SCALE) / 2));

  { Set Animation State }
  ImageItem.CurrentRect := ImageItem.StartRect;
  ImageItem.FHotZoom := 1.0;
  ImageItem.FHotZoomTarget := 1.0;
  ImageItem.TargetRect := Target;
  ImageItem.AnimationProgress := 0;
  ImageItem.Animating := True;

  // We ONLY set TargetAlpha. We DO NOT force Alpha to 0.
  // This allows the animation thread to handle the transition smoothly
  // from the current Alpha (e.g., START_ALPHA) to TargetAlpha.
  // ImageItem.Alpha := 0;  <--- REMOVED THIS LINE
  ImageItem.TargetAlpha := FAlphaStatic;    // Ensure we fade in to static alpha

  { === APPLY STARTING ROTATION === }
  // Logic to handle Fixed Angle vs Random Angle
  // Case 1: User wants a specific fixed angle (FStartingAngle is not -1)
  if FStartingAngle <> -1 then
  begin
    StartAngleCalc := FStartingAngle;
  end
  else
  begin
    // Case 2: User wants random angle (FStartingAngle is -1)
    // We generate a random value.
    StartAngleCalc := (Random - 0.5) * 20;
  end;
  // We must set BOTH properties.
  // ActualRotation: Where the image is NOW (at the start of animation).
  // TargetRotation: Where the smoothing engine thinks it SHOULD BE.
  // If Target is 0 and Actual is Random, the engine fights you.
  ImageItem.FActualRotation := StartAngleCalc;
  ImageItem.FTargetRotation := StartAngleCalc;
end;

procedure TSkFlowmotion.StartZoomAnimation(ImageItem: TImageItem; ZoomIn: Boolean);
var
  CenterX, CenterY: Integer;
  ImageSize: TSize;
begin
  if ImageItem = nil then
    Exit;
  ImageItem.ZoomProgress := 0;
  ImageItem.AnimationProgress := 0;
  ImageItem.Animating := True;
  ImageItem.StartRect := ImageItem.CurrentRect;

  if FBreathingEnabled then
    FBreathingPhase := 0.0;
  // ==========================================================
  // DYNAMIC SIZE LIMITING (80% Screen Rule)
  // ==========================================================
  if Assigned(ImageItem.SkImage) then
  begin
    // FMaxZoomSize ist jetzt ein Prozentwert (z.B. 65 für 65% der Screen-Größe)
    var DynMaxSize := Min(Width, Height) * (FMaxZoomSize / 100.0);
    ImageSize := GetOptimalSize(ImageItem.SkImage.Width, ImageItem.SkImage.Height, DynMaxSize, DynMaxSize);
  end;

  // === ZOOM OUT LOGIC ===
  if not ZoomIn then
  begin
    if FreeFloat then
    begin
      ImageItem.TargetRect := ImageItem.StartRect;
      ImageItem.HotZoom := 1;
    end;

    if not IsRectEmpty(ImageItem.OriginalTargetRect) then
    begin
      if not ImageItem.FHasCustomPos then
        ImageItem.TargetRect := ImageItem.OriginalTargetRect
      else
      begin
        CenterX := (ImageItem.CurrentRect.Left + ImageItem.CurrentRect.Right) div 2;
        CenterY := (ImageItem.CurrentRect.Top + ImageItem.CurrentRect.Bottom) div 2;
        ImageItem.TargetRect := Rect(
          CenterX - (ImageItem.OriginalTargetRect.Width div 2),
          CenterY - (ImageItem.OriginalTargetRect.Height div 2),
          CenterX + (ImageItem.OriginalTargetRect.Width div 2),
          CenterY + (ImageItem.OriginalTargetRect.Height div 2));
      end;
    end;

    ImageItem.AnimationProgress := 0;
    ImageItem.Animating := True;

    if FZoomSelectedtoCenter and FKeepSpaceforZoomed then
      CalculateLayout;
    Exit;
  end
  else
  begin
    if IsRectEmpty(ImageItem.OriginalTargetRect) then
      ImageItem.OriginalTargetRect := ImageItem.TargetRect;
    ImageItem.StartRect := ImageItem.CurrentRect;
  end;



  // === ZOOM IN LOGIC ===
  if FZoomSelectedtoCenter then
  begin
    // === ZOOM TO CENTER (Normal Layout) ===
    // Uses the clamped ImageSize calculated above
    CenterX := (trunc(Width) - ImageSize.cx) div 2;
    CenterY := (trunc(Height) - ImageSize.cy) div 2;
    ImageItem.TargetRect := Rect(CenterX, CenterY, CenterX + ImageSize.cx, CenterY + ImageSize.cy);
  end
  else
  begin
    // === ZOOM IN PLACE (If Center Off) ===
    CenterX := (ImageItem.StartRect.Left + ImageItem.StartRect.Right) div 2;
    CenterY := (ImageItem.StartRect.Top + ImageItem.StartRect.Bottom) div 2;
    ImageItem.TargetRect := Rect(CenterX - (ImageSize.cx div 2), CenterY - (ImageSize.cy div 2), CenterX + (ImageSize.cx div 2), CenterY + (ImageSize.cy div 2));
  end;

  { Recalculate layout so other images move out of center way }
  // === ONLY RECALCULATE IF ZOOMING TO CENTER ===
  if FZoomSelectedtoCenter and FKeepSpaceforZoomed then
    CalculateLayout;
end;

// -----------------------------------------------------------------------------
// VISUAL PAINT METHOD (SKIA RENDERING)
// -----------------------------------------------------------------------------

// Helper comparison function for sorting items by Z-Order (drawing priority)
// Used in the Paint/Draw method to determine the order in which items are rendered.
// Higher return value means "A should be drawn after B" (A on top).

function CompareZOrder(A, B: Pointer): Integer;
var
  Img1, Img2: TImageItem;
  IsAnim1, IsAnim2: Boolean;
  Zoom1, Zoom2: Single;
  Rect1, Rect2: TRectF;
  Y1, Y2: Single;
begin
  Img1 := TImageItem(A);
  Img2 := TImageItem(B);

  // 1. FORCE SELECTED TO TOP (Using Global Variable)
  // This prevents the selected item from flickering behind neighbors
  if (Img1 = GlobalSortSelectedItem) and (Img2 <> GlobalSortSelectedItem) then
  begin
    Result := 1; // Img1 is Selected -> Draw Last (On Top)
    Exit;
  end;
  if (Img2 = GlobalSortSelectedItem) and (Img1 <> GlobalSortSelectedItem) then
  begin
    Result := -1; // Img2 is Selected -> Draw Last
    Exit;
  end;

  // 2. FORCE HOT ITEM TO TOP (Using Global Variable)
  // If not selected, the hovered item is priority
  if (Img1 = GlobalSortHotItem) and (Img2 <> GlobalSortSelectedItem) then
  begin
    Result := 1;
    Exit;
  end;
  if (Img2 = GlobalSortHotItem) and (Img1 <> GlobalSortSelectedItem) then
  begin
    Result := -1;
    Exit;
  end;

  // 3. CHECK ACTIVITY
  // We define "Active" as: Animating, or just entered (Entry < 1.0)
  IsAnim1 := Img1.Animating or (Img1.AnimationProgress < 0.99);
  IsAnim2 := Img2.Animating or (Img2.AnimationProgress < 0.99);

  // 4. STABLE SORT FOR STATIC ITEMS
  // If BOTH are static (not animating, not selected, not hot),
  // we sort by FImageIndex. This locks the Z-order to the grid index.
  // Item 0 will ALWAYS be below Item 1. NO FLICKERING.
  if (not IsAnim1) and (not IsAnim2) then
  begin
    if Img1.FImageIndex <> Img2.FImageIndex then
    begin
      Result := IfThen(Img1.FImageIndex > Img2.FImageIndex, 1, -1);
      Exit;
    end;
  end;

  // 5. DYNAMIC SORT FOR ACTIVE ITEMS
  // If one or both are animating, we use the visual logic (Zoom/Position)
  // so they overlap correctly while moving.

  // Compare Zoom (Larger = Closer = On Top)
  Zoom1 := Img1.FHotZoom;
  Zoom2 := Img2.FHotZoom;
  if Zoom1 <> Zoom2 then
  begin
    Result := IfThen(Zoom1 > Zoom2, 1, -1);
    Exit;
  end;

  // Compare Center Y (Lower on screen = Closer = On Top)
  // Use TargetRect if Current is empty (e.g. starting animation)
  if not IsRectEmpty(Img1.CurrentRect) then
    Rect1 := Img1.CurrentRect
  else
    Rect1 := Img1.TargetRect;

  if not IsRectEmpty(Img2.CurrentRect) then
    Rect2 := Img2.CurrentRect
  else
    Rect2 := Img2.TargetRect;

  Y1 := Rect1.Top + Rect1.Height / 2;
  Y2 := Rect2.Top + Rect2.Height / 2;

  if Abs(Y1 - Y2) > 1.0 then
  begin
    Result := IfThen(Y1 > Y2, 1, -1);
    Exit;
  end;

  // 6. FALLBACK: SORT BY INDEX
  // If visual properties are identical, sort by Index to be deterministic
  if Img1.FImageIndex <> Img2.FImageIndex then
  begin
    Result := IfThen(Img1.FImageIndex > Img2.FImageIndex, 1, -1);
    Exit;
  end;

  Result := 0;
end;

// -----------------------------------------------------------------------------
// DRAW FLUID INFO (Main Function)
// -----------------------------------------------------------------------------
procedure TSkFlowmotion.DrawFluidInfo(const AItem: TImageItem; const VisualRect: TRectF; ACanvas: ISkCanvas);
var
  InfoLines: TStringList;
  CurrentLine, CurrentWord, CleanInfoText: string;
  CharI: Integer;
  MaxCaptionWidth: Integer;
  LineSpacing: Single;
  LineTextWidth, TextDrawX, DrawY: Single;
  ZoomFactor, Amplitude, WaveX, WaveY, CenterX, CenterY, BreathingPulse: Single;
  TotalImageWidth, TotalImageHeight, TargetPanelWidth: Single;
  TargetPanelL, TargetPanelR, TargetPanelT, TargetPanelB: Single;
  TargetPanelW, TargetPanelH: Single;
  CurrentPanelL, CurrentPanelR, CurrentPanelT, CurrentPanelB, CurrentPanelW, CurrentPanelH, LineWidth: Single;
  BaseImageW, BaseImageH: Single;
  LPaint: ISkPaint;
  LSkFont: ISkFont;
  LSkStyle: TSkFontStyle;
  ActualDirection: TInfoPanelDirection;
  SnapshotInfo: TSkImageInfo;
  TextSurface: ISkSurface;
  TextSnapshot: ISkImage;
  CurrentHash: Cardinal;

  function IsWide: Boolean;
  begin
    Result := (BaseImageW > BaseImageH);
  end;

  function CalcHash(const AStr: string; W, H: Integer): Cardinal;
  var
    i: Integer;
    Len: Integer;
  begin
    Result := (W * 31) + H;
    Len := Length(AStr);

    if Len > 0 then
    begin
      for i := 1 to Len do
        Result := Result + (Ord(AStr[i]) * 17) + i;
    end;
  end;

begin
  if not Assigned(AItem) then
    Exit;
  if AItem.FInfoProgress <= 0.01 then
    Exit;

  LPaint := TSkPaint.Create;
  LPaint.AntiAlias := True;
  LSkStyle := TSkFontStyle.Normal;
  if TFontStyle.fsBold in FInfoFont.Style then
    LSkStyle := TSkFontStyle.Bold;
  if TFontStyle.fsItalic in FInfoFont.Style then
    LSkStyle := TSkFontStyle.Italic;
  LSkFont := TSkFont.Create(TSkTypeface.MakeFromName(FInfoFont.Family, LSkStyle), FInfoFont.Size);

  InfoLines := nil;
  TextSurface := nil;
  TextSnapshot := nil;

  try
    LineSpacing := FInfoFont.Size * 1.4;

    CleanInfoText := StringReplace(AItem.FInfoText, '\n', #10, [rfReplaceAll]);

    // --- FAST EXIT FOR EMPTY TEXT ---
    if Trim(CleanInfoText) = '' then
      Exit;

    InfoLines := TStringList.Create;

    if (AItem.TargetRect.Right > AItem.TargetRect.Left) and (AItem.TargetRect.Bottom > AItem.TargetRect.Top) then
    begin
      BaseImageW := AItem.TargetRect.Right - AItem.TargetRect.Left;
      BaseImageH := AItem.TargetRect.Bottom - AItem.TargetRect.Top;
    end
    else
    begin
      BaseImageW := VisualRect.Right - VisualRect.Left;
      BaseImageH := VisualRect.Bottom - VisualRect.Top;
    end;

    ActualDirection := FInfoPanelDirection;
    if ActualDirection = ipdAuto then
    begin
      if IsWide then
        ActualDirection := ipdRight
      else
        ActualDirection := ipdBottom;
    end;

    case ActualDirection of
      ipdLeft, ipdRight:
        begin
          TargetPanelW := BaseImageW * FInfoPanelWidthPercent;
          TargetPanelH := BaseImageH;
        end;
      ipdTop, ipdBottom:
        begin
          TargetPanelW := BaseImageW;
          TargetPanelH := BaseImageH * FInfoPanelWidthPercent;
        end;
    end;

    TargetPanelW := Round(TargetPanelW);
    TargetPanelH := Round(TargetPanelH);
    if TargetPanelW < 10 then
      TargetPanelW := 10;
    if TargetPanelH < 10 then
      TargetPanelH := 10;
    MaxCaptionWidth := Trunc(TargetPanelW - 40);
    if MaxCaptionWidth < 10 then
      MaxCaptionWidth := 10;

    CurrentLine := '';
    CurrentWord := '';
    CharI := 1;

    // --- WORD WRAP LOGIC (with Skia Measure) ---
    while CharI <= Length(CleanInfoText) do
    begin
      if CleanInfoText[CharI] = #10 then
      begin
        InfoLines.Add(CurrentLine);
        CurrentLine := '';
        Inc(CharI);
        Continue;
      end;
      if CleanInfoText[CharI] = '|' then
      begin
        InfoLines.Add(CurrentLine);
        CurrentLine := '';
        Inc(CharI);
        Continue;
      end;
      if CleanInfoText[CharI] = ' ' then
      begin
        if CurrentWord <> '' then
        begin
          if CurrentLine = '' then
            LineWidth := LSkFont.MeasureText(CurrentWord, LPaint)
          else
            LineWidth := LSkFont.MeasureText(CurrentLine + ' ' + CurrentWord, LPaint);

          if LineWidth > MaxCaptionWidth then
          begin
            if CurrentLine <> '' then
              InfoLines.Add(CurrentLine);
            CurrentLine := CurrentWord;
          end
          else
          begin
            if CurrentLine = '' then
              CurrentLine := CurrentWord
            else
              CurrentLine := CurrentLine + ' ' + CurrentWord;
          end;
        end;
        CurrentWord := '';
        Inc(CharI);
        Continue;
      end;

      CurrentWord := CurrentWord + CleanInfoText[CharI];
      Inc(CharI);

      if CharI > Length(CleanInfoText) then
      begin
        if CurrentWord <> '' then
        begin
          if CurrentLine = '' then
            LineWidth := LSkFont.MeasureText(CurrentWord, LPaint)
          else
            LineWidth := LSkFont.MeasureText(CurrentLine + ' ' + CurrentWord, LPaint);

          if LineWidth > MaxCaptionWidth then
          begin
            if CurrentLine <> '' then
              InfoLines.Add(CurrentLine);
            CurrentLine := CurrentWord;
          end
          else
          begin
            if CurrentLine = '' then
              CurrentLine := CurrentWord
            else
              CurrentLine := CurrentLine + ' ' + CurrentWord;
          end;
        end;
      end;
    end;
    if CurrentLine <> '' then
      InfoLines.Add(CurrentLine);

    // --- GEOMETRY CALCULATION ---
    ZoomFactor := Max(1.0, AItem.FHotZoom);
    Amplitude := 5.0 * ZoomFactor;
    BreathingPulse := 1.0 + (Sin(FBreathingPhase * 2 * PI) * 0.1);

    case ActualDirection of
      ipdLeft:
        begin
          TargetPanelL := VisualRect.Left;
          TargetPanelR := TargetPanelL + TargetPanelW;
          TargetPanelT := VisualRect.Top;
          TargetPanelB := VisualRect.Bottom;
        end;
      ipdRight:
        begin
          TargetPanelR := VisualRect.Right;
          TargetPanelL := TargetPanelR - TargetPanelW;
          TargetPanelT := VisualRect.Top;
          TargetPanelB := VisualRect.Bottom;
        end;
      ipdTop:
        begin
          TargetPanelT := VisualRect.Top;
          TargetPanelB := TargetPanelT + TargetPanelH;
          TargetPanelL := VisualRect.Left;
          TargetPanelR := VisualRect.Right;
        end;
      ipdBottom:
        begin
          TargetPanelB := VisualRect.Bottom;
          TargetPanelT := TargetPanelB - TargetPanelH;
          TargetPanelL := VisualRect.Left;
          TargetPanelR := VisualRect.Right;
        end;
    end;

    case ActualDirection of
      ipdLeft:
        begin
          CurrentPanelL := TargetPanelL;
          CurrentPanelW := TargetPanelW * AItem.FInfoProgress;
          CurrentPanelR := CurrentPanelL + CurrentPanelW;
          CurrentPanelT := TargetPanelT;
          CurrentPanelB := TargetPanelB;
        end;
      ipdRight:
        begin
          CurrentPanelR := TargetPanelR;
          CurrentPanelW := TargetPanelW * AItem.FInfoProgress;
          CurrentPanelL := TargetPanelR - CurrentPanelW;
          CurrentPanelT := TargetPanelT;
          CurrentPanelB := TargetPanelB;
        end;
      ipdTop:
        begin
          CurrentPanelT := TargetPanelT;
          CurrentPanelH := TargetPanelH * AItem.FInfoProgress;
          CurrentPanelB := CurrentPanelT + CurrentPanelH;
          CurrentPanelL := TargetPanelL;
          CurrentPanelR := TargetPanelR;
        end;
      ipdBottom:
        begin
          CurrentPanelB := TargetPanelB;
          CurrentPanelH := TargetPanelH * AItem.FInfoProgress;
          CurrentPanelT := TargetPanelB - CurrentPanelH;
          CurrentPanelL := TargetPanelL;
          CurrentPanelR := TargetPanelR;
        end;
    end;

    CenterX := (CurrentPanelL + CurrentPanelR) / 2;
    CenterY := (CurrentPanelT + CurrentPanelB) / 2;
    WaveX := CurrentPanelL;
    WaveY := CurrentPanelT;
    if Self.FInfoPanelStyle = iasBlurEdge then
    begin
      case ActualDirection of
        ipdLeft:
          WaveX := CurrentPanelR;
        ipdRight:
          WaveX := CurrentPanelL;
        ipdTop:
          WaveY := CurrentPanelB;
        ipdBottom:
          WaveY := CurrentPanelT;
      end;
      if ActualDirection in [ipdLeft, ipdRight] then
        WaveX := WaveX + Sin((CenterY * 0.05)) * Amplitude
      else
        WaveY := WaveY + Sin((CenterX * 0.05)) * Amplitude;
    end;

    // --- CACHING & BAKING STRATEGY ---
    LPaint.ImageFilter := nil;
    LPaint.Style := TSkPaintStyle.Fill;
    LPaint.AntiAlias := True;

    // Calculate Hash
    CurrentHash := CalcHash(CleanInfoText, Round(CurrentPanelR - CurrentPanelL), Round(CurrentPanelB - CurrentPanelT));

    // Check if we can reuse the cached snapshot
    if Assigned(AItem.FCachedTextSnapshot) and (AItem.FCachedTextHash = CurrentHash) then
    begin
      TextSnapshot := AItem.FCachedTextSnapshot;
    end
    else
    begin
      // BAKE NEW TEXT
      SnapshotInfo := TSkImageInfo.Create(Round(CurrentPanelR - CurrentPanelL), Round(CurrentPanelB - CurrentPanelT), TSkColorType.RGBA8888, TSkAlphaType.Premul);
      TextSurface := TSkSurface.MakeRaster(SnapshotInfo);
      TextSurface.Canvas.Clear(TAlphaColors.Null);

      // Draw all text lines onto the surface
      LPaint.Color := FInfoTextColor;
      LPaint.Style := TSkPaintStyle.Fill;
      LPaint.Alpha := 255;

      for var i := 0 to InfoLines.Count - 1 do
      begin
        TextDrawX := 25.0; // Base Margin
        DrawY := 25.0 + (i * LineSpacing);
        TextSurface.Canvas.DrawSimpleText(InfoLines[i], TextDrawX, DrawY, LSkFont, LPaint);
      end;

      TextSnapshot := TextSurface.MakeImageSnapshot;
      AItem.FCachedTextSnapshot := TextSnapshot;
      AItem.FCachedTextHash := CurrentHash;
    end;

    // --- DRAW BASED ON STYLE ---
    var TotalLines: Integer;
    TotalLines := InfoLines.Count;

    if Self.FInfoPanelStyle = iasStatic then
      DrawFluidInfo_Static(AItem, VisualRect, ACanvas, TextSnapshot, CurrentPanelL, CurrentPanelR, CurrentPanelT, CurrentPanelB, BreathingPulse, ZoomFactor, InfoLines, LineSpacing, LPaint, LSkFont, TotalLines, ActualDirection)
    else if Self.FInfoPanelStyle = iasBlurEdge then
      DrawFluidInfo_BlurEdge(AItem, VisualRect, ACanvas, TextSnapshot, CurrentPanelL, CurrentPanelR, CurrentPanelT, CurrentPanelB, WaveX, WaveY, BreathingPulse, ZoomFactor, InfoLines, LineSpacing, LPaint, LSkFont, TotalLines, ActualDirection)
    else if Self.FInfoPanelStyle = iasTransparent then
      DrawFluidInfo_Transparent(AItem, VisualRect, ACanvas, TextSnapshot, CurrentPanelL, CurrentPanelR, CurrentPanelT, CurrentPanelB, BreathingPulse, ZoomFactor, InfoLines, LineSpacing, LPaint, LSkFont, TotalLines, ActualDirection);

  finally
    if Assigned(InfoLines) then
      InfoLines.Free;
    TextSurface := nil;
    TextSnapshot := nil;
  end;
end;
// -----------------------------------------------------------------------------
// DRAW FLUID INFO: TRANSPARENT STYLE (Helper)
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.DrawFluidInfo_Transparent(const AItem: TImageItem; const VisualRect: TRectF; ACanvas: ISkCanvas; TextSnapshot: ISkImage; const CurrentPanelLeft, CurrentPanelRight, CurrentPanelTop, CurrentPanelBottom: Single; const BreathingPulse: Single; const ZoomFactor: Single; const InfoLines: TStringList; const LineSpacing: Single; const Paint: ISkPaint; const SkFont: ISkFont; const MaxLines: Integer; const ActualDirection: TInfoPanelDirection);
var
  StripRect: TRectF;
  PanelAlpha: Single;
  LocalPaint: ISkPaint;
begin
  ACanvas.Save;
  ACanvas.ClipRect(TRectF.Create(CurrentPanelLeft, CurrentPanelTop, CurrentPanelRight, CurrentPanelBottom));

  LocalPaint := TSkPaint.Create(Paint);
  LocalPaint.Style := TSkPaintStyle.Fill;
  LocalPaint.Color := TAlphaColors.Black;

  PanelAlpha := 110.0 * BreathingPulse * ZoomFactor;
  if PanelAlpha > 180.0 then
    PanelAlpha := 180.0;
  if PanelAlpha < 10 then
    PanelAlpha := 10;

  LocalPaint.Alpha := Round(PanelAlpha);
  StripRect := TRectF.Create(CurrentPanelLeft, CurrentPanelTop, CurrentPanelRight, CurrentPanelBottom);
  ACanvas.DrawRect(StripRect, LocalPaint);

  LocalPaint.Color := FInfoTextColor;
  LocalPaint.Style := TSkPaintStyle.Fill;
  LocalPaint.Alpha := 255;

  // OPTIMIZATION: DRAW CACHED SNAPSHOT
  if Assigned(TextSnapshot) then
  begin
    ACanvas.DrawImageRect(TextSnapshot, StripRect, TSkSamplingOptions.High, LocalPaint);
  end;

  ACanvas.Restore;
end;

// -----------------------------------------------------------------------------
// DRAW FLUID INFO: STATIC STYLE (Helper)
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.DrawFluidInfo_Static(const AItem: TImageItem; const VisualRect: TRectF; ACanvas: ISkCanvas; TextSnapshot: ISkImage; const CurrentPanelLeft, CurrentPanelRight, CurrentPanelTop, CurrentPanelBottom: Single; const BreathingPulse: Single; const ZoomFactor: Single; const InfoLines: TStringList; const LineSpacing: Single; const Paint: ISkPaint; const SkFont: ISkFont; const MaxLines: Integer; const ActualDirection: TInfoPanelDirection);
var
  StripRect: TRectF;
  PanelAlpha: Single;
  LocalPaint: ISkPaint;
begin
  ACanvas.Save;
  ACanvas.ClipRect(TRectF.Create(CurrentPanelLeft, CurrentPanelTop, CurrentPanelRight, CurrentPanelBottom));

  LocalPaint := TSkPaint.Create(Paint);
  LocalPaint.Style := TSkPaintStyle.Fill;
  LocalPaint.Color := TAlphaColors.Black;
  PanelAlpha := 240.0;
  LocalPaint.Alpha := Round(PanelAlpha);

  StripRect := TRectF.Create(CurrentPanelLeft, CurrentPanelTop, CurrentPanelRight, CurrentPanelBottom);
  ACanvas.DrawRect(StripRect, LocalPaint);

  LocalPaint.ImageFilter := nil;
  LocalPaint.Color := FInfoTextColor;
  LocalPaint.Style := TSkPaintStyle.Fill;
  LocalPaint.Alpha := 255;

  // OPTIMIZATION: DRAW CACHED SNAPSHOT
  // The TextSnapshot passed here was already baked in the parent DrawFluidInfo method.
  if Assigned(TextSnapshot) then
  begin
    ACanvas.DrawImageRect(TextSnapshot, StripRect, TSkSamplingOptions.High, LocalPaint);
  end;

  ACanvas.Restore;
end;
// -----------------------------------------------------------------------------
// DRAW FLUID INFO: BLUR EDGE STYLE (Helper)
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.DrawFluidInfo_BlurEdge(const AItem: TImageItem; const VisualRect: TRectF; ACanvas: ISkCanvas; TextSnapshot: ISkImage; const CurrentPanelLeft, CurrentPanelRight, CurrentPanelTop, CurrentPanelBottom: Single; const WaveX, WaveY: Single; const BreathingPulse: Single; const ZoomFactor: Single; const InfoLines: TStringList; const LineSpacing: Single; const Paint: ISkPaint; const SkFont: ISkFont; const MaxLines: Integer; const ActualDirection: TInfoPanelDirection);
var
  Builder: ISkPathBuilder;
  Path: ISkPath;
  GlowPaint: ISkPaint;
  Filter: ISkImageFilter;
  StripRect: TRectF;
  StripAlpha, Dist, PanelAlpha: Single;
  X, Y: Integer;
  LocalPaint: ISkPaint;
  TextSurfaceRect: TRectF;
begin
  ACanvas.Save;
  ACanvas.ClipRect(TRectF.Create(CurrentPanelLeft, CurrentPanelTop, CurrentPanelRight, CurrentPanelBottom));

  // 1. Draw Blur Edge (Line)
  Builder := TSkPathBuilder.Create;
  case ActualDirection of
    ipdLeft, ipdRight:
      begin
        Builder.MoveTo(WaveX, CurrentPanelTop);
        Builder.LineTo(WaveX, CurrentPanelBottom);
      end;
    ipdTop, ipdBottom:
      begin
        Builder.MoveTo(CurrentPanelLeft, WaveY);
        Builder.LineTo(CurrentPanelRight, WaveY);
      end;
  end;
  Path := Builder.Snapshot;

  GlowPaint := TSkPaint.Create;
  GlowPaint.Style := TSkPaintStyle.Stroke;
  GlowPaint.StrokeWidth := 15.0;
  GlowPaint.Color := TAlphaColors.Cyan;
  GlowPaint.Alpha := 120;
  Filter := TSkImageFilter.MakeBlur(20.0, 20.0, nil, TSkTileMode.Clamp);
  GlowPaint.ImageFilter := Filter;
  ACanvas.DrawPath(Path, GlowPaint);

  LocalPaint := TSkPaint.Create(Paint);
  LocalPaint.Style := TSkPaintStyle.Stroke;
  LocalPaint.StrokeWidth := 3.0;
  LocalPaint.Color := TAlphaColors.White;
  LocalPaint.Alpha := 180;
  Filter := TSkImageFilter.MakeBlur(4.0, 4.0, nil, TSkTileMode.Clamp);
  LocalPaint.ImageFilter := Filter;
  ACanvas.DrawPath(Path, LocalPaint);

  // 2. Draw Inside Panel (Image Blur)
  Filter := TSkImageFilter.MakeBlur(2.0, 2.0, nil, TSkTileMode.Clamp);
  if Assigned(AItem.SkImage) then
  begin
    LocalPaint.ImageFilter := Filter;
    LocalPaint.Style := TSkPaintStyle.Fill;
    LocalPaint.Alpha := 255;
    LocalPaint.Color := TAlphaColors.White;
    ACanvas.DrawImageRect(AItem.SkImage, VisualRect, TSkSamplingOptions.High, LocalPaint);
  end;

  // 3. Draw Black Overlay (Gradient Fog)
  LocalPaint := TSkPaint.Create(Paint);
  LocalPaint.Style := TSkPaintStyle.Fill;
  LocalPaint.ImageFilter := nil;
  LocalPaint.Color := TAlphaColors.Black;

  if ActualDirection in [ipdLeft, ipdRight] then
  begin
    for X := Round(WaveX) to Round(CurrentPanelRight) do
    begin
      Dist := X - WaveX;
      if (Dist < 30) then
        StripAlpha := (Dist / 30.0) * BreathingPulse
      else
        StripAlpha := BreathingPulse;
      PanelAlpha := 255.0 * StripAlpha * ZoomFactor;
      if PanelAlpha > 255.0 then
        PanelAlpha := 255.0;
      if PanelAlpha < 0 then
        PanelAlpha := 0;
      LocalPaint.Alpha := Round(PanelAlpha);
      if LocalPaint.Alpha > 5 then
      begin
        StripRect := TRectF.Create(X, CurrentPanelTop, X + 4, CurrentPanelBottom);
        ACanvas.DrawRect(StripRect, LocalPaint);
      end;
    end;
  end
  else
  begin
    for Y := Round(WaveY) to Round(CurrentPanelBottom) do
    begin
      Dist := Y - WaveY;
      if (Dist < 30) then
        StripAlpha := (Dist / 30.0) * BreathingPulse
      else
        StripAlpha := BreathingPulse;
      PanelAlpha := 255.0 * StripAlpha * ZoomFactor;
      if PanelAlpha > 255.0 then
        PanelAlpha := 255.0;
      if PanelAlpha < 0 then
        PanelAlpha := 0;
      LocalPaint.Alpha := Round(PanelAlpha);
      if LocalPaint.Alpha > 5 then
      begin
        StripRect := TRectF.Create(CurrentPanelLeft, Y, CurrentPanelRight, Y + 4);
        ACanvas.DrawRect(StripRect, LocalPaint);
      end;
    end;
  end;

  // 4. OPTIMIZATION: DRAW CACHED SNAPSHOT
  LocalPaint.ImageFilter := nil;
  LocalPaint.Color := FInfoTextColor;
  LocalPaint.Style := TSkPaintStyle.Fill;
  LocalPaint.Alpha := 255;

  TextSurfaceRect := TRectF.Create(CurrentPanelLeft, CurrentPanelTop, CurrentPanelRight, CurrentPanelBottom);
  if Assigned(TextSnapshot) then
  begin
    ACanvas.DrawImageRect(TextSnapshot, TextSurfaceRect, TSkSamplingOptions.High, LocalPaint);
  end;

  ACanvas.Restore;
end;

procedure TSkFlowmotion.DrawInfoIndicator(ACanvas: ISkCanvas; const VisualRect: TRectF; const AItem: TImageItem);
var
  Builder: ISkPathBuilder;
  Paint: ISkPaint;
  Apex, TL, BR: TPointF;
  FTempDirection: TInfoPanelDirection;
  EdgeMargin: Single;
  btnSize, btnwidth: Integer;
begin
  // Master Switch
  if not FShowInfoIndicator then
    Exit;

  // Only draw if info exists
  if (AItem.InfoText = '') then
    Exit;

  // If OnlyOnHover is True, we only draw if the mouse is currently over this specific item
  if FInfoIndicatorOnlyOnHover then
  begin
    if (AItem <> FHotItem) and (AItem <> FSelectedImage) then
      Exit;
  end;

  // 1. If panel is OPEN (State = True), don't draw.
  if AItem.FIsInfoShowing then
    Exit;

  // 2. If panel is ANIMATING OUT (State = False, but Progress > 0), don't draw.
  // We use 0.01 as a threshold to ensure the panel is practically gone before showing the arrow.
  if AItem.FInfoProgress > 0.01 then
    Exit;

  // ==========================================================
  // DRAWING CODE (Only executes if Panel is fully closed)
  // ==========================================================

  Paint := TSkPaint.Create;
  Paint.Style := TSkPaintStyle.Fill;

  // >>> DYNAMIC COLOR LOGIC (Same as Rotate Handle) <<<
  if FIsMouseOverInfoIndicator and AItem.IsSelected then
    Paint.Color := FInfoIndicatorHotColor     // Hover (Aqua)
  else
    Paint.Color := FInfoIndicatorColor;       // Normal (Teal/Default)
  Paint.Alpha := 255; // Full Opacity
  Paint.AntiAlias := True;

  // --- CALCULATE DIRECTION ---
  if FInfoPanelDirection = ipdAuto then
  begin
    if VisualRect.Width > VisualRect.Height then
      FTempDirection := ipdRight
    else
      FTempDirection := ipdBottom;
  end
  else
    FTempDirection := FInfoPanelDirection;

  Builder := TSkPathBuilder.Create;

  if AItem.IsSelected then
  begin
    btnSize := 30;
    btnwidth := 10;
    EdgeMargin := 10;
  end
  else
  begin
    btnSize := 20;
    btnwidth := 5;
    EdgeMargin := 5;
  end;

  case FTempDirection of
    ipdLeft: // Panel on Left. Button on Left Edge.
      begin
        Apex := TPointF.Create(VisualRect.Left + EdgeMargin, (VisualRect.Top + VisualRect.Bottom) / 2);
        TL := TPointF.Create(Apex.X - btnwidth, Apex.Y - btnSize);
        BR := TPointF.Create(Apex.X - btnwidth, Apex.Y + btnSize);
      end;
    ipdRight: // Panel on Right. Button on Right Edge.
      begin
        Apex := TPointF.Create(VisualRect.Right - EdgeMargin, (VisualRect.Top + VisualRect.Bottom) / 2);
        TL := TPointF.Create(Apex.X + btnwidth, Apex.Y - btnSize);
        BR := TPointF.Create(Apex.X + btnwidth, Apex.Y + btnSize);
      end;
    ipdTop: // Panel on Top. Button on Top Edge.
      begin
        Apex := TPointF.Create((VisualRect.Left + VisualRect.Right) / 2, VisualRect.Top + EdgeMargin);
        TL := TPointF.Create(Apex.X - btnSize, Apex.Y - btnwidth);
        BR := TPointF.Create(Apex.X + btnSize, Apex.Y - btnwidth);
      end;
    ipdBottom: // Panel on Bottom. Button on Bottom Edge.
      begin
        Apex := TPointF.Create((VisualRect.Left + VisualRect.Right) / 2, VisualRect.Bottom - EdgeMargin);
        TL := TPointF.Create(Apex.X - btnSize, Apex.Y + btnwidth);
        BR := TPointF.Create(Apex.X + btnSize, Apex.Y + btnwidth);
      end;
  end;

  Builder.MoveTo(Apex);
  Builder.LineTo(TL);
  Builder.LineTo(BR);
  Builder.Close;

  ACanvas.DrawPath(Builder.Snapshot, Paint);
end;

function TSkFlowmotion.GetInfoPanelRect(const AItem: TImageItem; const VisualRect: TRectF): TRectF;
var
  PanelW, PanelH: Single;
  ActDir: TInfoPanelDirection;
begin
  Result := RectF(0, 0, 0, 0);
  if (AItem.InfoText = '') then
    Exit;

  if FInfoPanelDirection = ipdAuto then
  begin
    if VisualRect.Width > VisualRect.Height then
      ActDir := ipdRight
    else
      ActDir := ipdBottom;
  end
  else
    ActDir := FInfoPanelDirection;

  case ActDir of
    ipdLeft:
      begin
        PanelW := VisualRect.Width * FInfoPanelWidthPercent;
        Result := RectF(VisualRect.Left, VisualRect.Top, VisualRect.Left + PanelW, VisualRect.Bottom);
      end;
    ipdRight:
      begin
        PanelW := VisualRect.Width * FInfoPanelWidthPercent;
        Result := RectF(VisualRect.Right - PanelW, VisualRect.Top, VisualRect.Right, VisualRect.Bottom);
      end;
    ipdTop:
      begin
        PanelH := VisualRect.Height * FInfoPanelWidthPercent;
        Result := RectF(VisualRect.Left, VisualRect.Top, VisualRect.Right, VisualRect.Top + PanelH);
      end;
    ipdBottom:
      begin
        PanelH := VisualRect.Height * FInfoPanelWidthPercent;
        Result := RectF(VisualRect.Left, VisualRect.Bottom - PanelH, VisualRect.Right, VisualRect.Bottom);
      end;
  end;
end;

procedure TSkFlowmotion.InitMatrix;
var
  DataCallback: uSkFlowEffects.TGetMatrixDataFunc;
begin
  // Create the callback wrapper
  DataCallback :=
    function(Idx: Integer): string
    begin
      Result := Self.GetLiveImageDataString(Idx);
    end;

  uSkFlowEffects.InitMatrix(FMatrixCols, Width, Height, FMatrixFontSize, FImages.Count, DataCallback);
end;

function TSkFlowmotion.GetLiveImageDataString(ImgIdx: Integer): string;
var
  Img: TImageItem;
  CapStr: string;
begin
  Result := 'NO_DATA';

  // Safety check: Is index valid?
  if (ImgIdx < 0) or (ImgIdx >= FImages.Count) then
    Exit;

  // Safety check: Does image item exist?
  Img := TImageItem(FImages[ImgIdx]);
  if Img = nil then
    Exit;

  // 1. Prepare Caption
  CapStr := Img.Caption;
  if (CapStr = '') then
    CapStr := 'No Caption';

  // 2. Sanitize Caption
  // Remove newlines to keep it clean
  CapStr := StringReplace(CapStr, #13#10, '', [rfReplaceAll]);
  CapStr := StringReplace(CapStr, #10, '', [rfReplaceAll]);

  // Escape % so it displays as text instead of being a formatting issue
  CapStr := StringReplace(CapStr, '%', '%%', [rfReplaceAll]);

  // Truncate
  if Length(CapStr) > 20 then
    CapStr := Copy(CapStr, 1, 20);

  // 3. MANUAL STRING CONCATENATION (Safe & Fast)
  // We build the string piece by piece.
  // FloatToStrF(Val, ffFixed, 10, Digits) creates "1.50" style strings.

  Result := 'ID:' + IntToStr(Img.ImageIndex) + '|C_X:' + FloatToStrF(Img.CurrentRect.Left, ffFixed, 10, 0) + '|C_Y:' + FloatToStrF(Img.CurrentRect.Top, ffFixed, 10, 0) + '|T_X:' + FloatToStrF(Img.TargetRect.Left, ffFixed, 10, 0) + '|T_Y:' + FloatToStrF(Img.TargetRect.Top, ffFixed, 10, 0) + '|W:' + IntToStr(Img.TargetRect.Right - Img.TargetRect.Left) + '|H:' + IntToStr(Img.TargetRect.Bottom - Img.TargetRect.Top) + '|Z:' + FloatToStrF(Img.FHotZoom, ffFixed, 10, 2) + // 2 decimal places
    '|R:' + FloatToStrF(Img.ActualRotation, ffFixed, 10, 1) + // 1 decimal place
    '|A:' + IntToStr(Img.Alpha) + '|' + CapStr;
end;

procedure TSkFlowmotion.DrawSmallPicOverlay(const Item: TImageItem; const BaseRect: TRectF; ACanvas: ISkCanvas; Paint: ISkPaint);
var
  IconBmp: TBitmap;
  IconSkImg: ISkImage;
  IconRect: TRectF;
  Margin: Integer;
begin
  // Visibility Checks
  if FShowSmallPicOnlyOnHover and (Item <> FHotItem) and (Item <> FSelectedImage) then
    Exit;
  if not FSmallPicVisible then
    Exit;
  if (Item.SmallPicIndex < 0) or (FSmallPicImageList = nil) then
    Exit;
  if (Item.SmallPicIndex >= FSmallPicImageList.Count) then
    Exit;

  // Get Bitmap
  IconBmp := GetSmallPicBitmap(Item.SmallPicIndex);
  if not Assigned(IconBmp) then
    Exit;

  // Convert to Skia
  IconSkImg := BitmapToSkImage(IconBmp);
  if not Assigned(IconSkImg) then
    Exit;

  // Calculate Position
  Margin := FSmallpicMargin;
  // Raise matching to round edges (same as before)
  if FRoundEdges > 0 then
    Margin := Margin + Round(FRoundEdges * 0.7);

  IconRect := TRectF.Create(0, 0, IconSkImg.Width, IconSkImg.Height);

  // Set Offset based on Position Property
  case FSmallPicPosition of
    spTopLeft:
      IconRect.Offset(BaseRect.Left + Margin, BaseRect.Top + Margin);
    spTopRight:
      IconRect.Offset(BaseRect.Right - Margin - IconRect.Width, BaseRect.Top + Margin);
    spBottomLeft:
      IconRect.Offset(BaseRect.Left + Margin, BaseRect.Bottom - Margin - IconRect.Height);
    spBottomRight:
      IconRect.Offset(BaseRect.Right - Margin - IconRect.Width, BaseRect.Bottom - Margin - IconRect.Height);
  end;

  // Draw
  ACanvas.DrawImageRect(IconSkImg, IconRect, TSkSamplingOptions.High, Paint);
end;

procedure TSkFlowmotion.GenerateNeuralLinks;
var
  i, j: Integer;
  LLink: uSkFlowEffects.TNeuralLink;
  ItemA, ItemB: TImageItem;
  CenterA, CenterB: TPointF;
  GroupColor: TAlphaColor;

  function GetSimpleColor(const AText: string): TAlphaColor;
  var
    CharCode: Integer;
  begin
    // 1. Get the ASCII code of the LAST character of the text
    // (This gives us a number between 0 and 255)
    if Length(AText) > 0 then
      CharCode := Ord(AText[Length(AText)])
    else
      CharCode := 0;

    // 2. Use that number to pick a color from a fixed list
    // We use "Mod" (remainder) to cycle through the list
    case (CharCode mod 8) of // 8 distinct colors
      0:
        Result := TAlphaColors.Red;
      1:
        Result := TAlphaColors.Lime;
      2:
        Result := TAlphaColors.Blue;
      3:
        Result := TAlphaColors.Yellow;
      4:
        Result := TAlphaColors.Cyan;
      5:
        Result := TAlphaColors.Magenta;
      6:
        Result := TAlphaColors.Orange;
      7:
        Result := TAlphaColors.Violet;
    else
      Result := TAlphaColors.White;
    end;
  end;

begin
  if FNeuralLinks = nil then
    FNeuralLinks := TList<uSkFlowEffects.TNeuralLink>.Create;

  // --- START CRITICAL SECTION ---
  // Prevent DrawNeuralLinks from reading while we modify the list
  uSkFlowEffects.GNeuralLinksLock.Enter;
  try
    FNeuralLinks.Clear; // Safe to clear now

    if FImages.Count < 2 then
      Exit;

    for i := 0 to FImages.Count - 2 do
    begin
      ItemA := TImageItem(FImages[i]);

      if (ItemA = nil) or (not ItemA.Visible) or (ItemA.InfoText = '') then
        Continue;

      GroupColor := GetSimpleColor(ItemA.InfoText);

      for j := i + 1 to FImages.Count - 1 do
      begin
        ItemB := TImageItem(FImages[j]);

        if (ItemB = nil) or (not ItemB.Visible) or (ItemB.InfoText = '') then
          Continue;

        if SameText(ItemA.InfoText, ItemB.InfoText) then
        begin
          if (ItemA.CurrentRect.Right > ItemA.CurrentRect.Left) then
            CenterA := ItemA.CurrentRect.CenterPoint
          else
            CenterA := ItemA.TargetRect.CenterPoint;

          if (ItemB.CurrentRect.Right > ItemB.CurrentRect.Left) then
            CenterB := ItemB.CurrentRect.CenterPoint
          else
            CenterB := ItemB.TargetRect.CenterPoint;

          LLink.StartX := CenterA.X;
          LLink.StartY := CenterA.Y;
          LLink.EndX := CenterB.X;
          LLink.EndY := CenterB.Y;
          LLink.Alpha := 1.0;
          LLink.LineColor := GroupColor;

          FNeuralLinks.Add(LLink);
        end;
      end;
    end;
  finally
    // --- END CRITICAL SECTION ---
    uSkFlowEffects.GNeuralLinksLock.Leave;
  end;
end;

procedure TSkFlowmotion.DrawBackgroundEffects(const ACanvas: ISkCanvas; const ADest: TRectF; const Paint: ISkPaint);
var
  LNeuralFont: ISkFont;
  LTypeface: ISkTypeface;
begin
  case FBackgroundEffect of
    uSkFlowEffects.beFade:
      begin
        if Assigned(FScaledBgSkImage) then
          ACanvas.DrawImageRect(FScaledBgSkImage, RectF(0, 0, self.Width, self.Height), TSkSamplingOptions.High, Paint);
      end;
           {
    uSkFlowEffects.beFade:
      begin
        if (not assigned(FBackgroundSkImage)) and assigned(FBackgroundNEWSkImage) then
          ACanvas.DrawImageRect(FBackgroundNEWSkImage, RectF(0, 0, self.Width, self.Height), TSkSamplingOptions.High, Paint)
        else if assigned(FBackgroundSkImage) then
        begin
          // Calculate the fade
          FBackgroundFadestage := uSkFlowEffects.DrawFadeBackground(ACanvas, FBackgroundSkImage, FBackgroundNEWSkImage, FBackgroundColor, FBackgroundFadestage, ADest, Paint, Self);

          // If fade is done, swap the images permanently
          if FBackgroundFadestage >= uSkFlowEffects.MAX_BG_FADE_STEPS then
          begin
            FBackgroundSkImage := FBackgroundNEWSkImage; // The New image becomes the Current
            FBackgroundNEWSkImage := nil;               // Clear the temp reference
          end;
        end;
      end;        }

    uSkFlowEffects.beHolographic:
      begin
        uSkFlowEffects.DrawHolographicBackground(ACanvas, ADest, Paint, FScaledBgSkImage, FGridOffsetY, FAnimatedBackground);
      end;

    uSkFlowEffects.beRealMatrix:
      begin
        // 1. Draw static background image (Always visible)
        if Assigned(FScaledBgSkImage) then
        begin
          Paint.Style := TSkPaintStyle.Fill;
          Paint.ImageFilter := nil;
          Paint.Alpha := 255;
          ACanvas.DrawImageRect(FScaledBgSkImage, ADest, TSkSamplingOptions.High, Paint);
        end;

        // 2. Draw Matrix Rain ONLY if AnimatedBackground is TRUE
        if FAnimatedBackground then
        begin
          // Draw Matrix on top
          uSkFlowEffects.DrawMatrixBackground(ACanvas, FMatrixCols, FMatrixFont, FMatrixColor, FMatrixHeadColor, FMatrixFontSize, FMatrixSpeed, Height, FAnimatedBackground);
        end;
      end;

    uSkFlowEffects.beNeuralLinks:
      begin
        // 1. Draw Background Image
        if Assigned(FScaledBgSkImage) then
        begin
          Paint.Style := TSkPaintStyle.Fill;
          Paint.ImageFilter := nil;
          Paint.Alpha := 255;
          ACanvas.DrawImageRect(FScaledBgSkImage, ADest, TSkSamplingOptions.High, Paint);
        end;

        // 2. Draw Neural Links (if enabled)
        if FAnimatedBackground and (FNeuralLinks <> nil) then
        begin
          // Create Font for the text labels
          LTypeface := TSkTypeface.MakeFromName(FNeuralFont.Family, TSkFontStyle.Bold);
          LNeuralFont := TSkFont.Create(LTypeface, 14.0);

          // Call the function with parameters in the correct order
          uSkFlowEffects.DrawNeuralLinks(ACanvas, TPointF.Create(Width / 2, Height / 2), FNeuralLinks, LNeuralFont, FNeuralLinksMaxWidth);
        end;
      end;

  end;
end;

procedure TSkFlowmotion.DrawImageWithEffect(const ACanvas: ISkCanvas; const ImageItem: TImageitem; const DstRect: TRectF; const BasePaint: ISkPaint);
var
  LPaint, LayerPaint: ISkPaint;
  ShadowFilter: ISkImageFilter;
  LayerBounds: TRectF;
  RR: ISkRoundRect;
  ShadowDx, ShadowDy, ShadowRad: Single;
  BaseOffset: Single;
  ImageToDraw: ISkImage;
  HighQualityOpts: TSkSamplingOptions;
begin
  LPaint := TSkPaint.Create;
  LPaint.AntiAlias := True;

  // ==========================================================
  // SMART SOURCE SELECTION
  // ==========================================================
  // 1. If we have a Snapshot (Grid Image) and we are NOT in Fullscreen Zoom
  //    -> Use the Snapshot (Fastest)
  // 2. Else
  //    -> Use the Original SkImage (Required for Zoom/Animations)

  if Assigned(ImageItem.FGridSnapshot) and (not FIsZoomedToFill) then
    ImageToDraw := ImageItem.FGridSnapshot
  else
    ImageToDraw := ImageItem.SkImage;

  // ---------------------------------------------------------
  // 1. PREPARE LAYER (Required for clipping effects cleanly)
  // ---------------------------------------------------------
  LayerPaint := TSkPaint.Create;
  LayerPaint.Color := TAlphaColors.White;
  LayerPaint.Alpha := Round((FAlphaStatic / 255) * ImageItem.Alpha);

  LayerBounds := DstRect;
  LayerBounds.Inflate(25, 25);

  ACanvas.SaveLayer(LayerBounds, LayerPaint);

   // ---------------------------------------------------------
  // 2. PREPARE FILTER (Shadow/Glow/Ambient)
  // ---------------------------------------------------------

  // === DYNAMIC SCALING ===
  var ZoomFactor: Single;
  ZoomFactor := ImageItem.FHotZoom;

  // === CALCULATE ROTATED SHADOW OFFSET ===
  // To keep the light source static (e.g., Top-Left of screen) while
  // the image rotates, we must rotate the shadow offset in the opposite
  // direction of the image's rotation.
  BaseOffset := 5.0; // Standard offset (SHADOW_OFFSET_X)

  if ImageItem.ActualRotation <> 0 then
  begin
    // -ActualRotation ensures we rotate the vector opposite to image rotation
    ShadowRad := -ImageItem.ActualRotation * (PI / 180);
    ShadowDx := (BaseOffset * Cos(ShadowRad)) - (BaseOffset * Sin(ShadowRad));
    ShadowDy := (BaseOffset * Sin(ShadowRad)) + (BaseOffset * Cos(ShadowRad));
  end
  else
  begin
    ShadowDx := BaseOffset;
    ShadowDy := BaseOffset;
  end;

  // Apply Zoom factor to the rotated offset
  ShadowDx := ShadowDx * ZoomFactor;
  ShadowDy := ShadowDy * ZoomFactor;
  // === END ROTATED SHADOW CALCULATION ===

  case FSurfaceEffect of
    sueShadow:
      begin
        // USE CALCULATED ShadowDx/ShadowDy INSTEAD OF STATIC 5.0
        ShadowFilter := TSkImageFilter.MakeDropShadow(ShadowDx, ShadowDy, 10.0 * ZoomFactor, // SigmaX (Blur Radius)
          10.0 * ZoomFactor, // SigmaY (Blur Radius)
          TAlphaColors.Black, nil);

        LPaint.ImageFilter := ShadowFilter;
        LPaint.Style := TSkPaintStyle.Fill;
        LPaint.Color := TAlphaColors.Black;
        LPaint.Alpha := FAlphaStatic;
      end;

    sueGlow:
      begin
        ShadowFilter := TSkImageFilter.MakeDropShadow(ShadowDx, ShadowDy, 10.0 * ZoomFactor, 10.0 * ZoomFactor, FGlowColor, nil);

        LPaint.ImageFilter := ShadowFilter;
        LPaint.Style := TSkPaintStyle.Fill;
        LPaint.Color := FGlowColor;
        LPaint.Alpha := FAlphaStatic;
      end;

    sueAmbient:
      begin
        ShadowFilter := TSkImageFilter.MakeDropShadow(ShadowDx, ShadowDy, 10.0 * ZoomFactor, 10.0 * ZoomFactor, ImageItem.DominantColor, nil);

        LPaint.ImageFilter := ShadowFilter;
        LPaint.Style := TSkPaintStyle.Fill;
        LPaint.Color := ImageItem.DominantColor;
        LPaint.Alpha := FAlphaStatic;
      end;

    sueNone:
      begin
        LPaint.ImageFilter := nil;
        LPaint.Style := TSkPaintStyle.Fill;
        LPaint.Color := TAlphaColors.Black;
        LPaint.Alpha := FAlphaStatic;
      end;
  end;

  // ---------------------------------------------------------
  // 3. DRAW SHAPE (This creates the effect OUTSIDE)
  // ---------------------------------------------------------
  if FRoundEdges > 0 then
  begin
    RR := TSkRoundRect.Create(DstRect, FRoundEdges, FRoundEdges);
    // Only draw the shape if we have an effect, otherwise it's invisible/black
    if FSurfaceEffect <> sueNone then
      ACanvas.DrawRoundRect(RR, LPaint);

    // Clip to the rounded rect so image stays inside
    ACanvas.ClipRoundRect(RR, TSkClipOp.Intersect, True);
  end
  else
  begin
    // Square Logic
    if FSurfaceEffect <> sueNone then
      ACanvas.DrawRect(DstRect, LPaint);

    // Clip to the square rect
    ACanvas.ClipRect(DstRect, TSkClipOp.Intersect, True);
  end;

  // ---------------------------------------------------------
  // 4. DRAW IMAGE
  // ---------------------------------------------------------
  LPaint.ImageFilter := nil;
  LPaint.Style := TSkPaintStyle.Fill;
  LPaint.Alpha := FAlphaStatic;

  if FMitchellQuality then
  begin
    HighQualityOpts.UseCubic := True;
    HighQualityOpts := TSkSamplingOptions.High;
    HighQualityOpts.Cubic := TSkCubicResampler.Mitchell; // Super sharp
  end
  else
  begin
    HighQualityOpts.UseCubic := False;
    HighQualityOpts := TSkSamplingOptions.Medium;
  end;

  ACanvas.DrawImageRect(ImageToDraw, DstRect, HighQualityOpts, LPaint);

  ACanvas.Restore;
end;

procedure TSkFlowmotion.Draw(const ACanvas: ISkCanvas; const ADest: TRectF; const AOpacity: Single);
var
  HandleSize, Margin, i: Integer;
  MaxLineWidth: Single;
  ImageItem: TImageItem;
  Paint: ISkPaint;
  ShadowFilter: ISkImageFilter;
  CenterX, CenterY: Single;
  HandleRect, LGridRect, VisualRect: TRectF;
  ShadowRad, ShadowDx, ShadowDy: Single;
  // Z-Ordering Lists
  StaticImages: TList;
  AnimatingImages: TList;
  EnteringImages: TList;
  CurrentItem: TImageItem;
  HighQualityOpts: TSkSamplingOptions;
  ActiveStreamImage: ISkImage;
  StreamSamplingOpts: TSkSamplingOptions;
const
  SHADOW_OFFSET_X = 8.0;
  SHADOW_OFFSET_Y = 8.0;
  // --------------------------------------------------------------
  // Renders Caption with Word Wrapping & Alpha Background
  // --------------------------------------------------------------
  // Renders Caption with Word Wrapping & Alpha Background
  // Uses "Text Baking" for Selected/Hot items to prevent jitter during zoom/breath animations.

  procedure DrawCaption(Item: TImageItem; const DrawRect: TRectF);
  var
    Lines: TStringList;
    MaxCaptionWidth, MaxCaptionHeight, LineWidth, LineHeight: Single;
    CurrentLine, Word: string;
    i, WordStart, WordEnd: Integer;
    ActualLinesToShow, MaxLinesToShow: Integer;
    TextRect, LineRect: TRectF;
    InflatedDrawRect: TRectF;
    CapTop, DrawX, DrawY: Single;
    SkFont: ISkFont;
    SkStyle: TSkFontStyle;
    SnapshotInfo: TSkImageInfo;
    TextSurface: ISkSurface;
    TextSnapshot: ISkImage;
    CurrentHash: Cardinal;
    TextW, TextH: Single;
    // Helper for simple hashing

    function CalcHash(const AStr: string; W, H: Integer): Cardinal;
    var
      i: Integer;
      Len: Integer;
    begin
      Result := (W * 31) + H;
      Len := Length(AStr);

      if Len > 0 then
      begin
        for i := 1 to Len do
          Result := Result + (Ord(AStr[i]) * 17) + i;
      end;
    end;

  begin
    if not FShowCaptions or (Item.Caption = '') then
      Exit;
    if FCaptionOnHoverOnly and (Item <> FHotItem) and (Item <> FSelectedImage) then
      Exit;

    Lines := nil;
    TextSurface := nil;
    TextSnapshot := nil;
    SkFont := nil;

    try
      // 1. Setup SkFont (No TBitmap!)
      SkStyle := TSkFontStyle.Normal;
      if TFontStyle.fsBold in FCaptionFont.Style then
        SkStyle := TSkFontStyle.Bold;
      if TFontStyle.fsItalic in FCaptionFont.Style then
        SkStyle := TSkFontStyle.Italic;
      SkFont := TSkFont.Create(TSkTypeface.MakeFromName(FCaptionFont.Family, SkStyle), FCaptionFont.Size);

      // Measure a generic char for height
      LineHeight := SkFont.MeasureText('Wg', Paint);

      MaxCaptionHeight := Trunc(LineHeight * 1.4) + 12;
      MaxCaptionWidth := Trunc(DrawRect.Right - DrawRect.Left) - 30;
      if MaxCaptionWidth < 30 then
        MaxCaptionWidth := 40;

      // 2. Word Wrapping Logic (Pure Delphi + Skia Measure)
      Lines := TStringList.Create;
      CurrentLine := '';
      i := 1;

      while i <= Length(Item.Caption) do
      begin
        while (i <= Length(Item.Caption)) and (Item.Caption[i] = ' ') do
          Inc(i);
        if i > Length(Item.Caption) then
          Break;

        WordStart := i;
        while (i <= Length(Item.Caption)) and (Item.Caption[i] <> ' ') do
          Inc(i);
        WordEnd := i - 1;
        Word := Copy(Item.Caption, WordStart, WordEnd - WordStart + 1);

        // Measure potential width using Skia
        if CurrentLine = '' then
          LineWidth := SkFont.MeasureText(Word, Paint)
        else
          LineWidth := SkFont.MeasureText(CurrentLine + ' ' + Word, Paint);

        if LineWidth > MaxCaptionWidth then
        begin
          if CurrentLine <> '' then
            Lines.Add(CurrentLine);
          CurrentLine := Word;
        end
        else
        begin
          if CurrentLine = '' then
            CurrentLine := Word
          else
            CurrentLine := CurrentLine + ' ' + Word;
        end;
      end;
      if CurrentLine <> '' then
        Lines.Add(CurrentLine);

      // 3. Geometry Calculation
      MaxLinesToShow := 2;
      ActualLinesToShow := Min(MaxLinesToShow, Lines.Count);
      if Lines.Count > MaxLinesToShow then
        MaxCaptionHeight := MaxCaptionHeight
      else
        MaxCaptionHeight := Lines.Count * LineHeight + 12;

      InflatedDrawRect := DrawRect;
      if (InflatedDrawRect.Bottom - InflatedDrawRect.Top) < MaxCaptionHeight + FCaptionOffsetY then
      begin
        CapTop := InflatedDrawRect.Bottom - MaxCaptionHeight - FCaptionOffsetY;
        if CapTop < 0 then
          CapTop := 0;
        TextRect.Top := CapTop;
        TextRect.Bottom := TextRect.Top + MaxCaptionHeight;
        TextRect.Left := InflatedDrawRect.Left;
        TextRect.Right := InflatedDrawRect.Right;
      end
      else
      begin
        TextRect.Top := InflatedDrawRect.Bottom - MaxCaptionHeight - FCaptionOffsetY;
        TextRect.Bottom := TextRect.Top + MaxCaptionHeight;
        TextRect.Left := InflatedDrawRect.Left;
        TextRect.Right := InflatedDrawRect.Right;
      end;

      MaxLineWidth := 0;
      for i := 0 to ActualLinesToShow - 1 do
      begin
        LineWidth := SkFont.MeasureText(Lines[i], Paint);
        if LineWidth > MaxLineWidth then
          MaxLineWidth := LineWidth;
      end;

      TextRect.Left := TextRect.Left + ((TextRect.Right - TextRect.Left) - (MaxLineWidth + 24)) / 2.0;
      TextRect.Right := TextRect.Left + (MaxLineWidth + 24);

         // --- OPTIMIZATION: CHECK CACHE ---
      CurrentHash := CalcHash(Item.Caption, Round(TextRect.Width), Round(TextRect.Height));

      // 1. ALWAYS DRAW THE BACKGROUND (Even if cached)
      Paint.Style := TSkPaintStyle.Fill;
      if Item.IsSelected then
        Paint.Color := (FSelectedCaptionBackground and $00FFFFFF) or (FCaptionAlpha shl 24)
      else
        Paint.Color := (FCaptionBackground and $00FFFFFF) or (FCaptionAlpha shl 24);
      Paint.AlphaF := 1.0;
      Paint.AntiAlias := True;
      Paint.Alpha := FCaptionAlpha;
      Paint.ImageFilter := nil;
      ACanvas.DrawRoundRect(TextRect, 4.0, 4.0, Paint);

      // 2. CHECK TEXT CACHE
      if Assigned(Item.FCachedTextSnapshot) and (Item.FCachedTextHash = CurrentHash) then
      begin
        // Fast Path: Set correct Text Color and draw the cached snapshot
        Paint.Style := TSkPaintStyle.Fill;
        Paint.AlphaF := 1.0;
        if Item.IsSelected then
          Paint.Color := FSelectedCaptionColor
        else
          Paint.Color := FCaptionColor;

        ACanvas.DrawImageRect(Item.FCachedTextSnapshot, TextRect, TSkSamplingOptions.High, Paint);
        Exit;
      end;

      // 3. SLOW PATH (BAKE NEW TEXT)
      // Create Text Surface
      SnapshotInfo := TSkImageInfo.Create(Round(TextRect.Width), Round(TextRect.Height), TSkColorType.RGBA8888, TSkAlphaType.Premul);
      TextSurface := TSkSurface.MakeRaster(SnapshotInfo);
      TextSurface.Canvas.Clear(TAlphaColors.Null);

      // Draw Text to Surface
      Paint.Style := TSkPaintStyle.Fill;
      Paint.AlphaF := 1.0;
      if Item.IsSelected then
        Paint.Color := FSelectedCaptionColor
      else
        Paint.Color := FCaptionColor;

      for i := 0 to ActualLinesToShow - 1 do
      begin
        var SkiaLineW: Single;
        SkiaLineW := SkFont.MeasureText(Lines[i], Paint);
        DrawX := (TextRect.Left + 12) + ((TextRect.Right - TextRect.Left - 24) - SkiaLineW) / 2.0;
        DrawY := (TextRect.Top + 6 + (i * LineHeight)) + LineHeight - (LineHeight * 0.25);
        // IMPORTANT: Draw relative to Surface (0,0)
        TextSurface.Canvas.DrawSimpleText(Lines[i], DrawX - TextRect.Left, DrawY - TextRect.Top, SkFont, Paint);
      end;

      // 4. Snapshot & Cache
      Item.FCachedTextSnapshot := TextSurface.MakeImageSnapshot;
      Item.FCachedTextHash := CurrentHash;

      // 5. Draw to Main Canvas
      ACanvas.DrawImageRect(Item.FCachedTextSnapshot, TextRect, TSkSamplingOptions.High, Paint);

    finally
      Lines.Free;
      // Skia interfaces are reference counted, no need to manually free SkFont/Surface usually,
      // but setting to nil helps clarity.
      SkFont := nil;
      TextSurface := nil;
      TextSnapshot := nil;
    end;
  end;
  // Core Drawing Logic for an item (Returns Visual Rect for hit checks)

  function ProcessItem(Item: TImageItem; UseGlow: Boolean): TRectF;
  var
    VisRect: TRectF;
    Cx, Cy: Single;
    ImageAlpha: Byte;
    IsEntering: Boolean; // VCL Logic for "Entering"
  begin
    Result := TRectF.Create(0, 0, 0, 0);
    if not Item.Visible then
      Exit;
    if not Assigned(Item.SkImage) then
      Exit;

    // ==========================================================
    // Use GetVisualRect correctly for Wall Sliding
    // ==========================================================
    VisRect := GetVisualRect(Item);

    ACanvas.Save;

    // Handle Rotation
    var DrawAngle: Single;
    DrawAngle := Item.ActualRotation;
    if FBreathingEnabled and FBreathRotationEnabled and (Item = FSelectedImage) and (Abs(DrawAngle) > 0.1) then
    begin
      DrawAngle := DrawAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);
    end;
    if DrawAngle <> 0 then
    begin
      // Calculate Center for Rotation based on the ALREADY CORRECTED VisualRect
      Cx := (VisRect.Left + VisRect.Right) / 2;
      Cy := (VisRect.Top + VisRect.Bottom) / 2;
      ACanvas.Translate(Cx, Cy);
      ACanvas.Rotate(DrawAngle);
      ACanvas.Translate(-Cx, -Cy);
    end;

    // Determine Alpha
    // === DO NOT USE "ANIMATING" FOR ALPHA SELECTION ===
    // We only differentiate between Selected and Normal (Static).
    // If item is moving (Layout change) but not Hot/Selected,
    // it should retain its Static Alpha (e.g., 220),
    // not jump to Hot Alpha (255).
    // Item.Alpha handles the fading (0 -> Static).
    // We multiply Item.Alpha by the Base Alpha (Static/Hot/Selected).

    if Item = FSelectedImage then
      ImageAlpha := Round((FAlphaHotSelected / 255) * Item.Alpha)
    else if (Item = FHotItem) then
      ImageAlpha := Round((FAlphaHotPhase / 255) * Item.Alpha)
    else
      ImageAlpha := Round((FAlphaStatic / 255) * Item.Alpha);

    Paint.ImageFilter := nil;
    Paint.AntiAlias := True;
    Paint.Style := TSkPaintStyle.Fill;
    Paint.Alpha := ImageAlpha;

    // Draw Image (Always draw image + shadow)
    DrawImageWithEffect(ACanvas, Item, VisRect, Paint);


    // ==========================================================
    // === GLITCH ===
    // ==========================================================
  {  if (Item.FGlitchIntensity > 0.05) then
    begin
      // Determine High Quality settings again (copied from ProcessItem logic)
      var LocalHQOpts: TSkSamplingOptions;
      if FMitchellQuality then
      begin
        LocalHQOpts.UseCubic := True;
        LocalHQOpts.Cubic := TSkCubicResampler.Mitchell;
      end
      else
      begin
        LocalHQOpts.UseCubic := False;
      end;
      // Call the effect
      uSkFlowEffects.DrawCyberpunkGlitch(ACanvas, Item.FSkImage, VisRect, Item.FGlitchIntensity, LocalHQOpts);
    end;      }

    // === DRAW EXTRAS (Borders / Tech Brackets / SmallPic / Caption) ===
    // ===========================================================

    // <--- CHECK IF ENTERING --->
    // A new image is "entering" (flying in) if:
    // Not hovered AND Not Selected AND Animation Progress < 99%
    // AND HotZoom < 99% AND Not actively hot-tracking (HotZoom vs Target)
    IsEntering := (Item <> FHotItem) and (Item.AnimationProgress < 0.99) and (Item.FHotZoom < 0.99) and (Item <> FSelectedImage) and (not (Abs(Item.FHotZoom - Item.FHotZoomTarget) > HOT_ZOOM_EPSILON));

    // ONLY DRAW THESE IF NOT ENTERING/CLEARING
    if (not IsEntering) and (not FIsClearing) then
    begin
      // 1. CHECK STATE: NORMAL OR (HOT / SELECTED)
      if not ((Item = FHotItem) or Item.IsSelected) then
      begin
        // === NORMAL IMAGE: Subtle Border ===
        Paint.Style := TSkPaintStyle.Stroke;
        Paint.Color := FItemBorderColor;
        Paint.Alpha := FAlphaStatic;
        Paint.StrokeWidth := 1;
        Paint.ImageFilter := nil;

        if FRoundEdges > 0 then
          ACanvas.DrawRoundRect(VisRect, FRoundEdges, FRoundEdges, Paint)
        else
          ACanvas.DrawRect(VisRect, Paint);
      end
      else
      begin
        // === HOT OR SELECTED IMAGE ===
        Paint.Style := TSkPaintStyle.Stroke;
        Paint.Color := TAlphaColor(FHotTrackColor);
        Paint.ImageFilter := nil;
        Paint.AntiAlias := True;
        Paint.Alpha := ImageAlpha;

        Paint.StrokeWidth := FHotTrackWidth;

        case FPictureBorderType of
          btTech:
            uSkFlowEffects.DrawTechBrackets(ACanvas, VisRect, Paint, FTechBracketWidth, ImageAlpha, Item.IsSelected, FGlowColor, FHotTrackColor, FGlowWidth, FHotTrackWidth);
          btFull:
            begin
              if FRoundEdges > 0 then
                ACanvas.DrawRoundRect(VisRect, FRoundEdges, FRoundEdges, Paint)
              else
                ACanvas.DrawRect(VisRect, Paint);
            end;
        end;
      end;

      // Draw InfoIndicator
      if ShowInfoIndicatoralways then
        DrawInfoIndicator(ACanvas, VisRect, Item);

      // Draw Caption
      DrawCaption(Item, VisRect);

      // Draw SmallPic
      DrawSmallPicOverlay(Item, VisRect, ACanvas, Paint);

    end;
    // === END OF ENTERING CHECK ===

    ACanvas.Restore;
    Result := VisRect;
  end;

begin
  // =========================================================================
  // 0. PREPARE BUCKETS FOR Z-ORDERING
  // =========================================================================

  StaticImages := TList.Create;
  GlobalSortHotItem := FHotItem;
  GlobalSortSelectedItem := FSelectedImage;
  AnimatingImages := TList.Create;
  EnteringImages := TList.Create;
  Paint := TSkPaint.Create;
  Paint.AntiAlias := True;
  try
   // =========================================================================
  // 1. BACKGROUND
  // =========================================================================

  // 1. Always clear to solid base color first
  // Except when we send to layered
    if FBackgroundEffect = uSkFlowEffects.beTransparent then
      ACanvas.Clear(TAlphaColors.Null)
    else
      ACanvas.Clear(FBackgroundColor);

  // 2. Draw Effects (Images/Animations/Matrix)
  // We pass the Paint object we just created to reuse it
    DrawBackgroundEffects(ACanvas, ADest, Paint);
     // <--- DRAW FALLING SMALL PICS --->
   //uSkFlowEffects.DrawSmallPicParticles(ACanvas, FSmallPicParticles, SmallPicDrawCallback);

    // =========================================================================
    // 2. SORT IMAGES INTO Z-ORDER BUCKETS (SAFE LOOP VERSION)
    // =========================================================================
    // SAFE LOOP: Use local reference to FImages
    var DrawList: TList;
    DrawList := nil;
    try
      if Assigned(FImages) then
        DrawList := FImages;

      if (DrawList <> nil) and (DrawList.Count > 0) then
      begin
        for i := 0 to DrawList.Count - 1 do
        begin
          ImageItem := TImageItem(DrawList[i]);

          // ==========================================================
          // SAFETY CHECKS (Matching GetImageAtPoint)
          // ==========================================================

          // 1. Check for Nil (Prevents AV if list item is invalid)
          if not Assigned(ImageItem) then
            Continue;

          // 2. Check Visibility & Selected Status
          // Skip invisible items, and skip Selected item (drawn separately in step 6).
          if not ImageItem.Visible or (ImageItem = FSelectedImage) then
            Continue;

          // 3. Special check for FWasSelectedItem to handle un-zooming transitions
          if Assigned(FWasSelectedItem) and (ImageItem = FWasSelectedItem) and (FSelectedImage = nil) and ((FWasSelectedItem.ZoomProgress > 0.000) or (FWasSelectedItem.Animating)) then
            Continue; // handled in step 7.5

          // ==========================================================

          // Is it an entering (flying in) image?
          if (ImageItem.AnimationProgress < 0.99) and (ImageItem.FHotZoom < 0.99) then
          begin
            EnteringImages.Add(ImageItem);
            ImageItem.Animating := True;
          end
          // Is it an animating or hot-zoomed image?
          else if ImageItem.Animating or (Abs(ImageItem.FHotZoom - ImageItem.FHotZoomTarget) > HOT_ZOOM_EPSILON) then
          begin
            AnimatingImages.Add(ImageItem);
          end
          else
          begin
            StaticImages.Add(ImageItem);
          end;
        end;
      end;
    finally
      // Clean up local reference
    end;

  // =========================================================================
  // 2. DRAW LASER REPLICATOR BEAMS
  // =========================================================================
    if Assigned(AnimatingImages) then
    begin
      for i := 0 to AnimatingImages.Count - 1 do
      begin
        ImageItem := TImageItem(AnimatingImages[i]);
      // Check if this specific item is entering via Laser
        if (ImageItem <> nil) and ImageItem.Visible and (ImageItem.Direction = iesReplicatorLaser) and (ImageItem.AnimationProgress < 1.0) and (not ImageItem.FEntryCompleted) then
        begin
          var ScanY: Single;
          var ImgLeft, ImgRight, ImgTop: Single;
          ImgLeft := ImageItem.TargetRect.Left;
          ImgRight := ImageItem.TargetRect.Right;
          ImgTop := ImageItem.TargetRect.Top;
        // Calculate current Scan Position (Y)
          ScanY := ImgTop + (ImageItem.TargetRect.Bottom - ImgTop) * ImageItem.AnimationProgress;
        // --- Draw the SCANNER BAR (The Printer Head) ---
          var LaserPaint: ISkPaint;
          LaserPaint := TSkPaint.Create;
          LaserPaint.Style := TSkPaintStyle.Stroke;
          LaserPaint.Color := TAlphaColors.Lime; // Green Laser
          LaserPaint.StrokeWidth := 2.0;
          LaserPaint.Alpha := 255;
        // Draw horizontal line across the FULL width of the image
          ACanvas.DrawLine(TPointF.Create(ImgLeft, ScanY), TPointF.Create(ImgRight, ScanY), LaserPaint);
        // --- Draw the GLOW (The "Heat" of the laser) ---
          LaserPaint.StrokeWidth := 15.0; // Thicker blur
          LaserPaint.Color := TAlphaColors.Lime;
          LaserPaint.ImageFilter := TSkImageFilter.MakeBlur(5.0, 5.0, nil, TSkTileMode.Clamp);
          ACanvas.DrawLine(TPointF.Create(ImgLeft, ScanY), TPointF.Create(ImgRight, ScanY), LaserPaint);
        // --- Draw the BURNING WHITE EDGE (The Cutter) ---
          LaserPaint.StrokeWidth := 2.0;
          LaserPaint.Color := TAlphaColors.White;
          LaserPaint.ImageFilter := nil; // Sharp
          ACanvas.DrawLine(TPointF.Create(ImgLeft, ScanY), TPointF.Create(ImgRight, ScanY), LaserPaint);

          if (ImageItem.AnimationProgress = 0.99) then
          begin
            ImageItem.AnimationProgress := 1.0;
            ImageItem.FHotZoom := 1.0;
          end;
        end;
      end;
    end;


    // Sort the static list for Z-ordering
    if StaticImages.Count > 0 then
      StaticImages.Sort(@CompareZOrder);

    // =========================================================================
    // 3. DRAW STATIC IMAGES (Back layer)
    // =========================================================================
    for i := 0 to StaticImages.Count - 1 do
    begin
      ProcessItem(TImageItem(StaticImages[i]), False);
    end;

    // =========================================================================
    // 4. DRAW ANIMATING / HOT-ZOOMED IMAGES (Middle layer)
    // Sorted by Zoom (Highest = On Top) to prevent flicker
    // =========================================================================
    if AnimatingImages.Count > 0 then
    begin
      AnimatingImages.Sort(@CompareZOrder);
      for i := 0 to AnimatingImages.Count - 1 do
      begin
        CurrentItem := TImageItem(AnimatingImages[i]);
        if CurrentItem = FSelectedImage then
          Continue;
        ProcessItem(CurrentItem, True);
      end;
    end;

    // =========================================================================
    // 5. DRAW HOT ITEM (Top of Animating)
    // =========================================================================
    if (FHotItem <> nil) and (FHotItem <> FSelectedImage) then
    begin
      ProcessItem(FHotItem, True);
    end;

    // =========================================================================
    // 6. DRAW SELECTED IMAGE (Absolute Top)
    // =========================================================================
    if Assigned(FSelectedImage) and FSelectedImage.Visible then
    begin
      ImageItem := FSelectedImage;

      // =================================================================
      // STREAM: Determine which buffer is currently active (Front Buffer)
      // =================================================================
      if FUsingImageA then
        ActiveStreamImage := FExternalImage_A
      else
        ActiveStreamImage := FExternalImage_B;

      VisualRect := GetVisualRect(ImageItem);
      var SelZoom: Single;
      SelZoom := ImageItem.FHotZoom;

      // === SHADOW SCALING ===
      var ShadowMultiplier: Single;
      if FBreathingEnabled then
        ShadowMultiplier := 2.0  // Significantly larger/softer shadow
      else
        ShadowMultiplier := 1.0; // Normal size

      // === OPTIMIZATION: CALCULATE ANGLE ONCE ===
      // We need the visual angle (ActualRotation + Wobble) for the shadow and the drawing.
      var SelDrawAngle: Single;
      SelDrawAngle := ImageItem.FActualRotation;
      if FBreathingEnabled and BreathRotationEnabled and (Abs(SelDrawAngle) > 0.1) then
        SelDrawAngle := SelDrawAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);

      // === CALCULATE SHADOW BASE ANGLE (Follows Image) ===
      // We use ActualRotation here. The shadow rotates WITH the card.
      // This gives the correct "Perspective" where the shadow is attached to the object.
      var ShadowBaseAngle: Single;
      ShadowBaseAngle := ImageItem.FActualRotation;

      ACanvas.Save;

      // === CALCULATE SHADOW OFFSET ===
      var MaxShadowOffset, MaxBlurRadius: Single;
      if ShadowBaseAngle <> 0 then
      begin
        ShadowRad := -ShadowBaseAngle * (PI / 180);
        ShadowDx := ((SHADOW_OFFSET_X * Cos(ShadowRad)) - (SHADOW_OFFSET_Y * Sin(ShadowRad))) * SelZoom * ShadowMultiplier;
        ShadowDy := ((SHADOW_OFFSET_X * Sin(ShadowRad)) + (SHADOW_OFFSET_Y * Cos(ShadowRad))) * SelZoom * ShadowMultiplier;

        // Pre-calculate max extent for LayerBounds
        MaxShadowOffset := Max(Abs(ShadowDx), Abs(ShadowDy));
      end
      else
      begin
        ShadowDx := SHADOW_OFFSET_X * SelZoom * ShadowMultiplier;
        ShadowDy := SHADOW_OFFSET_Y * SelZoom * ShadowMultiplier;
        MaxShadowOffset := Max(Abs(ShadowDx), Abs(ShadowDy));
      end;
      // === END SHADOW CALCULATION ===

      // === CALCULATE DYNAMIC LAYER BOUNDS ===
      // We ensure the layer buffer is big enough for the shadow + blur.
      // This prevents the shadow from being "cut" by the layer boundaries.
      MaxBlurRadius := 10.0 * SelZoom * ShadowMultiplier;
      var LayerBounds: TRectF := VisualRect;
      // Inflate by Max Offset + Max Blur + 10 (padding)
      LayerBounds.Inflate(MaxShadowOffset + MaxBlurRadius + 20, MaxShadowOffset + MaxBlurRadius + 20);

      // === CREATE SHADOW FILTER ===
      ShadowFilter := TSkImageFilter.MakeDropShadow(ShadowDx, ShadowDy, 10.0 * SelZoom * ShadowMultiplier, // Dynamic Blur Radius
        10.0 * SelZoom * ShadowMultiplier, TAlphaColors.Black, nil);

      // === ROTATE CANVAS FOR IMAGE (Uses SelDrawAngle for wobble) ===
      if SelDrawAngle <> 0 then
      begin
        CenterX := (VisualRect.Left + VisualRect.Right) / 2;
        CenterY := (VisualRect.Top + VisualRect.Bottom) / 2;
        ACanvas.Translate(CenterX, CenterY);
        ACanvas.Rotate(SelDrawAngle);
        ACanvas.Translate(-CenterX, -CenterY);
      end;

      //Set quality for selected
      if FMitchellQuality then
      begin
        HighQualityOpts.UseCubic := True;
        HighQualityOpts := TSkSamplingOptions.High;
        HighQualityOpts.Cubic := TSkCubicResampler.Mitchell; // Super sharp
      end
      else
      begin
        HighQualityOpts.UseCubic := False;
        HighQualityOpts := TSkSamplingOptions.Medium;
      end;

      if Assigned(ActiveStreamImage) then
      begin
        StreamSamplingOpts.UseCubic := False;
        StreamSamplingOpts := TSkSamplingOptions.Low; // Fast GPU Bilinear
      end
      else
      begin
    // Use standard settings for static images
        StreamSamplingOpts := HighQualityOpts;
      end;

      // === DRAW IMAGE & SHADOW ===
      if FRoundEdges > 0 then
      begin
        var LayerPaint: ISkPaint := TSkPaint.Create;
        LayerPaint.Color := TAlphaColors.White;
        LayerPaint.Alpha := FAlphaHotSelected;
        LayerPaint.AntiAlias := True;

        // Use the calculated LayerBounds here
        ACanvas.SaveLayer(LayerBounds, LayerPaint);

        Paint.ImageFilter := ShadowFilter;
        Paint.Style := TSkPaintStyle.Fill;
        Paint.Color := TAlphaColors.Black;
        Paint.Alpha := 255;

        var RR: ISkRoundRect := TSkRoundRect.Create(VisualRect, FRoundEdges, FRoundEdges);
        ACanvas.DrawRoundRect(RR, Paint);

        ACanvas.ClipRoundRect(RR, TSkClipOp.Intersect, True);
        Paint.ImageFilter := nil;
        Paint.Alpha := 255;
        if ImageItem.IsSelected and Assigned(ActiveStreamImage) then
          ACanvas.DrawImageRect(ActiveStreamImage, VisualRect, StreamSamplingOpts, Paint)
        else
          ACanvas.DrawImageRect(ImageItem.SkImage, VisualRect, HighQualityOpts, Paint);

        ACanvas.Restore;
      end
      else
      begin
        // Square images use standard LayerSave or direct draw
        // For square images with huge shadows, direct draw is safer unless clipping is needed
        // Let's use the SafeLayer logic for consistency
        var LayerPaint: ISkPaint := TSkPaint.Create;
        LayerPaint.Color := TAlphaColors.White;
        LayerPaint.Alpha := FAlphaHotSelected;
        LayerPaint.AntiAlias := True;

        ACanvas.SaveLayer(LayerBounds, LayerPaint);

        Paint.ImageFilter := ShadowFilter;
        Paint.AntiAlias := True;
        Paint.Style := TSkPaintStyle.Fill;
        Paint.Alpha := FAlphaHotSelected;
        if ImageItem.IsSelected and Assigned(ActiveStreamImage) then
          ACanvas.DrawImageRect(ActiveStreamImage, VisualRect, StreamSamplingOpts, Paint)
        else
          ACanvas.DrawImageRect(ImageItem.SkImage, VisualRect, HighQualityOpts, Paint);

        ACanvas.Restore;
      end;

      // === DRAW ROTATION HANDLE ===
      if (not FIsClearing) then
        if FRotationAllowed and (not FIsZoomedToFill) then
        begin
          Margin := FSmallpicMargin;
        //raise matching to round edges
          if FRoundEdges > 0 then
            Margin := Margin + Round(FRoundEdges * 0.7);
          HandleSize := FRotateHandleSize;

          case FRotateHandlePosition of
            spTopLeft:
              HandleRect := TRectF.Create(VisualRect.Left + Margin, VisualRect.Top + Margin, VisualRect.Left + Margin + HandleSize, VisualRect.Top + Margin + HandleSize);
            spTopRight:
              HandleRect := TRectF.Create(VisualRect.Right - Margin - HandleSize, VisualRect.Top + Margin, VisualRect.Right - Margin, VisualRect.Top + Margin + HandleSize);
            spBottomLeft:
              HandleRect := TRectF.Create(VisualRect.Left + Margin, VisualRect.Bottom - Margin - HandleSize, VisualRect.Left + Margin + HandleSize, VisualRect.Bottom - Margin);
            spBottomRight:
              HandleRect := TRectF.Create(VisualRect.Right - Margin - HandleSize, VisualRect.Bottom - Margin - HandleSize, VisualRect.Right - Margin, VisualRect.Bottom - Margin);
          end;

          Paint.Style := TSkPaintStyle.Stroke;
          Paint.StrokeWidth := 2.5;
          Paint.Color := TAlphaColors.Teal;
          Paint.ImageFilter := TSkImageFilter.MakeDropShadow(1, 1, 4.0, 4.0, TAlphaColors.Black, nil);

          Paint.Alpha := 1;
          ACanvas.DrawOval(TRectF.Create(HandleRect.Left, HandleRect.Top, HandleRect.Right, HandleRect.Bottom), Paint);

          Paint.StrokeWidth := 3;
          if FIsRotating then
            Paint.Color := FRotateDotDownColor
          else if FIsMouseOverHandle then
            Paint.Color := FRotateDotHotColor
          else
            Paint.Color := FRotateDotColor;
          Paint.ImageFilter := nil;
          ACanvas.DrawOval(TRectF.Create(HandleRect.Left + 2, HandleRect.Top + 2, HandleRect.Right - 2, HandleRect.Bottom - 2), Paint);
        end;

      if (not FIsClearing) then
      begin
      // Draw InfoIndicator (Uses VisualRect, SelDrawAngle calculated above)
        DrawInfoIndicator(ACanvas, VisualRect, FSelectedImage);

        DrawCaption(FSelectedImage, VisualRect);

        DrawSmallPicOverlay(FSelectedImage, VisualRect, ACanvas, Paint);
      end;

      // === CALCULATE HYBRID RECT FOR INFO PANEL ===
      // 1. Get Position from TargetRect (Grid Slot) -> Prevents "pop" to off-center
      // 2. Get Size from VisualRect (Zoomed Image) -> Prevents "tiny" panel while zooming
      var HybridInfoRect: TRectF;
      // If we are fully centered or fullscreen, just use the VisualRect directly
      if FIsZoomedToFill or (FSelectedImage.ZoomProgress > 0.98) then
        HybridInfoRect := VisualRect
      else
      begin
        // Calculate the offset of the Grid rect relative to the Zoomed Visual rect
        var OffsetX: Single := FSelectedImage.TargetRect.Left - VisualRect.Left;
        var OffsetY: Single := FSelectedImage.TargetRect.Top - VisualRect.Top;
        // Apply that offset to the Visual Rect
        // Result: A rect that is the SIZE of the zoomed image, but at the POSITION of the grid cell
        HybridInfoRect := TRectF.Create(VisualRect.Left + OffsetX, VisualRect.Top + OffsetY, VisualRect.Right + OffsetX, VisualRect.Bottom + OffsetY);
      end;
      // === CALCULATE HYBRID RECT FOR INFO PANEL ===
      // 1. Get Position from TargetRect (Grid Slot) -> Prevents "pop" to off-center
      // 2. Get Size from VisualRect (Zoomed Image) -> Prevents "tiny" panel while zooming
      // If we are fully centered or fullscreen, just use the VisualRect directly
      if FIsZoomedToFill or (FSelectedImage.ZoomProgress > 0.98) then
        HybridInfoRect := VisualRect
      else
      begin
        // Calculate the offset of the Grid rect relative to the Zoomed Visual rect
        var OffsetX: Single := FSelectedImage.TargetRect.Left - VisualRect.Left;
        var OffsetY: Single := FSelectedImage.TargetRect.Top - VisualRect.Top;
        // Apply that offset to the Visual Rect
        // Result: A rect that is the SIZE of the zoomed image, but at the POSITION of the grid cell
        HybridInfoRect := TRectF.Create(VisualRect.Left + OffsetX, VisualRect.Top + OffsetY, VisualRect.Right + OffsetX, VisualRect.Bottom + OffsetY);
      end;
      // === DRAW INFO PANEL ===
      // IMPORTANT: We ONLY draw the panel if the Zoom animation is effectively FINISHED.
      // This prevents it from showing up while the image is still flying to the center.
      if (FSelectedImage.ZoomProgress > 0.99) or FIsZoomedToFill then
      begin
        if FRoundEdges > 0 then
        begin
          ACanvas.Save;
          var RR: ISkRoundRect;
          RR := TSkRoundRect.Create(VisualRect, FRoundEdges, FRoundEdges);
          ACanvas.ClipRoundRect(RR, TSkClipOp.Intersect, True);
          DrawFluidInfo(FSelectedImage, HybridInfoRect, ACanvas);
          ACanvas.Restore;
        end
        else
        begin
          // Square image, no special clipping needed
          DrawFluidInfo(FSelectedImage, HybridInfoRect, ACanvas);
        end;
      end;

      ACanvas.Restore;

      Paint.ImageFilter := nil;
      Paint.AntiAlias := True;
      Paint.Style := TSkPaintStyle.Stroke;
      Paint.Color := TAlphaColor(FGlowColor);
      Paint.StrokeWidth := FGlowWidth;
      Paint.Alpha := 255;
      ACanvas.Save;

      // === CALCULATE BORDER ROTATION WITH WOBBLE ===
      // Re-use SelDrawAngle calculated above
      var BorderRotAngle: Single;
      BorderRotAngle := SelDrawAngle;

      if BorderRotAngle <> 0 then
      begin
        CenterX := (VisualRect.Left + VisualRect.Right) / 2;
        CenterY := (VisualRect.Top + VisualRect.Bottom) / 2;
        ACanvas.Translate(CenterX, CenterY);
        ACanvas.Rotate(BorderRotAngle);
        ACanvas.Translate(-CenterX, -CenterY);
      end;
      case FPictureBorderType of
        btTech:
          uSkFlowEffects.DrawTechBrackets(ACanvas, VisualRect, Paint, FTechBracketWidth, ImageItem.Alpha, ImageItem.IsSelected, FGlowColor, FHotTrackColor, FGlowWidth, FHotTrackWidth);
        btFull:
          begin
            if FRoundEdges > 0 then
              ACanvas.DrawRoundRect(VisualRect, FRoundEdges, FRoundEdges, Paint)
            else
              ACanvas.DrawRect(VisualRect, Paint);
          end;
      end;
      ACanvas.Restore;
    end;

      { --- Draw Highlighter (Snake) --- }
    if (FAliveHighlighter <> nil) and (FAliveHighlighter.Active) then
    begin
      // We need to pass obstacles again?
      // Actually, for DRAW, we usually don't need obstacles unless we want debug lines.
      // Let's pass an empty array for performance, or rebuild if you need it for visuals.
      FAliveHighlighter.Draw(ACanvas);
    end;


    // =========================================================================
    // 7. DRAW ENTERING IMAGES (Top-most layer)
    // Sorted so new images appear on top
    // =========================================================================
    if EnteringImages.Count > 0 then
    begin
      EnteringImages.Sort(@CompareZOrder);
      for i := 0 to EnteringImages.Count - 1 do
      begin
        // Draw with Subtle style (UseGlow = False) -> No heavy borders
        // ProcessItem will automatically skip borders because of IsEntering check.
        ProcessItem(TImageItem(EnteringImages[i]), False);
      end;
    end;

    // =========================================================================
    // 7.5 DRAW PREVIOUSLY SELECTED (Un-Zooming Priority)
    // =========================================================================
    // If we un-selected an image (e.g. ZoomToFull off), FSelectedImage becomes nil.
    // The item falls into "AnimatingImages" bucket. New "Entering" images fly in ON TOP.
    // We must draw FWasSelectedItem on top of everything else during the transition.
    if Assigned(FWasSelectedItem) and (FSelectedImage = nil) and FWasSelectedItem.Visible then
    begin
      // We only draw it if it is actually animating (Zooming out or Breathing).
      // If ZoomProgress is 0 and it's static, it's just a normal image
      // and should follow normal Z-order rules.
      if (FWasSelectedItem.ZoomProgress > 0.001) or (FWasSelectedItem.Animating) then
      begin
        // UseGlow = False so it doesn't look "Hot" while shrinking.
        // Our previous Alpha fixes ensure it uses FAlphaStatic.
        ProcessItem(FWasSelectedItem, False);
      end;
    end;

  finally
    StaticImages.Free;
    AnimatingImages.Free;
    EnteringImages.Free;
  end;

  DrawAndAnimateParticles(ACanvas);


  // ========================================================================
  // Transparent background
  // ========================================================================
  if FBackgroundEffect = uSkFlowEffects.beTransparent then
  begin
    if (Root <> nil) and (Root is TCommonCustomForm) then
    begin
      var LForm: TCommonCustomForm := Root as TCommonCustomForm;
      LForm.Transparency := True;
    end;
  end;
end;

procedure TSkFlowmotion.DrawAndAnimateParticles(const ACanvas: ISkCanvas);
var
  i: Integer;
  P: uSkFlowEffects.TParticle;
  PPaint: ISkPaint;
begin
  if FParticles.Count = 0 then
    Exit;

  PPaint := TSkPaint.Create;
  PPaint.Style := TSkPaintStyle.Fill;

  for i := FParticles.Count - 1 downto 0 do
  begin
    P := FParticles[i];
    P.X := P.X + P.VX;
    P.Y := P.Y + P.VY;
    P.Life := P.Life - 0.05;

    if P.Life <= 0 then
      FParticles.Delete(i)
    else
    begin
      FParticles[i] := P;
      PPaint.Color := P.Color;
      PPaint.AlphaF := P.Life;
      ACanvas.DrawRect(TRectF.Create(P.X, P.Y, P.X + P.Size, P.Y + P.Size), PPaint);
    end;
  end;
end;


// -----------------------------------------------------------------------------
// ZoomSelectedToFull
// TOGGLES selected image:
// 1. If Grid -> Expands to Full Screen (Centered).
//    Angle is set based on FFullscreenAngle.
//    Size is calculated based on Full Screen (ignoring small FMaxZoomSize).
// 2. If Full  -> Returns to exact previous Grid position (and angle).
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.ZoomSelectedToFull;
var
  ImageSize: TSize;
  NewLeft, NewTop: Integer;
  Margin: Integer;
  // Vars for Screen Position
  L, R, T, B: Integer; // Left, Right, Top, Bottom bounds
  // Vars for Swapping Constraints (Rotation Logic)
  DynMaxW, DynMaxH: Integer;
begin
  // Safety checks
  if not Assigned(FSelectedImage) then
    Exit;
  if FInFallAnimation or FPageChangeInProgress then
    Exit;
    // >>> RESET EVENT FLAG <<<
  FOnFullscreenEnterFired := False;
  Margin := 20; // Standard margin from screen edges

  // ---------------------------------------------------------
  // CASE A: GO BACK TO GRID (Toggle OFF)
  // ---------------------------------------------------------
  if FIsZoomedToFill then
  begin
    // === RESTORE ROTATION ===
    // Restore to the rotation we had before we zoomed in
    FSelectedImage.TargetRect := FPrevRect;
    FSelectedImage.FTargetRotation := FPreviousRotation;
    DeselectZoomedImage;
    FIsZoomedToFill := False;
  end
  // ---------------------------------------------------------
  // CASE B: GO TO FULL SCREEN (Toggle ON)
  // ---------------------------------------------------------
  else
  begin
    // === SAVE "ACTUAL" ROTATION (What we see) ===
    // We save this so we can restore it when zooming out
    FPreviousRotation := FSelectedImage.FActualRotation;
    FPrevRect := FSelectedImage.FCurrentRect;

    // 1. CALCULATE DYNAMIC CONSTRAINTS (Rotation Logic)
    // ==========================================================
    // We swap Width/Height limits if rotating 90 or 270 degrees
    // to ensure the image fits in the available screen space.
    L := Margin;              // Left Bound
    R := trunc(Width) - Margin; // Right Bound
    T := Margin;              // Top Bound
    B := trunc(Height) - Margin; // Bottom Bound

    case FFullscreenAngle of
      fsa0, fsa180:
        begin
          // Landscape bounds
          DynMaxW := R - L;
          DynMaxH := B - T;
        end;
      fsa90, fsa270:
        begin
          // Portrait bounds (Swap W and H)
          // If we rotate 90deg, Original Width becomes Visual Height.
          // So Original Width limit is Screen Height.
          DynMaxW := B - T; // Screen Height
          DynMaxH := R - L; // Screen Width
        end;
    end;

    // 2. CALCULATE IMAGE SIZE
    // ==========================================================
    // We IGNORE FMaxZoomSize here to ensure the image actually fills the screen.
    // We only use the Dynamic Limits calculated above.
    if Assigned(FSelectedImage.SkImage) then
      ImageSize := GetOptimalSize(FSelectedImage.SkImage.Width, FSelectedImage.SkImage.Height, DynMaxW, DynMaxH)
    else
    begin
      ImageSize.cx := FSelectedImage.CurrentRect.Right - FSelectedImage.CurrentRect.Left;
      ImageSize.cy := FSelectedImage.CurrentRect.Bottom - FSelectedImage.CurrentRect.Top;
    end;

    // 3. CALCULATE TARGET POSITION (Centered)
    // ==========================================================
    NewLeft := (trunc(Width) - ImageSize.cx) div 2;
    NewTop := (trunc(Height) - ImageSize.cy) div 2;

    // 4. FORCE ROTATION (If required)
    // ==========================================================
    // We force the angle to match the requested FullscreenAngle.

    case FFullscreenAngle of
      fsa0:
        FSelectedImage.FTargetRotation := 0;
      fsa90:
        FSelectedImage.FTargetRotation := 90;
      fsa180:
        FSelectedImage.FTargetRotation := 180;
      fsa270:
        FSelectedImage.FTargetRotation := 270;
    end;

      // IMPORTANT: Stop Breathing to prevent jitter
      // When we force a full screen zoom, we want it static.
      // We set Target to 1.0 explicitly.
    FSelectedImage.FHotZoomTarget := 1.0;
    //FSelectedImage.FHotZoom := 1.0; // Snap immediately

    // 5. ANCHOR ANIMATION: Set Start to where image is NOW
    FSelectedImage.StartRect := FSelectedImage.CurrentRect;

    // 6. SET TARGET TO FULL SCREEN
    FSelectedImage.TargetRect := Rect(NewLeft, NewTop, NewLeft + ImageSize.cx, NewTop + ImageSize.cy);

    // 7. RESET PROGRESS to start Zoom IN animation
    FSelectedImage.ZoomProgress := 0;
    FSelectedImage.AnimationProgress := 0;
    FSelectedImage.Animating := True;
    FIsZoomedToFill := True;
    // >>> RESET EVENT FLAG (Ready to trigger when finished) <<<
    FOnFullscreenEnterFired := False;
  end;

  // Trigger animation loop
  StartAnimationThread;
end;
// --- Finders ---

function TSkFlowmotion.FindImageByPath(const Path: string): TImageItem;
var
  i: Integer;
  AbsoluteIndex: Integer;
begin
  Result := nil;
  for i := 0 to FAllPaths.Count - 1 do
  begin
    if SameText(FAllPaths[i], Path) then
    begin
      AbsoluteIndex := i;
      if (AbsoluteIndex >= GetPageStartIndex) and (AbsoluteIndex <= GetPageEndIndex) then
      begin
        Result := TImageItem(FImages[AbsoluteIndex - GetPageStartIndex]);
      end
      else
      begin
        // Switch page if necessary
        FCurrentPage := AbsoluteIndex div FPageSize;
        ShowPage(FCurrentPage);
        if (AbsoluteIndex >= GetPageStartIndex) and (AbsoluteIndex <= GetPageEndIndex) then
          Result := TImageItem(FImages[AbsoluteIndex - GetPageStartIndex]);
      end;
      Break;
    end;
  end;
end;

function TSkFlowmotion.FindImageByCaption(const Caption: string): TImageItem;
var
  i: Integer;
  AbsoluteIndex, RelativeIndex, TargetPage: Integer;
begin
  Result := nil;
  for i := 0 to FAllCaptions.Count - 1 do
  begin
    if SameText(FAllCaptions[i], Caption) then
    begin
      AbsoluteIndex := i;

      if (AbsoluteIndex >= GetPageStartIndex) and (AbsoluteIndex <= GetPageEndIndex) then
      begin
        RelativeIndex := AbsoluteIndex - GetPageStartIndex;
        if (RelativeIndex >= 0) and (RelativeIndex < FImages.Count) then
          Result := TImageItem(FImages[RelativeIndex]);
      end
      else
      begin
        TargetPage := AbsoluteIndex div FPageSize;
        if (TargetPage >= 0) and (TargetPage < GetPageCount) and (TargetPage <> FCurrentPage) then
        begin
          ShowPage(TargetPage);
          RelativeIndex := AbsoluteIndex - GetPageStartIndex;
          if (RelativeIndex >= 0) and (RelativeIndex < FImages.Count) then
            Result := TImageItem(FImages[RelativeIndex]);
        end;
      end;
      Break;
    end;
  end;
end;

function TSkFlowmotion.GetImageIndex(ImageItem: TImageItem): Integer;
begin
  Result := FImages.IndexOf(ImageItem);
end;
// -----------------------------------------------------------------------------
// RESIZE HANDLER
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.Resize;
var
  NewSize: TSize;
  L, T: Integer;
  Surface: ISkSurface;
  Info: TSkImageInfo;
begin
  inherited Resize;
  if FBackgroundEffect = beRealMatrix then
    InitMatrix;
  if FBackgroundEffect = beNeuralLinks then
    GenerateNeuralLinks;
  if FFreeFloat then
  //we need only set selected pos on free layout, normal sets it self at calc layout
    if FZoomSelectedtoCenter and (FSelectedImage <> nil) then
    begin
      if Assigned(FSelectedImage.SkImage) then
      begin
        NewSize := GetOptimalSize(FSelectedImage.SkImage.Width, FSelectedImage.SkImage.Height, Min(FMaxZoomSize, trunc(Width) div 2), Min(FMaxZoomSize, trunc(Height) div 2));
        L := (trunc(Width) - NewSize.cx) div 2;
        T := (trunc(Height) - NewSize.cy) div 2;
        FSelectedImage.TargetRect := Rect(L, T, L + NewSize.cx, T + NewSize.cy);
      end;
    end;

  // === SCALED BACKGROUND GENERATION ===
  // Only run this if we have a source image and dimensions are valid
  if Assigned(FBackgroundNEWSkImage) and (Width > 0) and (Height > 0) then
  begin
    // 1. Create Surface matching exact Control Size
    Info := TSkImageInfo.Create(Round(Width), Round(Height), TSkColorType.RGBA8888, TSkAlphaType.Premul);
    Surface := TSkSurface.MakeRaster(Info);

    if Assigned(Surface) then
    begin
      // 2. Paint Source onto Surface (Skia handles the scaling once here)
      Surface.Canvas.Clear(FBackgroundColor); // Fill gaps/alpha
      // High quality sampling for one-time resize
      Surface.Canvas.DrawImageRect(FBackgroundNEWSkImage, RectF(0, 0, FBackgroundNEWSkImage.Width, FBackgroundNEWSkImage.Height), RectF(0, 0, Width, Height), TSkSamplingOptions.High);

      // 3. Save the "Snapshot" of the resized surface
      FScaledBgSkImage := Surface.MakeImageSnapshot;
    end;
  end
  else
  begin
    // If no background or invalid size, clear scaled cache
    FScaledBgSkImage := nil;
  end;

    { --- Update Highlighter (Snake) --- }
  if Assigned(FAliveHighlighter) then
    FAliveHighlighter.SetBounds(Self.Width, Self.Height);

  CalculateLayout;
  Repaint;
end;
// -----------------------------------------------------------------------------
// IMAGE MANAGEMENT
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.AddImage(const FileName: string; const AHint: string = ''; ASmallPicIndex: Integer = -1);
begin
  AddImage(FileName, ExtractFileName(FileName), FileName, AHint, '', ASmallPicIndex);
end;

procedure TSkFlowmotion.AddImage(const FileName, ACaption, APath, AHint, AInfoText: string; ASmallPicIndex: Integer = -1);
var
  SkImg: ISkImage;
  WasEmpty: Boolean;
  NewItem: TImageItem;
begin
  // If Clearing is active (Threaded animation) or Page changing, do not add.
  // Prevents Race Condition with FAllFiles clearing in background thread.
  if FisClearing or FPageChangeInProgress then
    Exit;
  WasEmpty := (FAllFiles.Count = 0);
  ExitAliveHighlighter;
  { Always add to Master Lists }
  if FileName <> '' then
  begin
    FAllFiles.Add(FileName);
    FAllCaptions.Add(ACaption);
    FAllPaths.Add(APath);
    FAllHints.Add(AHint);
    FAllInfoTexts.Add(AInfoText);
    FAllSmallPicIndices.Add(Pointer(ASmallPicIndex));
  end;
  { If it's the first one, we load the page immediately }
  if WasEmpty then
  begin
    ShowPage(FCurrentPage);
  end
  else
  begin
    { If it's not empty, check if we should load synchronously or not }
    if TFile.Exists(FileName) then
    begin
      SkImg := TSkImage.MakeFromEncodedFile(FileName);
      if Assigned(SkImg) then
      begin
        SkImg := ResizeImageIfNeeded(SkImg);
        NewItem := TImageItem.Create;
        NewItem.SkImage := SkImg;
        NewItem.Caption := ACaption;
        NewItem.Path := APath;
        NewItem.Hint := AHint;
        NewItem.ImageIndex := FAllFiles.Count - 1;
        NewItem.FileName := FileName;
        NewItem.Direction := GetEntryDirection;
        NewItem.SmallPicIndex := ASmallPicIndex;
        NewItem.DominantColor := uSkFlowEffects.GetDominantColor(SkImg);
        NewItem.Visible := False;
        FImages.Add(NewItem);
        if Visible then
        begin
          CalculateLayout;
          AnimateImage(NewItem, NewItem.Direction, false, Rect(0, 0, 0, 0));
          NewItem.Visible := True;
        end;
      end;
    end;
  end;
  StartAnimationThread;
  DoImageLoad(FileName, TFile.Exists(FileName));
end;

procedure TSkFlowmotion.AddImage(Bitmap: TBitmap);
var
  NewItem: TImageItem;
  DummyName: string;
begin
  // If Clearing is active (Threaded animation) or Page changing, do not add.
  // Prevents Race Condition with FAllFiles clearing in background thread.
  if FisClearing or FPageChangeInProgress then
    Exit;
  if Bitmap = nil then
    Exit;
  DummyName := 'MemoryBitmap_' + IntToStr(GetTickCount) + '_' + IntToStr(Random(10000));
  FAllFiles.Add(DummyName);
  FAllCaptions.Add('');
  FAllPaths.Add('');
  FAllHints.Add('');
  FAllSmallPicIndices.Add(Pointer(-1));
  NewItem := TImageItem.Create;
  NewItem.SkImage := BitmapToSkImage(Bitmap);
  NewItem.SkImage := ResizeImageIfNeeded(NewItem.SkImage);
  NewItem.FileName := DummyName;
  NewItem.ImageIndex := FAllFiles.Count - 1;
  NewItem.Direction := GetEntryDirection;
  FImages.Add(NewItem);
  if Visible then
  begin
    CalculateLayout;
    AnimateImage(NewItem, NewItem.Direction, false, Rect(0, 0, 0, 0));
    NewItem.Visible := True;
  end;
  StartAnimationThread;
end;

procedure TSkFlowmotion.AddImageAsync(const FileName: string; const ACaption: string = ''; const APath: string = ''; const AHint: string = ''; const AInfo: string = ''; ASmallPicIndex: Integer = -1);
var
  NewAbsIndex, TargetPage: Integer;
  LoadThread: TImageLoadThread;
  WasEmpty: Boolean;
begin
  // If Clearing is active (Threaded animation) or Page changing, do not add.
  // Prevents Race Condition with FAllFiles clearing in background thread.
  if FisClearing or FPageChangeInProgress then
    Exit;
  // Basic safety check
  if FileName = '' then
    Exit;

  WasEmpty := (FAllFiles.Count = 0);

  { ==========================================================
  1. Add ALL to Master Lists (Updates Counts/PageCount)
  ========================================================== }
  FAllFiles.Add(FileName);
  FAllCaptions.Add(ACaption);
  FAllPaths.Add(APath);
  FAllHints.Add(AHint);
  FAllInfoTexts.Add(AInfo);
  FAllSmallPicIndices.Add(Pointer(ASmallPicIndex));

  // Calculate the absolute index of the new item
  NewAbsIndex := FAllFiles.Count - 1;

  { ==========================================================
  2. Determine Page and Spawn Loading Thread
  ========================================================== }
  TargetPage := NewAbsIndex div FPageSize;

  if WasEmpty then
  begin
    // If the list was empty, we must load the page immediately to show the image
    ShowPage(FCurrentPage);
  end
  else if (TargetPage = FCurrentPage) then
  begin
    // Only spawn a thread if this specific image belongs to the CURRENT page
    LoadThread := TImageLoadThread.Create(FileName, ACaption, APath, AHint, AInfo, Self, NewAbsIndex, ASmallPicIndex);

   {$IFDEF MSWINDOWS}
    LoadThread.Priority := FThreadPriority;
  {$ENDIF}

    FLoadingThreads.Add(LoadThread);
    Inc(FLoadingCount);
  end;
  // Else: Image is off-page. It stays in Master Lists but is NOT loaded.
  // It will be loaded later when you navigate to that page.

  // Ensure animation/render loop is active
  StartAnimationThread;
end;

procedure TSkFlowmotion.AddImages(const FileNames, Captions, Paths, Hints, Infos: TStringList; const SmallPicIndices: TList = nil);
var
  i: Integer;
begin
  // If Clearing is active or Page changing, do not add.
  if FisClearing or FPageChangeInProgress then
    Exit;

  // Basic safety check
  if (FileNames = nil) or (Captions = nil) or (Paths = nil) or (Hints = nil) then
    Exit;
  if (FileNames.Count <> Captions.Count) or (FileNames.Count <> Paths.Count) or (FileNames.Count <> Hints.Count) then
    Exit;

    // ==========================================================
    // 1. ADD ALL TO MASTER LISTS
    // ==========================================================
  for i := 0 to FileNames.Count - 1 do
  begin
    FAllFiles.Add(FileNames[i]);
    FAllCaptions.Add(Captions[i]);
    FAllPaths.Add(Paths[i]);
    FAllHints.Add(Hints[i]);
    FAllInfoTexts.Add(Infos[i]);
    if Assigned(SmallPicIndices) and (i < SmallPicIndices.Count) then
      FAllSmallPicIndices.Add(Pointer(SmallPicIndices[i]))
    else
      FAllSmallPicIndices.Add(Pointer(-1));
  end;

  ShowPage(FCurrentPage);

  // Ensure animation/render loop is active
  StartAnimationThread;
end;

procedure TSkFlowmotion.AddImagesAsync(const FileNames, Captions, Paths, Hints, Infotxts: TStringList; const SmallPicIndices: TList = nil);
var
  i: Integer;
  LoadThread: TImageLoadThread;
  NewAbsIndex, TargetPage: Integer;
  CurrentSmallIndex: Integer;
  WasEmpty: Boolean;
begin
  // If Clearing is active (Threaded animation) or Page changing, do not add.
  // Prevents Race Condition with FAllFiles clearing in background thread.
  if FisClearing or FPageChangeInProgress then
    Exit;
  if (FileNames = nil) or (Captions = nil) or (Paths = nil) or (Hints = nil) then
    Exit;
  if (FileNames.Count <> Captions.Count) or (FileNames.Count <> Paths.Count) or (FileNames.Count <> Hints.Count) then
    Exit;

  FLoadingCount := 0; // Reset loading counter
  WasEmpty := (FAllFiles.Count = 0);

  // ==========================================================
  // 1. Add ALL to Master Lists (Updates Counts/PageCount)
  // ==========================================================
  for i := 0 to FileNames.Count - 1 do
  begin
    FAllFiles.Add(FileNames[i]);
    FAllCaptions.Add(Captions[i]);
    FAllPaths.Add(Paths[i]);
    FAllHints.Add(Hints[i]);
    FAllInfoTexts.Add(Infotxts[i]);
    if Assigned(SmallPicIndices) and (i < SmallPicIndices.Count) then
      FAllSmallPicIndices.Add(Pointer(SmallPicIndices[i]))
    else
      FAllSmallPicIndices.Add(Pointer(-1));
  end;

  // ==========================================================
  // 2. Spawn Loading Threads ONLY for items on CURRENT PAGE
  // ==========================================================
  if WasEmpty then
  begin
    ShowPage(FCurrentPage);
  end;
  for i := 0 to FileNames.Count - 1 do
  begin
    // Calculate Absolute Index in Master List
    NewAbsIndex := FAllFiles.Count - FileNames.Count + i;
    TargetPage := NewAbsIndex div FPageSize;
    // --- Lazy Loading Logic ---
    // Only spawn a thread if this specific image belongs to the CURRENT page
    if (NewAbsIndex >= GetPageStartIndex) and (NewAbsIndex <= GetPageEndIndex) then
    begin
      // Retrieve SmallPic Index from Master List
      CurrentSmallIndex := Integer(FAllSmallPicIndices[NewAbsIndex]);

      // Create and Start Thread
      LoadThread := TImageLoadThread.Create(FileNames[i], Captions[i], Paths[i], Hints[i], Infotxts[i], Self, NewAbsIndex, CurrentSmallIndex);

       {$IFDEF MSWINDOWS}
      LoadThread.Priority := FThreadPriority;
          {$ENDIF}

      FLoadingThreads.Add(LoadThread);
      Inc(FLoadingCount);
    end;
    // Else: Image is off-page. It stays in Master Lists but is NOT loaded.
    // It will be loaded later when you navigate to that page.
  end;
  // --- AutoScroll Logic ---
  if FAutoScrollPageForNewAdded and not WasEmpty then
  begin
    if FCurrentPage <> TargetPage then
    begin
      // Switch page immediately. ShowPage will load these images.
      ShowPage(TargetPage);
    end;
  end;
end;

procedure TSkFlowmotion.Clear(animated: Boolean; ZoominSelected: Boolean = false);
begin
  Clear(animated, ZoominSelected, Rect(0, 0, 0, 0), Rect(0, 0, 0, 0), iesFromBottom);
end;

procedure TSkFlowmotion.Clear(animated: Boolean; ZoominSelected: Boolean; SelectedTargetPos, FallingTargetPos: TRect; FallingStyle: TImageEntryStyle = iesFromBottom);
var
  i: Integer;
  ImageItem: TImageItem;
  TargetRect: TRect;
begin
  if (FImages.Count = 0) or FIsClearing then
    Exit;
  // 1. Instant Clear
  if (FImages.Count = 0) or FIsClearing then
    Exit;

  // 2. Stop any other interfering processes
  ExitAliveHighlighter;
  StopAnimationThread;

  if not animated then
  begin
    TThread.Synchronize(nil,
      procedure
      begin
        FreeAllImagesAndClearLists;
      end);
    Exit;
  end;

  // 3. Setup Clearing State
  FIsClearing := True;

  FSpawningSmallPics := False;

  FClearingStyle := FallingStyle;
  FClearingTargetPos := Point(FallingTargetPos.Left, FallingTargetPos.Top);
  FClearZoomSelected := ZoominSelected;
  // 4. Setup Targets for ALL images
  for i := 0 to FImages.Count - 1 do
  begin
    ImageItem := TImageItem(FImages[i]);
    // --- SETUP ANIMATION STATE ---
    ImageItem.AnimationProgress := 0;
    ImageItem.Animating := True;
    // --- ALPHA SETUP ---
    ImageItem.TargetAlpha := 0;       // Target is 0 (Invisible)
    // --- POSITION TARGETS ---
    ImageItem.StartRect := ImageItem.CurrentRect;

    // Calculate where this specific image should go
    TargetRect := CalculateClearingTarget(ImageItem, FallingTargetPos, FallingStyle, ZoominSelected, SelectedTargetPos, i);
    ImageItem.TargetRect := TargetRect;
  end;
  // 5. Start the engine and return immediately
  // The thread will handle the movement and call FreeAllImagesAndClearLists when done.
  StartAnimationThread;
end;

function TSkFlowmotion.CalculateClearingTarget(ImageItem: TImageItem; FallingTargetPos: TRect; FallingStyle: TImageEntryStyle; ZoominSelected: Boolean; SelectedTargetPos: TRect; Index: Integer): TRect;
var
  W, H: Integer;
  TargetCX, TargetCY: Integer;
begin
  W := ImageItem.CurrentRect.Right - ImageItem.CurrentRect.Left;
  H := ImageItem.CurrentRect.Bottom - ImageItem.CurrentRect.Top;

  if ZoominSelected and ImageItem.IsSelected and not IsRectEmpty(SelectedTargetPos) then
  begin
    Result := SelectedTargetPos;
  end
  else
  begin
    case FallingStyle of
      // === FORCE TARGETS FAR OFF SCREEN (+10000px) ===
      iesFromTop:
        Result := Rect(ImageItem.CurrentRect.Left, -H - 10000, ImageItem.CurrentRect.Right, -10000);
      iesFromBottom:
        Result := Rect(ImageItem.CurrentRect.Left, Trunc(Height) + 10000, ImageItem.CurrentRect.Right, Trunc(Height) + H + 10000);
      iesFromLeft:
        Result := Rect(-W - 10000, ImageItem.CurrentRect.Top, -10000, ImageItem.CurrentRect.Bottom);
      iesFromRight:
        Result := Rect(Trunc(Width) + 10000, ImageItem.CurrentRect.Top, Trunc(Width) + W + 10000, ImageItem.CurrentRect.Bottom);
      iesFromTopLeft:
        Result := Rect(-W - 10000, -H - 10000, -10000, -10000);
      iesFromTopRight:
        Result := Rect(Trunc(Width) + 10000, -H - 10000, Trunc(Width) + W + 10000, -10000);
      iesFromBottomLeft:
        Result := Rect(-W - 10000, Trunc(Height) + 10000, -10000, Trunc(Height) + H + 10000);
      iesFromBottomRight:
        Result := Rect(Trunc(Width) + 10000, Trunc(Height) + 10000, Trunc(Width) + W + 10000, Trunc(Height) + H + 10000);
      iesRandom:
        begin
          // Pick a random direction far away
          case Random(8) of
            0:
              Result := Rect(ImageItem.CurrentRect.Left, -H - 10000, ImageItem.CurrentRect.Right, -10000);
            1:
              Result := Rect(ImageItem.CurrentRect.Left, Trunc(Height) + 10000, ImageItem.CurrentRect.Right, Trunc(Height) + H + 10000);
            2:
              Result := Rect(-W - 10000, ImageItem.CurrentRect.Top, -10000, ImageItem.CurrentRect.Bottom);
            3:
              Result := Rect(Trunc(Width) + 10000, ImageItem.CurrentRect.Top, Trunc(Width) + W + 10000, ImageItem.CurrentRect.Bottom);
            4:
              Result := Rect(-W - 10000, -H - 10000, -10000, -10000);
            5:
              Result := Rect(Trunc(Width) + 10000, -H - 10000, Trunc(Width) + W + 10000, -10000);
            6:
              Result := Rect(-W - 10000, Trunc(Height) + 10000, -10000, Trunc(Height) + H + 10000);
            7:
              Result := Rect(Trunc(Width) + 10000, Trunc(Height) + 10000, Trunc(Width) + W + 10000, Trunc(Height) + H + 10000);
          else
            Result := Rect(ImageItem.CurrentRect.Left, Trunc(Height) + 10000, ImageItem.CurrentRect.Right, Trunc(Height) + H + 10000);
          end;
        end;
      iesFromCenter:
        begin
          // Move to far corner
          Result := Rect(Trunc(Width) + 10000, Trunc(Height) + 10000, Trunc(Width) + W + 10000, Trunc(Height) + H + 10000);
        end;
      iesFromPoint:
        if not IsRectEmpty(FallingTargetPos) then
        begin
          TargetCX := (FallingTargetPos.Left + FallingTargetPos.Right) div 2;
          TargetCY := (FallingTargetPos.Top + FallingTargetPos.Bottom) div 2;
          Result := Rect(TargetCX - W div 2, TargetCY - H div 2, TargetCX + W div 2, TargetCY + H div 2);
        end
        else
          Result := Rect(ImageItem.CurrentRect.Left, Trunc(Height) + 10000, ImageItem.CurrentRect.Right, Trunc(Height) + H + 10000); // Fallback
    else
      Result := ImageItem.CurrentRect; // Fallback
    end;
  end;
end;

procedure TSkFlowmotion.ClearNonThreaded(animated: Boolean; ZoominSelected: Boolean; SelectedTargetPos, FallingTargetPos: TRect; FallingStyle: TImageEntryStyle = iesFromBottom; AndFree: Boolean = true);
var
  i, StartTick: Cardinal;
  ImageItem: TImageItem;
  AllOut: Boolean;
  ShrinkFactor: Double;
  R: TRect;
  AnimSpeed: Integer;
  CurCX, CurCY, TargetCX, TargetCY, MoveX, MoveY: Integer;
  SelectedItem: TImageItem;
  StartTime: Cardinal;
begin
  if (FImages.Count = 0) or FisClearing or FInFallAnimation then
    Exit;

  AnimSpeed := 18;
  StopAnimationThread;
  FInFallAnimation := True;
  ExitAliveHighlighter;

  { --- STOP AND FREE LOADING THREADS --- }
  try
    if FLoadingCount > 0 then
    begin
      for i := 0 to FLoadingThreads.Count - 1 do
        TImageLoadThread(FLoadingThreads[i]).Terminate;

    // Free the thread objects to prevent leak
      for i := 0 to FLoadingThreads.Count - 1 do
      begin
        try
          TImageLoadThread(FLoadingThreads[i]).Free;
        except
        end;
      end;
    end;
  except

  end;
  FLoadingThreads.Clear;
  FLoadingCount := 0;

  // Find selected item (if we need to handle it specially)
  SelectedItem := nil;
  if ZoominSelected then
    for i := 0 to FImages.Count - 1 do
      if TImageItem(FImages[i]).IsSelected then
      begin
        SelectedItem := TImageItem(FImages[i]);
        Break;
      end;

  if (not animated) and AndFree then
  begin
    FreeAllImagesAndClearLists;
    Exit;
  end;

  // ==============================================================
  // ANIMATION LOOP (Blocking, similar to VCL)
  // ==============================================================
  StartTick := GetTickCount;
  repeat
    AllOut := True;
    if FallingStyle = iesFromPoint then
      Max(1, FAnimationSpeed * 2 - 8)
    else
      AnimSpeed := 16;

    for i := 0 to FImages.Count - 1 do
    begin
      ImageItem := TImageItem(FImages[i]);
      if not ImageItem.Visible then
        Continue;

      R := ImageItem.CurrentRect;

      // --------------------------------------------------------------
      // Calculate Movement based on FallingStyle
      // --------------------------------------------------------------
      if (ImageItem <> SelectedItem) or (not ZoominSelected) or IsRectEmpty(SelectedTargetPos) then
      begin
        // Normal images OR selected image without special target
        case FallingStyle of
          iesFromTop:
            OffsetRect(R, 0, -Trunc(AnimSpeed * AnimSpeed));
          iesFromBottom:
            OffsetRect(R, 0, Trunc(AnimSpeed * AnimSpeed));
          iesFromLeft:
            OffsetRect(R, -Trunc(AnimSpeed * AnimSpeed), 0);
          iesFromRight:
            OffsetRect(R, Trunc(AnimSpeed * AnimSpeed), 0);
          iesFromTopLeft:
            OffsetRect(R, -Trunc(AnimSpeed * AnimSpeed), -Trunc(AnimSpeed * AnimSpeed));
          iesFromTopRight:
            OffsetRect(R, Trunc(AnimSpeed * AnimSpeed), -Trunc(AnimSpeed * AnimSpeed));
          iesFromBottomLeft:
            OffsetRect(R, -Trunc(AnimSpeed * AnimSpeed), Trunc(AnimSpeed * AnimSpeed));
          iesFromBottomRight:
            OffsetRect(R, Trunc(AnimSpeed * AnimSpeed), Trunc(AnimSpeed * AnimSpeed));
          iesRandom:
            case Random(8) of
              0:
                OffsetRect(R, 0, -Trunc(AnimSpeed * AnimSpeed));
              1:
                OffsetRect(R, 0, Trunc(AnimSpeed * AnimSpeed));
              2:
                OffsetRect(R, -Trunc(AnimSpeed * AnimSpeed), 0);
              3:
                OffsetRect(R, Trunc(AnimSpeed * AnimSpeed), 0);
              4:
                OffsetRect(R, -Trunc(AnimSpeed * AnimSpeed), -Trunc(AnimSpeed * AnimSpeed));
              5:
                OffsetRect(R, Trunc(AnimSpeed * AnimSpeed), -Trunc(AnimSpeed * AnimSpeed));
              6:
                OffsetRect(R, -Trunc(AnimSpeed * AnimSpeed), Trunc(AnimSpeed * AnimSpeed));
              7:
                OffsetRect(R, Trunc(AnimSpeed * AnimSpeed), Trunc(AnimSpeed * AnimSpeed));
            end;
          iesFromCenter:
            begin
              CurCX := trunc(Width) div 2;
              CurCY := trunc(Height) div 2;
              MoveX := Trunc((CurCX - (R.Left + R.Right) / 2) * 0.18);
              MoveY := Trunc((CurCY - (R.Top + R.Bottom) / 2) * 0.18);
              OffsetRect(R, MoveX, MoveY);
            end;
          iesFromPoint:
            if not IsRectEmpty(FallingTargetPos) then
            begin
              TargetCX := (FallingTargetPos.Left + FallingTargetPos.Right) div 2;
              TargetCY := (FallingTargetPos.Top + FallingTargetPos.Bottom) div 2;
              MoveX := Trunc((TargetCX - (R.Left + R.Right) / 2) * 0.20);
              MoveY := Trunc((TargetCY - (R.Top + R.Bottom) / 2) * 0.20);
              if Abs(MoveX) < 3 then
                MoveX := Sign(MoveX) * Max(3, AnimSpeed);
              if Abs(MoveY) < 3 then
                MoveY := Sign(MoveY) * Max(3, AnimSpeed);
              if (R.Right - R.Left > 20) and (R.Bottom - R.Top > 20) then
              begin
                ShrinkFactor := 0.92 + (AnimSpeed * 0.001);
                OffsetRect(R, -Trunc((R.Right - R.Left) * (1 - ShrinkFactor)), -Trunc((R.Bottom - R.Top) * (1 - ShrinkFactor)));
              end;
              OffsetRect(R, MoveX, MoveY);
            end;
        end;

        // Hide condition
        if (FallingStyle in [iesFromTop, iesFromBottom, iesFromLeft, iesFromRight, iesFromTopLeft, iesFromTopRight, iesFromBottomLeft, iesFromBottomRight, iesRandom]) then
        begin
          if (R.Bottom < -100) or (R.Top > trunc(Height) + 100) or (R.Right < -100) or (R.Left > trunc(Width) + 100) then
            ImageItem.Visible := False
          else
            AllOut := False;
        end
        else if FallingStyle = iesFromCenter then
        begin
          CurCX := (R.Left + R.Right) div 2;
          CurCY := (R.Top + R.Bottom) div 2;
          if (Abs(CurCX - trunc(Width) div 2) < 80) and (Abs(CurCY - trunc(Height) div 2) < 80) then
            ImageItem.Visible := False
          else
            AllOut := False;
        end
        else if FallingStyle = iesFromPoint then
        begin
          if not IsRectEmpty(FallingTargetPos) then
          begin
            if (Abs(MoveX) <= 20) and (Abs(MoveY) <= 20) or ((R.Bottom - R.Top) < 30) then
              ImageItem.Visible := False
            else
              AllOut := False;
          end;
        end;
      end
      else
      begin
        // Selected image with ZoominSelected and valid SelectedTargetPos
        TargetCX := (SelectedTargetPos.Left + SelectedTargetPos.Right) div 2;
        TargetCY := (SelectedTargetPos.Top + SelectedTargetPos.Bottom) div 2;
        MoveX := (TargetCX - (R.Left + R.Right) div 2) div Max(1, Trunc(AnimSpeed * 0.6));
        MoveY := (TargetCY - (R.Top + R.Bottom) div 2) div Max(1, Trunc(AnimSpeed * 0.6));

        // Shrink
        if (R.Right - R.Left > 20) and (R.Bottom - R.Top > 20) then
        begin
          ShrinkFactor := 0.93 + (AnimSpeed * 0.001);
          OffsetRect(R, -Trunc((R.Right - R.Left) * (1 - ShrinkFactor)), -Trunc((R.Bottom - R.Top) * (1 - ShrinkFactor)));
        end;

        OffsetRect(R, MoveX, MoveY);

        if (Abs(MoveX) <= 20) and (Abs(MoveY) <= 20) or ((R.Bottom - R.Top) < 30) then
          ImageItem.Visible := False
        else
          AllOut := False;
      end;

      // Update rect if still visible
      if ImageItem.Visible then
      begin
        ImageItem.CurrentRect := R;
        AllOut := False;
      end;
    end;

    Repaint;
    Application.ProcessMessages;

    if GetTickCount - StartTick > 50 then
      if FisClearing and (csDestroying in ComponentState) then
        Break;

    Sleep(AnimSpeed);

    if (GetTickCount - StartTick) > 2000 then
      AllOut := True; // Safety timeout
  until AllOut;

  // ==============================================================
  // Final Cleanup
  // ==============================================================
  if AndFree then
    FreeAllImagesAndClearLists
  else
    FInFallAnimation := False;
end;

procedure TSkFlowmotion.DoImageLoad(const FileName: string; Success: Boolean);
begin
  if Assigned(FOnImageLoad) then
    FOnImageLoad(Self, FileName, Success);
  if not Success and Assigned(FOnImageLoadFailed) then
    FOnImageLoadFailed(Self, FileName, 'Unknown Error'); // Simple fallback
end;

procedure TSkFlowmotion.WaitForAllLoads;
begin
  while FLoadingCount > 0 do
  begin
    Application.ProcessMessages;
    Sleep(10);
  end;
end;
// -----------------------------------------------------------------------------
// MOUSE & KEYBOARD EVENT HANDLERS
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Single);
var
  ImageItem: TImageItem;
  ItemIndex: Integer;
  HandleRect, CapRect, SmallPicRect, InfoEdgeHitRect, InfoRectInt: TRect;
  VisualRect: TRectF;
  CheckPt: TPointF;
  CapHeight, L, T, R, B, IconW, IconH, Margin: Integer;
  OldSelected: TImageItem;
  IconBmp: TBitmap;
  // --- Vars for Logic ---
  DrawAngle: Single;
  HitTestRect: TRect;
  ClickAngle: Single;
  InfoRectF: TRectF;
  ActDir: TInfoPanelDirection;
  LocalHitRectF: TRectF;
  LocalPt: TPointF;
  SafeY_Top, SafeY_Bottom, SafeX_Left, SafeX_Right: Single;
begin
  // ==========================================================
  // 0. START GESTURE TRACKING (Put this first!)
  // ==========================================================
  FGestureActive := False;
  if (Button = TMouseButton.mbLeft) and Assigned(FSelectedImage) then
  begin
    FGestureActive := True;
    FGestureStartPos := TPointF.Create(X, Y);
  end;
  // ==========================================================
  // 1. FORCE FOCUS
  // ==========================================================
  SetFocus;
  inherited MouseDown(Button, Shift, X, Y);

  if FIsClearing then
    Exit;
  if (FImages.Count = 0) or FisClearing or FInFallAnimation then
    Exit;

  // ==========================================================
  // 2. CAPTURE STATE
  // ==========================================================
  OldSelected := FSelectedImage;
  ImageItem := GetImageAtPoint(X, Y);
  ItemIndex := FImages.IndexOf(ImageItem);

  // ==========================================================
  // 3. BACKGROUND CLICK
  // ==========================================================
  if (Button = TMouseButton.mbLeft) and (ImageItem = nil) then
  begin
    if FSelectedImage <> nil then
      SetSelectedImage(nil, -1);
    if FEnableParticlesOnMouseClick then
      uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);

    Exit;
  end;

  // ==========================================================
  // 4. ROTATION HANDLE CLICK (Priority 1)
  // ==========================================================
  if (Button = TMouseButton.mbLeft) and FRotationAllowed and Assigned(FSelectedImage) and (not FIsZoomedToFill) then
  begin
    VisualRect := GetVisualRect(FSelectedImage);
    L := Round(VisualRect.Left);
    T := Round(VisualRect.Top);
    R := Round(VisualRect.Right);
    B := Round(VisualRect.Bottom);
    HandleRect := GetRotateHandleRect(rect(L, T, R, B));

    // --- CALCULATE CLICK ANGLE ---
    DrawAngle := FSelectedImage.FActualRotation;
    if FBreathingEnabled and BreathRotationEnabled and (Abs(DrawAngle) > 0.1) then
      DrawAngle := DrawAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);
    CheckPt := GetLocalPoint(TPointF.Create(X, Y), VisualRect, DrawAngle);

    // >>> BIG HIT AREA FOR BETTER CLICK <<<
    HitTestRect := HandleRect;
    InflateRect(HitTestRect, 15, 15);

    if PtInRect(HitTestRect, Point(Round(CheckPt.X), Round(CheckPt.Y))) then
    begin
      FIsRotating := True;
      FRotatingImage := FSelectedImage;
      FLastMouseAngle := ArcTan2(Y - ((VisualRect.Top + VisualRect.Bottom) / 2), X - ((VisualRect.Left + VisualRect.Right) / 2)) * (180 / Pi);
      if FEnableParticlesOnMouseClick then
        uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);
      Exit;
    end;
  end;


  // ==========================================================
  // 6. INFO PANEL TOGGLE (Corrected Screen Coords + Corner Exclusion + Rotation)
  // ==========================================================
  if (Button = TMouseButton.mbLeft) and Assigned(FSelectedImage) and (FSelectedImage.InfoText <> '') then
  begin
    // >>> UPDATE L, T, R, B FOR SELECTED IMAGE <<<
    VisualRect := GetVisualRect(FSelectedImage);
    L := Round(VisualRect.Left);
    T := Round(VisualRect.Top);
    R := Round(VisualRect.Right);
    B := Round(VisualRect.Bottom);

    // --- CALCULATE MARGIN (Clear Corners/Dots) ---
    Margin := FSmallpicMargin;
    if FRoundEdges > 0 then
      Margin := Margin + Round(FRoundEdges * 0.7);

    // --- CALCULATE DIRECTION (Auto) ---
    ActDir := FInfoPanelDirection;
    if ActDir = ipdAuto then
    begin
      if VisualRect.Width > VisualRect.Height then
        ActDir := ipdRight
      else
        ActDir := ipdBottom;
    end;

    // -------------------------------------------------
    // CASE A: PANEL IS OPEN -> TRY TO HIDE (Click Body)
    // -------------------------------------------------
    if FSelectedImage.FIsInfoShowing then
    begin
      // Check Panel Body (Full Black Box)
      InfoRectF := GetInfoPanelRect(FSelectedImage, VisualRect);
      InfoRectInt := Rect(Round(InfoRectF.Left), Round(InfoRectF.Top), Round(InfoRectF.Right), Round(InfoRectF.Bottom));

      // Use Local Point for rotation support
      DrawAngle := FSelectedImage.FActualRotation;
      if FBreathingEnabled and BreathRotationEnabled and (Abs(DrawAngle) > 0.1) then
        DrawAngle := DrawAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);
      LocalPt := GetLocalPoint(TPointF.Create(X, Y), VisualRect, DrawAngle);

      if PtInRect(InfoRectInt, Point(Round(LocalPt.X), Round(LocalPt.Y))) then
      begin
        if FEnableParticlesOnMouseClick then
          uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);
        ShowInfoPanel(FSelectedImage); // Toggle (Hide)
        Exit;
      end;
    end
    // -------------------------------------------------
    // CASE B: PANEL IS CLOSED -> TRY TO SHOW (Click Edge Strip)
    // -------------------------------------------------
    else
    begin
      // >>> CORNER EXCLUSION LOGIC (Spare Out Edges) <<<
      var HandleSize: Single;
      HandleSize := FRotateHandleSize;

      // Define Safe Zone (Margin + HandleSize) from corners
      SafeY_Top := T + Margin + HandleSize;
      SafeY_Bottom := B - Margin - HandleSize;
      SafeX_Left := L + Margin + HandleSize;
      SafeX_Right := R - Margin - HandleSize;

      // --- 1. CALCULATE LOCAL HIT STRIP (Fixed relative to VisualRect) ---
      LocalHitRectF := RectF(0, 0, 0, 0);
      case ActDir of
        ipdLeft:   // Panel Left. Click Left Edge.
          LocalHitRectF := RectF(VisualRect.Left, VisualRect.Top, VisualRect.Left + 30, VisualRect.Bottom);
        ipdRight:  // Panel Right. Click Right Edge.
          LocalHitRectF := RectF(VisualRect.Right - 30, VisualRect.Top, VisualRect.Right, VisualRect.Bottom);
        ipdTop:    // Panel Top. Click Top Edge.
          LocalHitRectF := RectF(VisualRect.Left, VisualRect.Top, VisualRect.Right, VisualRect.Top + 30);
        ipdBottom: // Panel Bottom. Click Bottom Edge.
          LocalHitRectF := RectF(VisualRect.Left, VisualRect.Bottom - 30, VisualRect.Right, VisualRect.Bottom);
      end;

      // --- 2. TRANSFORM MOUSE (Screen) -> MOUSE (Local Image) ---
      DrawAngle := FSelectedImage.FActualRotation;
      if FBreathingEnabled and BreathRotationEnabled and (Abs(DrawAngle) > 0.1) then
        DrawAngle := DrawAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);
      LocalPt := GetLocalPoint(TPointF.Create(X, Y), VisualRect, DrawAngle);

      // --- 3. APPLY MARGIN CHECK (In Local Space) ---
      if PtInRect(Rect(Round(LocalHitRectF.Left), Round(LocalHitRectF.Top), Round(LocalHitRectF.Right), Round(LocalHitRectF.Bottom)), Point(Round(LocalPt.X), Round(LocalPt.Y))) then
      begin
        // Check Specific Safe Zones to avoid clicking Rotate/SmallPic
        if (ActDir = ipdLeft) or (ActDir = ipdRight) then
        begin
          if (LocalPt.Y <= SafeY_Top) or (LocalPt.Y >= SafeY_Bottom) then
            Exit; // Clicked in Top/Right/Bottom-Right corner zones
        end
        else // Top/Bottom
        begin
          if (LocalPt.X <= SafeX_Left) or (LocalPt.X >= SafeX_Right) then
            Exit; // Clicked in Top-Left/Top-Right corner zones
        end;
        if FEnableParticlesOnMouseClick then
          uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);
        ShowInfoPanel(FSelectedImage); // Toggle (Show)
        Exit;
      end;
    end;
  end;

  // ==========================================================
  // 7. CAPTION CLICK
  // ==========================================================
  if (Button = TMouseButton.mbLeft) and ShowCaptions then
  begin
    if ImageItem <> nil then
    begin
      CapHeight := Round(FCaptionFont.Size * 1.4) + 4;
      CapRect.Left := Round(ImageItem.CurrentRect.Left);
      CapRect.Right := Round(ImageItem.CurrentRect.Right);
      CapRect.Bottom := Round(ImageItem.CurrentRect.Bottom);
      CapRect.Top := CapRect.Bottom - CapHeight - FCaptionOffsetY;
      if PtInRect(CapRect, Point(Round(X), Round(Y))) then
      begin
        if Assigned(FOnCaptionClick) then
          FOnCaptionClick(Self, ImageItem, ItemIndex);
        if FEnableParticlesOnMouseClick then
          uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);
        Exit;
      end;
    end;
  end;

  // ==========================================================
  // 8. SMALLPIC CLICK
  // ==========================================================
  if (Button = TMouseButton.mbLeft) and FSmallPicVisible then
  begin
    if ImageItem <> nil then
    begin
      Margin := FSmallpicMargin;
      if FRoundEdges > 0 then
        Margin := Margin + Round(FRoundEdges * 0.7);
      VisualRect := GetVisualRect(ImageItem);
      L := Round(VisualRect.Left);
      T := Round(VisualRect.Top);
      R := Round(VisualRect.Right);
      B := Round(VisualRect.Bottom);

      if (ImageItem.SmallPicIndex >= 0) and (FSmallPicImageList <> nil) and (ImageItem.SmallPicIndex < FSmallPicImageList.Count) then
      begin
        IconBmp := GetSmallPicBitmap(ImageItem.SmallPicIndex);
        if Assigned(IconBmp) then
        begin
          IconW := IconBmp.Width;
          IconH := IconBmp.Height;

          case FSmallPicPosition of
            spTopLeft:
              begin
                SmallPicRect.Left := L + Margin;
                SmallPicRect.Top := T + Margin;
                SmallPicRect.Right := SmallPicRect.Left + IconW;
                SmallPicRect.Bottom := SmallPicRect.Top + IconH;
              end;
            spTopRight:
              begin
                SmallPicRect.Right := R - Margin;
                SmallPicRect.Top := T + Margin;
                SmallPicRect.Left := SmallPicRect.Right - IconW;
                SmallPicRect.Bottom := SmallPicRect.Top + IconH;
              end;
            spBottomLeft:
              begin
                SmallPicRect.Left := L + Margin;
                SmallPicRect.Bottom := B - Margin;
                SmallPicRect.Top := SmallPicRect.Bottom - IconH;
                SmallPicRect.Right := SmallPicRect.Left + IconW;
              end;
            spBottomRight:
              begin
                SmallPicRect.Right := R - Margin;
                SmallPicRect.Bottom := B - Margin;
                SmallPicRect.Left := SmallPicRect.Right - IconW;
                SmallPicRect.Top := SmallPicRect.Bottom - IconH;
              end;
          end;

          if PtInRect(SmallPicRect, Point(Round(X), Round(Y))) then
          begin
            if Assigned(FOnSmallPicClick) then
              FOnSmallPicClick(Self, ImageItem, ItemIndex);
            if FEnableParticlesOnMouseClick then
              uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);
            Exit;
          end;
        end;
      end;
    end;
  end;

  // ==========================================================
  // 9. DOUBLE CLICK
  // ==========================================================
  if (Button = TMouseButton.mbLeft) and (ssDouble in Shift) then
  begin
    if ImageItem <> nil then
    begin
      // --- SAFETY CHECK: Ignore if Zooming In/Out ---
      // Only trigger if the animation is effectively finished (0.99 or higher)
      // This prevents "snapping" if the user spams double-click.
      if (ImageItem = FSelectedImage) and (ImageItem.ZoomProgress < 0.99) then
        Exit;

      if FSelectedImage <> ImageItem then
        SetSelectedImage(ImageItem, ItemIndex);

      if Assigned(FOnSelectedImageDblClick) then
        FOnSelectedImageDblClick(Self, ImageItem, ItemIndex);
    end;
    if FEnableParticlesOnMouseClick then
      uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);
    Exit;
  end;

  // ==========================================================
  // 10. LEFT CLICK ON IMAGE (Select/Drag)
  // ==========================================================
  if Button = TMouseButton.mbLeft then
  begin
    if Assigned(FOnSelectedItemMouseDown) then
      FOnSelectedItemMouseDown(Self, ImageItem, ItemIndex, Round(X), Round(Y), Button, Shift);

    // 1. FREEFLOAT MODE
    if FFreeFloat then
    begin
      FDraggingImage := True;
      FDraggedImage := ImageItem;
      var VisRect: TRectF;
      VisRect := GetVisualRect(ImageItem);
      FDragOffset.X := Round(X) - Round((VisRect.Left + VisRect.Right) / 2);
      FDragOffset.Y := Round(Y) - Round((VisRect.Top + VisRect.Bottom) / 2);
      if FSelectedImage <> ImageItem then
        SetSelectedImage(ImageItem, ItemIndex);
      if FEnableParticlesOnMouseClick then
        uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);
    end
    else // SORTED LAYOUT MODE
    begin
      // Change selection?
      if FSelectedImage <> ImageItem then
      begin
        if FSelectedImage <> nil then
        begin
          FSelectedImage.IsSelected := False;
          if FSelectedImage = FWasSelectedItem then
            FWasSelectedItem := nil;
        end;
        SetSelectedImage(ImageItem, ItemIndex);
      end;


      // ==========================================================
      // DRAG ONLY WHEN SELECTED MOVABLE IS ENABLED
      // In Sorted mode dragging is bound to SelectedMovable; any image
      // can be moved as long as it is selected, not zoomed to fill and
      // no handle or info panel was hit (those cases already exited above).
      // ==========================================================
      if FSelectedMovable and (not FIsZoomedToFill) and (ImageItem = FSelectedImage) and ImageItem.Visible then
      begin
        FDraggingSelected := True;
        FDragOffset.X := Round(X) - ((ImageItem.CurrentRect.Left + ImageItem.CurrentRect.Right) div 2);
        FDragOffset.Y := Round(Y) - ((ImageItem.CurrentRect.Top + ImageItem.CurrentRect.Bottom) div 2);
      end
      else if FSelectedImage = ImageItem then
      begin
         // Selected but not dragging (new selection or breathing update)
        if (not FDraggingImage) then
          FBreathingPhase := FBreathingPhase - 0.4;
      end;
    end;


    // ==========================================================
    // === DELETE LOGIC
    // ==========================================================
    // Check if property is enabled and Image is selected
    if FDeleteClicked and (FSelectedImage <> nil) then
    begin
      if ImageItem = FSelectedImage then
      begin
        //animated destroy
        // DoAnimateBoom(ImageItem, False);
        ExitAliveHighlighter;
        if (FSelectedImage.FImageIndex >= 0) and (FSelectedImage.FImageIndex < FAllFiles.Count) then
        begin
          FAllFiles.Delete(FSelectedImage.FImageIndex);
          FAllCaptions.Delete(FSelectedImage.FImageIndex);
          FAllPaths.Delete(FSelectedImage.FImageIndex);
          FAllHints.Delete(FSelectedImage.FImageIndex);
          FAllSmallPicIndices.Delete(FSelectedImage.FImageIndex);
        end;

        uSkFlowEffects.SpawnParticles(FParticles, X, Y, 200, uSkFlowEffects.GetDominantColor(FSelectedImage.FSkImage));

        // Remove from Visual List (FImages)
        FImages.Delete(FImages.IndexOf(FSelectedImage));

        // Reset State (Clear Selection)
        FSelectedImage := nil;
        FCurrentSelectedIndex := -1;
        FHotItem := nil;
        Hint := '';

        // Trigger layout recalculation
        CalculateLayout;
        Repaint;

        // Exit immediately, do NOT run SelectNextImage / Hot tracking
        Exit;
      end;
    end;
  end;

  // ==========================================================
  // 11. PARTICLES ON CLICK (Final)
  // ==========================================================
  if FEnableParticlesOnMouseClick then
    if (Button = TMouseButton.mbLeft) and (ImageItem <> nil) then
      uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);

  inherited MouseDown(Button, Shift, X, Y);
end;

procedure TSkFlowmotion.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Single);
var
  ImageUnderCursor: TImageItem;
  TargetAngle: Single;
begin
  if FisClearing or FInFallAnimation then
    Exit;

  // ==========================================================
  // 0. RESET GESTURE
  // ==========================================================
  FGestureActive := False;

   // ==========================================================
  // FEATURE: MIDDLE CLICK
  // ==========================================================
  if (Button = TMouseButton.mbMiddle) then
  begin
    // >>> CHECK PROPERTY <<<
    if FShowInfoOnMiddleClick then
    begin
      if Assigned(FSelectedImage) then
      begin
        var VisRect: TRectF;
        var L, T, R, B: Integer;
        var HandleRect: TRect;
        var CheckPt: TPointF;
        var HitAngle: Single;

        VisRect := GetVisualRect(FSelectedImage);
        L := Round(VisRect.Left);
        T := Round(VisRect.Top);
        R := Round(VisRect.Right);
        B := Round(VisRect.Bottom);
        HandleRect := GetRotateHandleRect(rect(L, T, R, B));

        // --- CHECK ROTATE HANDLE ---
        HitAngle := FSelectedImage.FActualRotation;
        if FBreathingEnabled and BreathRotationEnabled and (Abs(HitAngle) > 0.1) then
          HitAngle := HitAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);

        CheckPt := GetLocalPoint(TPointF.Create(X, Y), VisRect, HitAngle);

        if PtInRect(HandleRect, Point(Round(CheckPt.X), Round(CheckPt.Y))) then
        begin
          // Handle Clicked -> Reset Rotation
          if FIsRotating then
            FIsRotating := False;

          TargetAngle := FStartingAngle;
          if TargetAngle = -1 then
            TargetAngle := 0;
          FSelectedImage.FTargetRotation := TargetAngle;
          if FEnableParticlesOnMouseClick then
            uSkFlowEffects.SpawnParticles(FParticles, X, Y, 20, FParticleColor);
          Exit;
        end;

        // --- CHECK IMAGE BODY ---
        if GetImageAtPoint(X, Y) = FSelectedImage then
        begin
          // Image Body Clicked -> Toggle Info Panel
          ShowInfoPanel(FSelectedImage);
          Exit;
        end;
      end;
    end;
    Exit;
  end;


  // ==========================================================
  // 1. Handle Rotation Stop (Left Button Release)
  // ==========================================================
  if FIsRotating then
  begin
    if Assigned(FSelectedImage) then
      FSelectedImage.FTargetRotation := FSelectedImage.FActualRotation;
    FIsRotating := False;
    MouseMove(Shift, X, Y);
    if Assigned(FSelectedImage) then
    begin
      FSelectedImage.FGlitchIntensity := 1.0;
      if FEnableParticlesOnMouseClick then
        uSkFlowEffects.SpawnParticles(FParticles, X, Y, 50, TAlphaColors.Red);

    end;
    Exit;
  end;

  if (Button = TMouseButton.mbLeft) then
  begin
    // 2. Stop FreeFloat Dragging
    if FDraggingImage then
    begin
      FDraggingImage := False;
      if FDraggedImage <> nil then
      begin
        FDraggedImage.FHotZoomTarget := 1.0;
        FDraggedImage := nil;
      end;
      ImageUnderCursor := GetImageAtPoint(X, Y);
      if (ImageUnderCursor <> nil) then
      begin
        FHotItem := ImageUnderCursor;
        StartAnimationThread;
      end;
      // === DEFERRED LAYOUT RECALCULATION AFTER THE DRAG ===
      // The layout was skipped on every mouse move to avoid drag lag,
      // so run it once here to let surrounding items settle around the
      // new position (only needed when space must be kept for zoomed items).
      if FKeepSpaceforZoomed then
        CalculateLayout;
    end;

    // 3. Stop Selected Image Dragging
    if FDraggingSelected then
    begin
      FDraggingSelected := False;
      if FSelectedImage <> nil then
        FSelectedImage.FHotZoomTarget := 1.0;
      ImageUnderCursor := GetImageAtPoint(X, Y);
      if (ImageUnderCursor = FSelectedImage) and (FSelectedImage <> nil) then
      begin
        FHotItem := FSelectedImage;
        StartAnimationThread;
      end;
      // === DEFERRED LAYOUT RECALCULATION AFTER THE DRAG ===
      // The layout was skipped on every mouse move to avoid drag lag,
      // so run it once here to let surrounding items settle around the
      // new position (only needed when space must be kept for zoomed items).
      if FKeepSpaceforZoomed then
        CalculateLayout;
    end;

   //Tactile feedback
    if FSelectedImage <> nil then
    begin
      if FSelectedImage.FHotZoom >= 1.1 then
        FSelectedImage.FHotZoomTarget := FSelectedImage.FHotZoom - 0.02;
      FBreathingPhase := FBreathingPhase - 0.4;
    end;
  end;
  inherited MouseUp(Button, Shift, X, Y);
end;

procedure TSkFlowmotion.MouseMove(Shift: TShiftState; X, Y: Single);
var
  CurrentAngle: Single;
  ImageItem: TImageItem;
  NewHot: TImageItem;
  NewCenterX, NewCenterY: Integer;
  CenterP: TPointF;
  HandleRect: TRect;
  VisualRect: TRectF;
  CheckPt: TPointF;
  L, T, R, B: Integer;
  // --- VARIABLES FOR ACTIVATION ZONE SCALING ---
  SelectedCenter: TPointF;
  NearestZoneDist: Single;
  ScaleFactor: Single;
  ScaleDistance: Single;
  iZone: Integer;
  ZoneRect: TRectF;
  ZoneCenter: TPointF;
  // --- LOCAL VARS ---
  DrawAngle: Single;
  HandleSize: Single;
  Margin: Integer;
  ActDir: TInfoPanelDirection;
  LocalHitRect: TRect;
  HitTestRect: TRect;
  LocalPt: TPointF;
  SafeY_Top, SafeY_Bottom, SafeX_Left, SafeX_Right: Single;
  LocalHitRectF: TRectF;
  TriggerZoom: Boolean;
  TriggerPanel: Boolean;
  ActualDir: TInfoPanelDirection;
  SwipeDist: Single;
  CheckAngle: Single;
  BestCandidateZoom: Double;
  DrawRect: TRectF;
  P: TPointF;
  BestCandidate: TImageItem;
  i: Integer;
  Item: TImageItem;
  TargetAngle: Single;
  ImgItem: TImageItem;
  VisRect: TRectF;
  DragRect: TRect;
  ZoomingSelectedToCenter: Boolean;
begin
  if FisClearing or FInFallAnimation then
    Exit;

  ScaleDistance := 380.0;

    // ==========================================================
    // GESTURE LOGIC: Check for Swipes (Show Info Panel)
    // ==========================================================
    // ONLY RUNS IF WE STARTED A CLICK IN MOUSEDOWN and Fullscreen
  if FGestureActive and Assigned(FSelectedImage) and (FIsZoomedToFill or (not SelectedMovable)) then
  begin
    SwipeDist := 200.0; // How many pixels to swipe
    TriggerPanel := False;
    TriggerZoom := False;

      // Resolve Auto Direction (Portrait vs Landscape)
    ActualDir := FInfoPanelDirection;
    if ActualDir = ipdAuto then
    begin
      if FSelectedImage.CurrentRect.Width > FSelectedImage.CurrentRect.Height then
        ActualDir := ipdRight // Landscape -> Panel Right
      else
        ActualDir := ipdBottom; // Portrait -> Panel Bottom
    end;

      // Check Swipes based on Direction and State (Open vs Closed)
      // Logic: We check to delta (Difference) from Start Point

      // --- PANEL OPEN LOGIC (When currently closed) ---
    if not FSelectedImage.FIsInfoShowing then
    begin
      case ActualDir of
        ipdLeft:
          begin  // Panel Left.  Swipe Right (X Increases) to open.
            if (X - FGestureStartPos.X) > SwipeDist then
              TriggerPanel := True;

              // Secondary Axis (Vertical) for Zoom
            if (FGestureStartPos.Y - Y) > SwipeDist then
            begin
              FIsGestureZoomed := not FIsGestureZoomed;
              TriggerZoom := True;
            end;
          end;
        ipdRight:
          begin // Panel Right. Swipe Left (X Decreases) to open.
            if (FGestureStartPos.X - X) > SwipeDist then
              TriggerPanel := True;

              // Secondary Axis (Vertical) for Zoom
            if (FGestureStartPos.Y - Y) > SwipeDist then
            begin
              FIsGestureZoomed := not FIsGestureZoomed;
              TriggerZoom := True;
            end;
          end;
        ipdTop:
          begin// Panel Top.   Swipe Down (Y Increases) to open.
            if (Y - FGestureStartPos.Y) > SwipeDist then
              TriggerPanel := True;

              // Secondary Axis (Horizontal) for Zoom
              // Swipe RIGHT to Zoom In
            if (X - FGestureStartPos.X) > SwipeDist then
            begin
              FIsGestureZoomed := not FIsGestureZoomed;
              TriggerZoom := True;
            end;
          end;
        ipdBottom:
          begin // Panel Bottom. Swipe Up (Y Decreases) to open.
            if (FGestureStartPos.Y - Y) > SwipeDist then
              TriggerPanel := True;

              // Secondary Axis (Horizontal) for Zoom
            if (X - FGestureStartPos.X) > SwipeDist then
            begin
              FIsGestureZoomed := not FIsGestureZoomed;
              TriggerZoom := True;
            end;
          end;
      end;
    end
      // --- PANEL HIDE LOGIC (When currently open) ---
    else // FIsInfoShowing is True
    begin
      case ActualDir of
        ipdLeft:
          begin  // Panel Left. Swipe Left (X Decreases) to HIDE (Opposite of Open).
            if (FGestureStartPos.X - X) > SwipeDist then
              TriggerPanel := True;
          end;
        ipdRight:
          begin // Panel Right. Swipe Right (X Increases) to HIDE.
            if (X - FGestureStartPos.X) > SwipeDist then
              TriggerPanel := True;
          end;
        ipdTop:
          begin// Panel Top. Swipe Up (Y Decreases) to HIDE.
            if (FGestureStartPos.Y - Y) > SwipeDist then
              TriggerPanel := True;
          end;
        ipdBottom:
          begin // Panel Bottom. Swipe Down (Y Increases) to HIDE.
            if (Y - FGestureStartPos.Y) > SwipeDist then
              TriggerPanel := True;
          end;
      end;
    end;

      // Handle Actions
    if TriggerPanel then
    begin
      ShowInfoPanel(FSelectedImage); // Toggle (Hide)
      if FEnableParticlesOnMouseClick then
        uSkFlowEffects.SpawnParticles(FParticles, X, Y, 50, TAlphaColors.Red);

      FGestureActive := False; // Stop tracking
    end
    else if TriggerZoom then
    begin
        // If Zoomed, Spawn particles
      if FIsGestureZoomed and FEnableParticlesOnMouseClick then
        uSkFlowEffects.SpawnParticles(FParticles, X, Y, 30, TAlphaColors.White);

      FGestureActive := False; // Stop tracking
    end;
  end;

  // --- 1. ROTATION (Active) ---
  if not FIsZoomedToFill then
    if FIsRotating and Assigned(FRotatingImage) then
    begin
      CenterP := TPointF.Create((FRotatingImage.CurrentRect.Left + FRotatingImage.CurrentRect.Right) / 2, (FRotatingImage.CurrentRect.Top + FRotatingImage.CurrentRect.Bottom) / 2);
      CurrentAngle := ArcTan2(Y - CenterP.Y, X - CenterP.X) * (180 / Pi);
      FRotatingImage.FActualRotation := FRotatingImage.FActualRotation + (CurrentAngle - FLastMouseAngle);
      FLastMouseAngle := CurrentAngle;

      // Glitch while rotating
      FRotatingImage.FGlitchIntensity := 1.0;

      Cursor := crSizeNWSE;
      Repaint;
      Exit;
    end;

if (not FFreeFloat) and (not FSelectedMovable) then
begin
  FDraggingImage := False;
  FDraggingSelected := False;
end;


  // --- 2. DRAGGING FREEFLOAT ---
  if FFreeFloat and FDraggingImage and (FDraggedImage <> nil) then
  begin


    ImageItem := FDraggedImage;
    NewCenterX := Round(X) - FDragOffset.X;
    NewCenterY := Round(Y) - FDragOffset.Y;
    with ImageItem.TargetRect do
      ImageItem.TargetRect := Rect(NewCenterX - (Right - Left) div 2, NewCenterY - (Bottom - Top) div 2, NewCenterX + (Right - Left) div 2, NewCenterY + (Bottom - Top) div 2);

    // === KEEP THE DRAGGED RECT INSIDE THE CONTROL BOUNDS ===
    DragRect := ImageItem.TargetRect;
    if DragRect.Left < 0 then
      OffsetRect(DragRect, -DragRect.Left, 0);
    if DragRect.Top < 0 then
      OffsetRect(DragRect, 0, -DragRect.Top);
    if DragRect.Right > Trunc(Width) then
      OffsetRect(DragRect, Trunc(Width) - DragRect.Right, 0);
    if DragRect.Bottom > Trunc(Height) then
      OffsetRect(DragRect, 0, Trunc(Height) - DragRect.Bottom);
ImageItem.StartRect := DragRect;
ImageItem.TargetRect := DragRect;
ImageItem.CurrentRect := DragRect;
ImageItem.AnimationProgress := 1.0;
ImageItem.Animating := False;
ImageItem.FHotZoom := 1.0;
ImageItem.FHotZoomTarget := 1.0;
ImageItem.FHasCustomPos := True;


    // Mark the item as manually positioned so later layout runs keep it here
    ImageItem.FHasCustomPos := True;
    ImageItem.CurrentRect := ImageItem.TargetRect;

    // === NO LAYOUT RECALCULATION DURING THE DRAG ===
    // Calculating the layout on every mouse move causes visible drag lag.
    // The item position is updated directly above; any surrounding
    // recalculation is deferred to MouseUp.

    Repaint;
    Exit;
  end;

  // --- 3. DRAGGING SELECTED (Sorted or FreeFloat Selected) ---
  // Note: In Sorted mode, we usually drag to re-position. In FreeFloat, same logic.
  if FDraggingSelected and (FSelectedImage <> nil) then
  begin
    ImageItem := FSelectedImage;
    if ImageItem.ZoomProgress < 0.99 then
      Exit;

    NewCenterX := Round(X) - FDragOffset.X;
    NewCenterY := Round(Y) - FDragOffset.Y;
    with ImageItem.CurrentRect do
      DragRect := Rect(NewCenterX - (Right - Left) div 2, NewCenterY - (Bottom - Top) div 2, NewCenterX + (Right - Left) div 2, NewCenterY + (Bottom - Top) div 2);

    // === KEEP THE DRAGGED RECT INSIDE THE CONTROL BOUNDS ===
    // Clamp the new target so the image never leaves the visible area.
    if DragRect.Left < 0 then
      OffsetRect(DragRect, -DragRect.Left, 0);
    if DragRect.Top < 0 then
      OffsetRect(DragRect, 0, -DragRect.Top);
    if DragRect.Right > Trunc(Width) then
      OffsetRect(DragRect, Trunc(Width) - DragRect.Right, 0);
    if DragRect.Bottom > Trunc(Height) then
      OffsetRect(DragRect, 0, Trunc(Height) - DragRect.Bottom);

    // Mark the item as manually positioned so CalculateLayoutSorted keeps it here
    ImageItem.StartRect := DragRect;
    ImageItem.TargetRect := DragRect;
    ImageItem.CurrentRect := DragRect;
    ImageItem.AnimationProgress := 1.0;
    ImageItem.Animating := False;
    ImageItem.FHotZoom := 1.0;
    ImageItem.FHotZoomTarget := 1.0;
    ImageItem.FHasCustomPos := True;

    // === NO LAYOUT RECALCULATION DURING THE DRAG ===
    // Calculating the layout on every mouse move causes visible drag lag.
    // The item position is updated directly above; any surrounding
    // recalculation is deferred to MouseUp.

    Repaint;

    // ==========================================================
    // ACTIVATION ZONE SCALING (Proximity Effect)
    // ==========================================================
    if (Length(FActivationZones) > 0) then
    begin
      // Get center of image we are dragging
      SelectedCenter := TPointF.Create((ImageItem.CurrentRect.Left + ImageItem.CurrentRect.Right) / 2, (ImageItem.CurrentRect.Top + ImageItem.CurrentRect.Bottom) / 2);

      // Find distance to nearest zone center
      NearestZoneDist := 99999;
      for iZone := 0 to High(FActivationZones) do
      begin
        ZoneRect := FActivationZones[iZone].Rect;
        ZoneCenter := TPointF.Create((ZoneRect.Left + ZoneRect.Right) / 2, (ZoneRect.Top + ZoneRect.Bottom) / 2);
        if Hypot(SelectedCenter.X - ZoneCenter.X, SelectedCenter.Y - ZoneCenter.Y) < NearestZoneDist then
          NearestZoneDist := Hypot(SelectedCenter.X - ZoneCenter.X, SelectedCenter.Y - ZoneCenter.Y);
      end;

      // Apply scaling based on distance (Closer = Smaller)
      if NearestZoneDist < ScaleDistance then
      begin
        ScaleFactor := 0.9 + 0.1 * (NearestZoneDist / ScaleDistance); // Scales from 1.0 down to 0.9
        ImageItem.FHotZoom := ScaleFactor;
        ImageItem.FHotZoomTarget := ScaleFactor; // Keep it there
      end
      else
      begin
        // Reset if not in zone
        if Abs(ImageItem.FHotZoom - 1.0) > 0.01 then
        begin
          ImageItem.FHotZoomTarget := 1.0;
          //ImageItem.FHotZoom := 1.0; // Force reset
        end;
      end;
    end;

    Exit;
  end;


  // ==========================================================
  // 4. HOT TRACKING
  // ==========================================================
  // 4. HOT TRACKING
  // ==========================================================
  // ==========================================================
  // NO HOT TRACKING WHILE THE SELECTED IMAGE FLIES TO CENTER
  // While ZoomSelectedtoCenter is active and the selected image has not
  // reached the center yet (ZoomProgress < 0.99), hovering must not change
  // the hot item or set FHotZoomTarget to FHotZoomMaxFactor, otherwise the
  // fly-in animation is disturbed.
  // ==========================================================
  ZoomingSelectedToCenter := (FSelectedImage <> nil) and FZoomSelectedtoCenter and (FSelectedImage.ZoomProgress < 0.99);
  NewHot := GetImageAtPoint(X, Y);
  //not at zooming back from just max zoomed
  if not ZoomingSelectedToCenter and not (Assigned(FWasSelectedItem) and (NewHot = FWasSelectedItem) and (FSelectedImage = nil) and ((FWasSelectedItem.ZoomProgress > 0.001) or (FWasSelectedItem.Animating))) then
    if (NewHot <> FHotItem) then
    begin
      if (NewHot <> nil) and Assigned(FOnImageMouseEnter) then
        FOnImageMouseEnter(Self, NewHot, FImages.IndexOf(NewHot));
      if (FHotItem <> nil) and (NewHot <> FHotItem) and Assigned(FOnImageMouseLeave) then
        FOnImageMouseLeave(Self, FHotItem, FImages.IndexOf(FHotItem));
      FHotItem := NewHot;
      // ==========================================================
      // DISABLE HOTZOOM ON ZOOMING SELECTED IMAGE
      // ==========================================================
      if (FHotItem <> nil) then
      begin
        if (FHotItem = FSelectedImage) and (FHotItem.ZoomProgress < 0.99) then
        begin
          // Do NOT set HotZoomTarget. Leave it at 1.0 (or whatever current state).
          // Just ensure the animation loop is running (it will be due to Zoom).
          // Explicitly do nothing here to prevent the 'pop' effect.
        end
        else
        begin
          // Normal case: Apply HotZoom
          if ShowHint and (FHotItem.Hint <> '') then
            Hint := FHotItem.Hint
          else
            Hint := '';
          FHotItem.FHotZoomTarget := FHotZoomMaxFactor;
          StartAnimationThread;
        end;
      end;
    end
    else if (NewHot = nil) and (FHotItem <> nil) then
    begin
      if (FHotItem = FSelectedImage) then
      begin
        // Target the "Low" breathing state.
        // Formula from PerformAnimationUpdate: 1.02 + (Amplitude * 0.2 * -1.0)
        // This ensures it glides down to the bottom of the breath.
        FHotItem.FHotZoomTarget := 1.02 - (BREATHING_AMPLITUDE * 0.2);
      end
      else
      begin
        // Normal items shrink back to 1.0
        FHotItem.FHotZoomTarget := 1.0;
      end;
      FHotItem := nil;
      Hint := '';
      StartAnimationThread;
    end;

  // ==========================================================
  // 5. CHECK ROTATION HANDLE, INFO PANEL & INDICATOR
  // ==========================================================
  // We calculate VisualRect and DrawAngle ONCE here.
  // These values are valid for the entire Selected Image block below.
  if FRotationAllowed and Assigned(FSelectedImage) then
  begin
    // --- CALCULATE ONCE ---
    VisualRect := GetVisualRect(FSelectedImage);
    DrawAngle := FSelectedImage.FActualRotation;
    if FBreathingEnabled and BreathRotationEnabled and (Abs(DrawAngle) > 0.1) then
      DrawAngle := DrawAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);

    L := Round(VisualRect.Left);
    T := Round(VisualRect.Top);
    R := Round(VisualRect.Right);
    B := Round(VisualRect.Bottom);
    HandleRect := GetRotateHandleRect(rect(L, T, R, B));

    // --- 5. CHECK ROTATION HANDLE HOVER ---
    CheckPt := GetLocalPoint(TPointF.Create(X, Y), VisualRect, DrawAngle);

    // >>> INFLATE HIT AREA FOR HOVER CURSOR <<<
    HitTestRect := HandleRect;
    InflateRect(HitTestRect, FRotateHandleSize, FRotateHandleSize);

    if not FIsZoomedToFill then
      if PtInRect(HitTestRect, Point(Round(CheckPt.X), Round(CheckPt.Y))) then
      begin
        Cursor := crSizeNWSE;
        FSelectedImage.FHotZoomTarget := 1.0;
        FIsMouseOverHandle := True;
        // We do NOT Exit here, we must check Info Indicator too!
      end
      else
      begin
        FIsMouseOverHandle := False;
      end;
  end;

  // ==========================================================
  // 6. CHECK INFO INDICATOR HOVER (Reusing VisualRect/DrawAngle if available)
  // ==========================================================
  if Assigned(FSelectedImage) and (FSelectedImage.InfoText <> '') and (not FSelectedImage.FIsInfoShowing) and FShowInfoIndicator then
  begin
    // If we didn't calculate VisualRect above (e.g. Rotation disabled), calculate it now.
    if VisualRect.IsEmpty then
    begin
      VisualRect := GetVisualRect(FSelectedImage);
      DrawAngle := FSelectedImage.FActualRotation;
      if FBreathingEnabled and BreathRotationEnabled and (Abs(DrawAngle) > 0.1) then
        DrawAngle := DrawAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);
    end;

    // === TRANSFORM MOUSE TO LOCAL SPACE ===
    LocalPt := GetLocalPoint(TPointF.Create(X, Y), VisualRect, DrawAngle);

    // === DETERMINE DIRECTION & STRIP BOUNDS ===
    ActDir := FInfoPanelDirection;
    if ActDir = ipdAuto then
    begin
      if VisualRect.Width > VisualRect.Height then
        ActDir := ipdRight
      else
        ActDir := ipdBottom;
    end;

    FIsMouseOverInfoIndicator := False; // Reset

    // Define Local Hit Strip
    case ActDir of
      ipdLeft:
        LocalHitRect := Rect(Round(VisualRect.Left), Round(VisualRect.Top), Round(VisualRect.Left + 30), Round(VisualRect.Bottom));
      ipdRight:
        LocalHitRect := Rect(Round(VisualRect.Right - 30), Round(VisualRect.Top), Round(VisualRect.Right), Round(VisualRect.Bottom));
      ipdTop:
        LocalHitRect := Rect(Round(VisualRect.Left), Round(VisualRect.Top), Round(VisualRect.Right), Round(VisualRect.Top + 30));
      ipdBottom:
        LocalHitRect := Rect(Round(VisualRect.Left), Round(VisualRect.Bottom - 30), Round(VisualRect.Right), Round(VisualRect.Bottom));
    end;

    // === PERFORM HIT TEST ===
    if PtInRect(LocalHitRect, Point(Round(LocalPt.X), Round(LocalPt.Y))) then
      FIsMouseOverInfoIndicator := True;
  end
  else
    FIsMouseOverInfoIndicator := False;

  if FIsMouseOverHandle then
    Exit;

  // --- 7. CURSOR DEFAULTS (Priority 2) ---
  if FHotItem <> nil then
    Cursor := crHandPoint
  else
    Cursor := crDefault;
end;

procedure TSkFlowmotion.KeyDown(var Key: Word; var KeyChar: WideChar; Shift: TShiftState);
begin
  if AnimationsRunning then
    Exit;
  case Key of
    vkLeft, vkUp:
      SelectPreviousImage;
    vkRight, vkDown:
      SelectNextImage;
    vkReturn:
      if (FSelectedImage <> nil) and Assigned(FOnSelectedImageDblClick) then
        FOnSelectedImageDblClick(Self, FSelectedImage, FCurrentSelectedIndex);
    vkEscape:
      SetSelectedImage(nil, -1);
    vkHome:
      if FImages.Count > 0 then
        SetSelectedImage(TImageItem(FImages[0]), 0);
    vkEnd:
      if FImages.Count > 0 then
        SetSelectedImage(TImageItem(FImages[FImages.Count - 1]), FImages.Count - 1);
  end;
  inherited KeyDown(Key, KeyChar, Shift);
end;
// -----------------------------------------------------------------------------
// HELPER FOR ROTATION MATH
// -----------------------------------------------------------------------------
// Transforms a screen point (P) into the local coordinate system of a rotated rect

function TSkFlowmotion.GetLocalPoint(const P: TPointF; const Rect: TRectF; AngleDeg: Single): TPointF;
var
  Center, D: TPointF;
  Rad, CosA, SinA: Single;
begin
  Center.X := (Rect.Left + Rect.Right) / 2;
  Center.Y := (Rect.Top + Rect.Bottom) / 2;

  // Vector from center to point
  D.X := P.X - Center.X;
  D.Y := P.Y - Center.Y;

  // Inverse rotation matrix
  Rad := -AngleDeg * (PI / 180);
  CosA := Cos(Rad);
  SinA := Sin(Rad);

  // Rotate vector
  Result.X := D.X * CosA - D.Y * SinA;
  Result.Y := D.X * SinA + D.Y * CosA;

  // Translate back
  Result.X := Result.X + Center.X;
  Result.Y := Result.Y + Center.Y;
end;
// -----------------------------------------------------------------------------
// NAVIGATION HELPERS
// -----------------------------------------------------------------------------

// -----------------------------------------------------------------------------
// SMART NAVIGATION (Spatial SelectNorth/South/etc.)
// --------------------------------------------------------------

function TSkFlowmotion.GetSpatialCandidate(CurrentImage: TImageItem; const Action: TSmartImageAction): TImageItem;
var
  CurrentIndex, TargetIndex: Integer;
  CurrentRow, CurrentCol: Integer;
  TargetRow, TargetCol: Integer;
  NumCols: Integer;
  i: Integer;
  Item: TImageItem;
  FirstItemY: Single; // We ONLY use this to detect the Row Change
begin
  Result := nil;
  if FImages.Count = 0 then
    Exit;

  // 1. GET CURRENT INDEX
  CurrentIndex := FImages.IndexOf(CurrentImage);
  if CurrentIndex = -1 then
    Exit;

  // 2. CALCULATE NUMBER OF COLUMNS (Pure Index Logic)
  // We iterate by Index. The moment the Y position changes, we are in Row 2.
  // The Index at that moment IS our Column Count.
  NumCols := FImages.Count; // Default (single row)

  if FImages.Count > 1 then
  begin
    // Get Y of the very first item (Index 0)
    FirstItemY := TImageItem(FImages[0]).TargetRect.Top; // Only reading Y to detect row break

    for i := 1 to FImages.Count - 1 do
    begin
      Item := TImageItem(FImages[i]);
      if not Assigned(Item) then
        Continue;

      // If this item is lower than the first one, we hit Row 2
      if Item.TargetRect.Top > FirstItemY then
      begin
        NumCols := i; // 'i' is the count of items in Row 1
        Break;
      end;
    end;
  end;

  // 3. CALCULATE CURRENT GRID POSITION (Pure Math)
  CurrentRow := CurrentIndex div NumCols;
  CurrentCol := CurrentIndex mod NumCols;

  // 4. CALCULATE TARGET GRID POSITION
  TargetRow := CurrentRow;
  TargetCol := CurrentCol;

  case Action of
    siaSelectNorth:
      TargetRow := CurrentRow - 1;
    siaSelectSouth:
      TargetRow := CurrentRow + 1;
    siaSelectWest:
      TargetCol := CurrentCol - 1;
    siaSelectEast:
      TargetCol := CurrentCol + 1;
  else
    Exit;
  end;

  // 5. CONVERT TARGET GRID BACK TO INDEX
  TargetIndex := (TargetRow * NumCols) + TargetCol;

  // 6. VALIDATE AND RETURN
  if (TargetIndex >= 0) and (TargetIndex < FImages.Count) then
    Result := TImageItem(FImages[TargetIndex]);
end;

procedure TSkFlowmotion.SelectNorth;
var
  Candidate: TImageItem;
  StartItem: TImageItem;
begin
  // 1. DETERMINE START POINT
  // If nothing selected, start from Top-Left (Index 0)
  if Assigned(FSelectedImage) then
    StartItem := FSelectedImage
  else if (FImages.Count > 0) then
    StartItem := TImageItem(FImages[0])
  else
    Exit; // No images at all

  // 2. FIND CANDIDATE
  Candidate := GetSpatialCandidate(StartItem, siaSelectNorth);

  // 3. SELECT IF FOUND
  if Assigned(Candidate) then
    SetSelectedImage(Candidate, FImages.IndexOf(Candidate));
end;

procedure TSkFlowmotion.SelectSouth;
var
  Candidate: TImageItem;
  StartItem: TImageItem;
begin
  if Assigned(FSelectedImage) then
    StartItem := FSelectedImage
  else if (FImages.Count > 0) then
    StartItem := TImageItem(FImages[0])
  else
    Exit;

  Candidate := GetSpatialCandidate(StartItem, siaSelectSouth);

  if Assigned(Candidate) then
    SetSelectedImage(Candidate, FImages.IndexOf(Candidate));
end;

procedure TSkFlowmotion.SelectWest;
var
  Candidate: TImageItem;
  StartItem: TImageItem;
begin
  if Assigned(FSelectedImage) then
    StartItem := FSelectedImage
  else if (FImages.Count > 0) then
    StartItem := TImageItem(FImages[0])
  else
    Exit;

  Candidate := GetSpatialCandidate(StartItem, siaSelectWest);

  if Assigned(Candidate) then
    SetSelectedImage(Candidate, FImages.IndexOf(Candidate));
end;

procedure TSkFlowmotion.SelectEast;
var
  Candidate: TImageItem;
  StartItem: TImageItem;
begin
  if Assigned(FSelectedImage) then
    StartItem := FSelectedImage
  else if (FImages.Count > 0) then
    StartItem := TImageItem(FImages[0])
  else
    Exit;

  Candidate := GetSpatialCandidate(StartItem, siaSelectEast);

  if Assigned(Candidate) then
    SetSelectedImage(Candidate, FImages.IndexOf(Candidate));
end;

function TSkFlowmotion.GetImageAtPoint(X, Y: Single): TImageItem;
var
  i: Integer;
  ImageItem: TImageItem;
  P, CheckPt: TPointF;
  DrawRect: TRectF;
  BestCandidate: TImageItem;
  ImageZoom, BestZoom: Double;
  VisualRect: TRectF;
begin
  P := TPointF.Create(X, Y);
  { 1. SELECTED IMAGE CHECK (Highest Priority) }
  if (FSelectedImage <> nil) and FSelectedImage.Visible then
  begin
    VisualRect := GetVisualRect(FSelectedImage);
    // === CALCULATE HIT ANGLE (Must match Draw) ===
    var HitAngle: Single;
    HitAngle := FSelectedImage.FActualRotation;
    if FBreathingEnabled and BreathRotationEnabled and (Abs(HitAngle) > 0.1) then
      HitAngle := HitAngle + (Sin(FBreathingPhase * 2 * PI) * 1.5);
    // Transform mouse to local space if rotated
    if HitAngle <> 0 then
      CheckPt := GetLocalPoint(P, VisualRect, HitAngle) // Use calculated HitAngle
    else
      CheckPt := P;

    // Inflate slightly for border tolerance
    DrawRect := VisualRect;
    InflateRect(DrawRect, Max(FGlowWidth, FHotTrackWidth), Max(FGlowWidth, FHotTrackWidth));

    if DrawRect.Contains(CheckPt) then
    begin
      Result := FSelectedImage;
      Exit;
    end;
  end;

  { 2. ALL OTHER IMAGES (Z-Order Logic) }
  BestCandidate := nil;
  BestZoom := -1.0;
  for i := 0 to FImages.Count - 1 do
  begin
    ImageItem := TImageItem(FImages[i]);
    if not ImageItem.Visible or (ImageItem = FSelectedImage) then
      Continue;

    VisualRect := GetVisualRect(ImageItem);

    // Transform mouse to local space if rotated
    if ImageItem.ActualRotation <> 0 then
      CheckPt := GetLocalPoint(P, VisualRect, ImageItem.ActualRotation)
    else
      CheckPt := P;

    { Calculate Hit Rect with Border }
    DrawRect := VisualRect;
    if (ImageItem.FHotZoom > 1.01) or (ImageItem = FHotItem) then
      InflateRect(DrawRect, FHotTrackWidth, FHotTrackWidth);

    { Check Hit and Z-Order }
    if DrawRect.Contains(CheckPt) then
    begin
      if ImageItem.FHotZoom < 1.0 then
        ImageZoom := 1.0
      else
        ImageZoom := ImageItem.FHotZoom;

      { Pick the one with highest zoom (on top) }
      if (ImageZoom > BestZoom) then
      begin
        BestCandidate := ImageItem;
        BestZoom := ImageZoom;
      end
      else if (BestCandidate <> nil) and (ImageZoom = BestZoom) and (VisualRect.Width > 0) and (VisualRect.Height > 0) and (VisualRect.Width > GetVisualRect(BestCandidate).Width) then
      begin
        { Same zoom level: prefer the visually larger item underneath the cursor }
        BestCandidate := ImageItem;
      end;
    end;
  end;
  Result := BestCandidate;
end;

procedure TSkFlowmotion.ResetAllRotations;
var
  i: Integer;
begin
  // Iterate all visible images on current page
  for i := 0 to FImages.Count - 1 do
  begin
    // Set target rotation to 0 degrees (Straight Up)
    TImageItem(FImages[i]).FTargetRotation := 0;
  end;
  // Redraw to show changes immediately
  Repaint;
end;

procedure TSkFlowmotion.SelectNextImage;
begin
  if FPageChangeInProgress then
    Exit;

  if FInFallAnimation then
    Exit;

  if FCurrentSelectedIndex < FImages.Count - 1 then
  begin
    SetSelectedImage(TImageItem(FImages[FCurrentSelectedIndex + 1]), FCurrentSelectedIndex + 1);
  end
  else if (FCurrentPage < GetPageCount - 1) then
  begin
    NextPage;
    if FImages.Count > 0 then
      SetSelectedImage(TImageItem(FImages[0]), 0);
  end;
end;

procedure TSkFlowmotion.SelectPreviousImage;
begin
  if FPageChangeInProgress then
    Exit;

  if FInFallAnimation then
    Exit;

  if FCurrentSelectedIndex > 0 then
  begin
    SetSelectedImage(TImageItem(FImages[FCurrentSelectedIndex - 1]), FCurrentSelectedIndex - 1);
  end
  else if FCurrentPage > 0 then
  begin
    PrevPage;
    if FImages.Count > 0 then
      SetSelectedImage(TImageItem(FImages[FImages.Count - 1]), FImages.Count - 1);
  end;
end;
// -----------------------------------------------------------------------------
// SELECTED IMAGE LOGIC
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.SetSelectedImage(ImageItem: TImageItem; Index: Integer);
var
  OldSelected: TImageItem;
begin
  if ImageItem = nil then
    FHotItem := nil;
  { Prevent flickering: Don't interrupt mid-zoom }
  if (ImageItem = nil) and (FSelectedImage <> nil) and (FSelectedImage.ZoomProgress > 0.1) and (FSelectedImage.ZoomProgress < 1) then
    Exit;
  if FSelectedImage = ImageItem then
    Exit;

  // --- HIGHLIGHTER LOGIC: EXIT IF TARGET CHANGES ---
  // If we are highlighting something, and that something is about to lose selection (or change),
  // we should probably stop the highlighter or let it re-target.
  // Simple logic: If we deselect an image, exit highlighter.
  if (FAliveHighlighter <> nil) and (FAliveHighlighter.Active) then
    ExitAliveHighlighter;

  OldSelected := FSelectedImage;
  { --- 1. Handle OLD selection (Zoom Out animation) --- }
  if OldSelected <> nil then
  begin
    OldSelected.IsSelected := False;
    OldSelected.FCachedTextHash := 0;
    //if OldSelected.FIsInfoShowing then
    //  OldSelected.FIsInfoShowing := False;
    { Reset zoom for smooth exit }
    if OldSelected.FHotZoom >= 1 then
      OldSelected.FHotZoomTarget := 1.1;
  end;
  FWasSelectedItem := FSelectedImage;
  if FWasSelectedItem <> nil then
  begin
    FWasSelectedItem.FAnimating := True;
    FIsZoomedToFill := False;

    if FWasSelectedItem = FHotItem then
      FWasSelectedItem.FHotZoomTarget := 1.0;
    { Start Zoom Out animation }
    StartZoomAnimation(FWasSelectedItem, False);
  end;
  { --- 2. Handle NEW selection --- }
  FSelectedImage := ImageItem;
  FCurrentSelectedIndex := Index;
  if ImageItem = nil then
  begin
    FCurrentSelectedIndex := -1;
    FHotItem := nil;
    FBreathingPhase := 0;
    FIsZoomedToFill := False;
  end
  else
  begin
    ImageItem.IsSelected := True;
    ImageItem.FCachedTextHash := 0;

    // If AlwaysShowInfo is active, trigger the panel immediately
    if FAlwaysShowInfo and (ImageItem.InfoText <> '') then
    begin
      ImageItem.FIsInfoShowing := True;
    end;

    ImageItem.ZoomProgress := 0;
    if ImageItem.FHotZoom < 1 then
      ImageItem.FHotZoomTarget := 1.0;
    { === RESET BREATHING PHASE === }
    // We reset the phase to 0.0 so the new image "breathes in" from the bottom (1.0).
    // This prevents it from snapping to 1.3 immediately if the phase was at a peak.
    if FBreathingEnabled then
    begin
      FBreathingPhase := 0;
      // Force target to 1.0 to ensure smooth Zoom In animation starts correctly.
      FSelectedImage.FHotZoomTarget := 1.0;
      ImageItem.FHotZoomTarget := 1.0;
      FHotItem := ImageItem;
    end
    else
    begin
      ImageItem.FHotZoomTarget := 1.0;
      FHotItem := nil;
    end;
    FCurrentSelectedIndex := Index;
    ImageItem.AnimationProgress := 0;
    ImageItem.Animating := True;
  end;
  { --- 3. Recalculate Layout ---
  { This determines where the OLD image goes (Grid) and moves others for the NEW image }
if (not FFreeFloat) and FKeepSpaceforZoomed and FZoomSelectedtoCenter then
  CalculateLayout;

  { --- 4. Start Zoom In animation for NEW image --- }
  if ImageItem <> nil then
    StartZoomAnimation(ImageItem, True);
  StartAnimationThread;
  if Assigned(FOnItemSelected) then
    FOnItemSelected(Self, ImageItem, Index);
end;
// -----------------------------------------------------------------------------
// INSERTION & PERSISTENCE
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.AddImagesWithPositions(const FileNames, Captions, Paths, Hints, Infos, Rotations: TStringList; const Positions: array of TImagePosition);
var
  i: Integer;
  SkImg: ISkImage;
  NewItem: TImageItem;
  PosRect: TRect;
begin
  if (FileNames = nil) or (Captions = nil) or (Paths = nil) or (FileNames.Count <> Length(Positions)) then
    Exit;

  for i := 0 to FileNames.Count - 1 do
  begin
    if TFile.Exists(FileNames[i]) then
    begin
      SkImg := TSkImage.MakeFromEncodedFile(FileNames[i]);
      if Assigned(SkImg) then
      begin
        SkImg := ResizeImageIfNeeded(SkImg);
        NewItem := TImageItem.Create;
        NewItem.SkImage := SkImg;
        NewItem.Caption := Captions[i];
        NewItem.Path := Paths[i];
        NewItem.Hint := Hints[i];
        NewItem.FActualRotation := Strtoint(Rotations[i]);
        NewItem.FileName := FileNames[i];
        NewItem.Direction := GetEntryDirection;
        NewItem.ImageIndex := FAllFiles.Count - 1;
        NewItem.Visible := False;
        FImages.Add(NewItem);

        // Add to Master Lists
        FAllFiles.Add(FileNames[i]);
        FAllCaptions.Add(Captions[i]);
        FAllPaths.Add(Paths[i]);
        FAllHints.Add('');
        FAllInfoTexts.Add(Infos[i]);
        FAllSmallPicIndices.Add(Pointer(-1));

        if Visible then
        begin
          PosRect := Rect(Positions[i].Left, Positions[i].Top, Positions[i].Left + Positions[i].Width, Positions[i].Top + Positions[i].Height);
          if FFreeFloat then
          begin
            NewItem.TargetRect := PosRect;
            NewItem.OriginalTargetRect := PosRect;
            AnimateImage(NewItem, NewItem.Direction, True, PosRect);
          end
          else
          begin
            // In Sorted mode, the saved position is just a preference,
            // usually CalculateLayout overrides it. But we can try to force it.
            NewItem.TargetRect := PosRect;
            AnimateImage(NewItem, NewItem.Direction, False, Rect(0, 0, 0, 0));
          end;
          NewItem.Visible := True;
        end;
      end;
    end;
  end;
  StartAnimationThread;
end;

procedure TSkFlowmotion.InsertImage(Pic: TBitmap; const XFileName, XCaption, XPath, XHint, XInfo: string; ASmallPicIndex: Integer = -1);
var
  NewItem: TImageItem;
  DummyName: string;
begin
  if Pic = nil then
    Exit;

  DummyName := 'MemoryBitmap_' + IntToStr(GetTickCount) + '_' + IntToStr(Random(10000));

  // Add to Master Lists manually to ensure Hint is saved
  FAllFiles.Add(DummyName);
  FAllCaptions.Add(XCaption);
  FAllPaths.Add(XPath);
  FAllHints.Add(XHint);
  FAllInfoTexts.Add(XInfo);
  FAllSmallPicIndices.Add(Pointer(ASmallPicIndex));

  // Create and Configure Item
  NewItem := TImageItem.Create;
  NewItem.SkImage := ResizeImageIfNeeded(BitmapToSkImage(Pic));
  NewItem.FileName := DummyName;
  NewItem.Caption := XCaption;
  NewItem.Path := XPath;
  NewItem.Hint := XHint;
  NewItem.InfoText := XInfo;
  //NewItem.FHotZoom := 0;
  NewItem.ImageIndex := FAllFiles.Count - 1;
  NewItem.Direction := GetEntryDirection;
  NewItem.SmallPicIndex := ASmallPicIndex;
  NewItem.Visible := False;

  FImages.Add(NewItem);

  if Visible then
  begin
    CalculateLayout;
    AnimateImage(NewItem, NewItem.Direction, false, Rect(0, 0, 0, 0));
    NewItem.Visible := True;
  end;
  StartAnimationThread;
end;

procedure TSkFlowmotion.InsertImageAsync(const FileName, Caption, Path, Hint, Info: string; ASmallPicIndex: Integer = -1);
var
  NewAbsIndex: Integer;
  LoadThread: TImageLoadThread;
  TargetPage: Integer;
  WasEmpty: Boolean;
begin
  // Check if this is the very first image added
  WasEmpty := (FAllFiles.Count = 0);

  { ==========================================================
  1. Add ALL to Master Lists (Updates Counts/PageCount)
  ========================================================== }
  FAllFiles.Add(FileName);
  FAllCaptions.Add(Caption);
  FAllPaths.Add(Path);
  FAllHints.Add(Hint);
  FAllInfoTexts.Add(Info);
  FAllSmallPicIndices.Add(Pointer(ASmallPicIndex));

  // Calculate the absolute index of the new item
  NewAbsIndex := FAllFiles.Count - 1;

  { ==========================================================
  2. Determine Loading Strategy
  ========================================================== }
  if WasEmpty then
  begin
    // If the list was empty, we must load the page immediately
    ShowPage(FCurrentPage);
  end
  else
  begin
    // Calculate which page this new image belongs to
    TargetPage := NewAbsIndex div FPageSize;

    // Only load if it is on the CURRENT page
    if (TargetPage = FCurrentPage) then
    begin
      // Create and Start Thread
      LoadThread := TImageLoadThread.Create(FileName, Caption, Path, Hint, Info, Self, NewAbsIndex, ASmallPicIndex);

  {$IFDEF MSWINDOWS}
      LoadThread.Priority := FThreadPriority;
  {$ENDIF}

      FLoadingThreads.Add(LoadThread);
      Inc(FLoadingCount);
    end;
    // Else: Image is off-page. It stays in Master Lists but is NOT loaded.
    // It will be loaded later when you navigate to that page.
  end;

  // Ensure animation/render loop is active
  StartAnimationThread;
end;

procedure TSkFlowmotion.SetImage(Index: Integer; Bitmap: TBitmap);
begin
  if (Index >= 0) and (Index < FImages.Count) then
  begin
    TImageItem(FImages[Index]).SkImage := BitmapToSkImage(Bitmap);
    CalculateLayout;
    Repaint;
  end;
end;

procedure TSkFlowmotion.RemoveImage(Index: Integer; Animated: Boolean = True);
begin
  RemoveImage(Index, Animated, Rect(0, 0, 0, 0), iesFromBottom);
end;

procedure TSkFlowmotion.RemoveImage(Index: Integer; Animated: Boolean; FallingTargetPos: TRect; FallingStyle: TImageEntryStyle);
var
  StartTick: Cardinal;
  AbsIndex: Integer;
  ImageItem: TImageItem;
  R: TRect;
  AllOut: Boolean;
  Speed: Integer;
  CurCX, CurCY, TargetCX, TargetCY, MoveX, MoveY: Integer;
begin
  // 1. Safety checks
  if (Index < 0) or (Index >= FImages.Count) then
    Exit;

  ExitAliveHighlighter;

  AbsIndex := GetPageStartIndex + Index;
  if (AbsIndex < 0) or (AbsIndex >= FAllFiles.Count) then
    Exit;

  ImageItem := TImageItem(FImages[Index]);

  // 2. Instant remove if not animated
  if not Animated then
  begin
    if ImageItem = FSelectedImage then
    begin
      FSelectedImage := nil;
      FCurrentSelectedIndex := -1;
    end
    else if Index < FCurrentSelectedIndex then
      Dec(FCurrentSelectedIndex);

    ImageItem.Free;
    FImages.Delete(Index);

    // Remove from Master Lists
    if (AbsIndex >= 0) and (AbsIndex < FAllSmallPicIndices.Count) then
      FAllSmallPicIndices.Delete(AbsIndex);
    FAllFiles.Delete(AbsIndex);
    FAllCaptions.Delete(AbsIndex);
    FAllPaths.Delete(AbsIndex);
    FAllHints.Delete(AbsIndex);

    if Visible then
    begin
      CalculateLayout;
      Repaint;
    end;
    Exit;
  end;

  // 3. Animated remove
  StopAnimationThread;
  ImageItem.Animating := True;

  StartTick := GetTickCount;
  Speed := Max(1, FAnimationSpeed * 2 - 8);

  repeat
    AllOut := True;
    R := ImageItem.CurrentRect;

    // Falling Logic (Simulated from VCL)
    case FallingStyle of
      iesFromTop:
        OffsetRect(R, 0, -Trunc(FAnimationSpeed * Speed));
      iesFromBottom:
        OffsetRect(R, 0, Trunc(FAnimationSpeed * Speed));
      iesFromLeft:
        OffsetRect(R, -Trunc(FAnimationSpeed * Speed), 0);
      iesFromRight:
        OffsetRect(R, Trunc(FAnimationSpeed * Speed), 0);
      iesFromTopLeft:
        OffsetRect(R, -Trunc(FAnimationSpeed * Speed), -Trunc(FAnimationSpeed * Speed));
      iesFromTopRight:
        OffsetRect(R, Trunc(FAnimationSpeed * Speed), -Trunc(FAnimationSpeed * Speed));
      iesFromBottomLeft:
        OffsetRect(R, -Trunc(FAnimationSpeed * Speed), Trunc(FAnimationSpeed * Speed));
      iesFromBottomRight:
        OffsetRect(R, Trunc(FAnimationSpeed * Speed), Trunc(FAnimationSpeed * Speed));
      iesRandom:
        case Random(8) of
          0:
            OffsetRect(R, 0, -Trunc(FAnimationSpeed * Speed));
          1:
            OffsetRect(R, 0, Trunc(FAnimationSpeed * Speed));
          2:
            OffsetRect(R, -Trunc(FAnimationSpeed * Speed), 0);
          3:
            OffsetRect(R, Trunc(FAnimationSpeed * Speed), 0);
          4:
            OffsetRect(R, -Trunc(FAnimationSpeed * Speed), -Trunc(FAnimationSpeed * Speed));
          5:
            OffsetRect(R, Trunc(FAnimationSpeed * Speed), -Trunc(FAnimationSpeed * Speed));
          6:
            OffsetRect(R, -Trunc(FAnimationSpeed * Speed), Trunc(FAnimationSpeed * Speed));
          7:
            OffsetRect(R, Trunc(FAnimationSpeed * Speed), Trunc(FAnimationSpeed * Speed));
        end;
      iesFromCenter:
        begin
          CurCX := Trunc(Width) div 2;
          CurCY := Trunc(Height) div 2;
          MoveX := Trunc((CurCX - (R.Left + R.Right) / 2) * 0.18);
          MoveY := Trunc((CurCY - (R.Top + R.Bottom) / 2) * 0.18);
          OffsetRect(R, MoveX, MoveY);
        end;
      iesFromPoint:
        if not IsRectEmpty(FallingTargetPos) then
        begin
          TargetCX := (FallingTargetPos.Left + FallingTargetPos.Right) div 2;
          TargetCY := (FallingTargetPos.Top + FallingTargetPos.Bottom) div 2;
          MoveX := Trunc((TargetCX - (R.Left + R.Right) / 2) * 0.20);
          MoveY := Trunc((TargetCY - (R.Top + R.Bottom) / 2) * 0.20);
          OffsetRect(R, MoveX, MoveY);
        end;
    end;

    // Hide conditions
    if (FallingStyle in [iesFromTop, iesFromBottom, iesFromLeft, iesFromRight, iesFromTopLeft, iesFromTopRight, iesFromBottomLeft, iesFromBottomRight, iesRandom]) then
    begin
      if (R.Bottom < -100) or (R.Top > Trunc(Height) + 100) or (R.Right < -100) or (R.Left > Trunc(Width) + 100) then
        ImageItem.Visible := False
      else
        AllOut := False;
    end
    else if FallingStyle = iesFromCenter then
    begin
      CurCX := (R.Left + R.Right) div 2;
      CurCY := (R.Top + R.Bottom) div 2;
      if (Abs(CurCX - Trunc(Width) div 2) < 80) and (Abs(CurCY - Trunc(Height) div 2) < 80) then
        ImageItem.Visible := False
      else
        AllOut := False;
    end
    else if FallingStyle = iesFromPoint then
    begin
      if not IsRectEmpty(FallingTargetPos) then
      begin
        TargetCX := (FallingTargetPos.Left + FallingTargetPos.Right) div 2;
        TargetCY := (FallingTargetPos.Top + FallingTargetPos.Bottom) div 2;
        CurCX := (R.Left + R.Right) div 2;
        CurCY := (R.Top + R.Bottom) div 2;
        if (Abs(CurCX - TargetCX) < 200) and (Abs(CurCY - TargetCY) < 200) then
          ImageItem.Visible := False
        else
          AllOut := False;
      end
      else
      begin
        if (R.Bottom < -100) or (R.Top > Trunc(Height) + 100) then
          ImageItem.Visible := False
        else
          AllOut := False;
      end;
    end;

    ImageItem.CurrentRect := R;
    Repaint;
    Application.ProcessMessages;
    Sleep(FAnimationSpeed);

    // Timeout safety
    if (GetTickCount - StartTick) > 3000 then
      AllOut := True;

  until AllOut;

  // 4. Final Cleanup
  if ImageItem = FSelectedImage then
  begin
    FSelectedImage := nil;
    FCurrentSelectedIndex := -1;
  end
  else if Index < FCurrentSelectedIndex then
    Dec(FCurrentSelectedIndex);

  ImageItem.Free;
  FImages.Delete(Index);

  // Remove from Master Lists
  if (AbsIndex >= 0) and (AbsIndex < FAllSmallPicIndices.Count) then
    FAllSmallPicIndices.Delete(AbsIndex);
  FAllFiles.Delete(AbsIndex);
  FAllCaptions.Delete(AbsIndex);
  FAllPaths.Delete(AbsIndex);
  FAllHints.Delete(AbsIndex);

  if Visible then
  begin
    CalculateLayout;
    Repaint;
  end;

  if (FImages.Count = 0) and (FCurrentPage > 0) then
    PrevPage;
end;

function TSkFlowmotion.GetPicture(index: Integer): TBitmap;
begin
  Result := nil;
end;

procedure TSkFlowmotion.SetBackgroundpicture(const Path: string);
begin
  try
    if TFile.Exists(Path) then
    begin
      FBackgroundNEWSkImage := TSkImage.MakeFromEncodedFile(Path);
      FBackgroundFadestage := 0;
      Resize;
      StartAnimationThread;
    end
    else
    begin
      FBackgroundNEWSkImage := nil;
      FScaledBgSkImage := nil;
    end;
  except
    FBackgroundNEWSkImage := nil;
    FScaledBgSkImage := nil;
  end;
  Repaint;
end;

procedure TSkFlowmotion.MoveImageToPos(RelIndexFrom, RelIndexTo: Integer);
var
  PageStart: Integer;
  AbsIndexFrom, AbsIndexTo: Integer;
  Item: TImageItem;
  FileName, Caption, Path, Hint: string;
  OldSelectedIndex: Integer;
  TempSmallIndex: Integer;
begin
  // Safety
  if FInFallAnimation or FPageChangeInProgress or AnimationsRunning then
    Exit;
  if (RelIndexFrom < 0) or (RelIndexFrom >= FImages.Count) or (RelIndexTo < 0) or (RelIndexTo >= FImages.Count) or (RelIndexFrom = RelIndexTo) then
    Exit;

  // 1. Move in visible list (FImages)
  Item := TImageItem(FImages[RelIndexFrom]);
  FImages.Delete(RelIndexFrom);
  FImages.Insert(RelIndexTo, Item);

  // 2. Calculate absolute indices in master lists
  PageStart := GetPageStartIndex;
  AbsIndexFrom := PageStart + RelIndexFrom;
  AbsIndexTo := PageStart + RelIndexTo;

  // 3. Move in ALL master lists (permanent change)
  FileName := FAllFiles[AbsIndexFrom];
  Caption := FAllCaptions[AbsIndexFrom];
  Path := FAllPaths[AbsIndexFrom];
  Hint := FAllHints[AbsIndexFrom];
  TempSmallIndex := Integer(FAllSmallPicIndices[AbsIndexFrom]);

  FAllFiles.Delete(AbsIndexFrom);
  FAllFiles.Insert(AbsIndexTo, FileName);

  FAllCaptions.Delete(AbsIndexFrom);
  FAllCaptions.Insert(AbsIndexTo, Caption);

  FAllPaths.Delete(AbsIndexFrom);
  FAllPaths.Insert(AbsIndexTo, Path);

  FAllHints.Delete(AbsIndexFrom);
  FAllHints.Insert(AbsIndexTo, Hint);

  FAllSmallPicIndices.Delete(AbsIndexFrom);
  FAllSmallPicIndices.Insert(AbsIndexTo, Pointer(TempSmallIndex));

  // 4. Fix selected index (critical!)
  OldSelectedIndex := FCurrentSelectedIndex;
  if OldSelectedIndex = RelIndexFrom then
    FCurrentSelectedIndex := RelIndexTo
  else if (OldSelectedIndex > RelIndexFrom) and (OldSelectedIndex <= RelIndexTo) then
    Dec(FCurrentSelectedIndex)
  else if (OldSelectedIndex >= RelIndexTo) and (OldSelectedIndex < RelIndexFrom) then
    Inc(FCurrentSelectedIndex);

  // 5. Refresh layout and repaint
  CalculateLayout;
  Repaint;
end;

procedure TSkFlowmotion.SavePositionsToFile(const FileName: string);
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(FileName, fmCreate);
  try
    SavePositionsToStream(Stream);
  finally
    Stream.Free;
  end;
end;

procedure TSkFlowmotion.LoadPositionsFromFile(const FileName: string);
var
  Stream: TFileStream;
  i, j: Integer;
  LoadedItem: TImageItem;
begin
  if not TFile.Exists(FileName) then
    Exit;

  Stream := TFileStream.Create(FileName, fmOpenRead);
  try
    LoadPositionsFromStream(Stream);
  finally
    Stream.Free;
  end;

  // ==========================================================
  // APPLY LOADED DATA TO EXISTING ITEMS
  // We match by FileName to ensure data goes to the right image
  // ==========================================================
  if Length(FLoadedPositions) > 0 then
  begin
    for i := 0 to Length(FLoadedPositions) - 1 do
    begin
      // Find the item in FImages that matches this filename
      for j := 0 to FImages.Count - 1 do
      begin
        LoadedItem := TImageItem(FImages[j]);
        if SameText(LoadedItem.FileName, FLoadedPositions[i].FileName) then
        begin
          // Apply Position (TargetRect handles animation)
          LoadedItem.TargetRect := Rect(FLoadedPositions[i].Left, FLoadedPositions[i].Top, FLoadedPositions[i].Left + FLoadedPositions[i].Width, FLoadedPositions[i].Top + FLoadedPositions[i].Height);

          // Force update to CurrentRect to snap immediately
          //LoadedItem.CurrentRect := LoadedItem.TargetRect;

          // Apply Hint
          LoadedItem.Hint := FLoadedPositions[i].Hint;

          // Apply Rotation
          LoadedItem.FActualRotation := FLoadedPositions[i].Rotation;

          Break; // Found it, move to next loaded item
        end;
      end;
    end;

    // Refresh layout and repaint
    CalculateLayout;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SavePositionsToStream(Stream: TStream);
var
  Writer: TWriter;
  i: Integer;
begin
  Writer := TWriter.Create(Stream, 4096);
  try
    // Number of images
    Writer.WriteInteger(FImages.Count);

    for i := 0 to FImages.Count - 1 do
      with TImageItem(FImages[i]) do
      begin
        Writer.WriteString(FileName);
        Writer.WriteString(Caption);
        Writer.WriteString(Path);
        Writer.WriteString(Hint);

        Writer.WriteInteger(TargetRect.Left);
        Writer.WriteInteger(TargetRect.Top);
        Writer.WriteInteger(TargetRect.Right - TargetRect.Left);
        Writer.WriteInteger(TargetRect.Bottom - TargetRect.Top);

        Writer.WriteSingle(FActualRotation);
      end;
  finally
    Writer.Free;
  end;
end;

procedure TSkFlowmotion.LoadPositionsFromStream(Stream: TStream);
var
  Reader: TReader;
  Count, i: Integer;
begin
  Reader := TReader.Create(Stream, 4096);
  try
    Count := Reader.ReadInteger;
    // Sanity check
    if (Count < 0) or (Count > 10000) then
      Exit;

    SetLength(FLoadedPositions, Count);

    for i := 0 to Count - 1 do
    begin
      FLoadedPositions[i].FileName := Reader.ReadString;
      FLoadedPositions[i].Caption := Reader.ReadString;
      FLoadedPositions[i].Path := Reader.ReadString;
      FLoadedPositions[i].Hint := Reader.ReadString;

      FLoadedPositions[i].Left := Reader.ReadInteger;
      FLoadedPositions[i].Top := Reader.ReadInteger;
      FLoadedPositions[i].Width := Reader.ReadInteger;
      FLoadedPositions[i].Height := Reader.ReadInteger;

      FLoadedPositions[i].Rotation := Reader.ReadSingle;
    end;
  finally
    Reader.Free;
  end;
end;

function TSkFlowmotion.GetCurrentPositions: TImagePositions;
var
  i: Integer;
begin
  // Returns the TargetRects AND Hints/Rotation of all images currently in FImages
  SetLength(Result, FImages.Count);
  for i := 0 to FImages.Count - 1 do
  begin
    with TImageItem(FImages[i]) do
    begin
      Result[i].FileName := FileName;
      Result[i].Caption := Caption;
      Result[i].Path := Path;
      Result[i].Hint := Hint;
      Result[i].Left := TargetRect.Left;
      Result[i].Top := TargetRect.Top;
      Result[i].Width := TargetRect.Right - TargetRect.Left;
      Result[i].Height := TargetRect.Bottom - TargetRect.Top;
      Result[i].Rotation := ActualRotation;
    end;
  end;
end;

procedure TSkFlowmotion.ResetPositions;
var
  i: Integer;
begin
  // Drop all custom (dragged) positions so the layout can be recalculated from scratch
  for i := 0 to FImages.Count - 1 do
    TImageItem(FImages[i]).FHasCustomPos := False;
  CalculateLayout;
  Repaint;
end;

procedure TSkFlowmotion.ScrollToIndex(Index: Integer; Animate: Boolean = True);
var
  TargetPage, RelativeIndex: Integer;
begin
  if (Index < 0) or (Index >= FAllFiles.Count) then
    Exit;

  TargetPage := Index div FPageSize;
  RelativeIndex := Index mod FPageSize;

  if TargetPage <> FCurrentPage then
    ShowPage(TargetPage)
  else
  begin
    // If we are already on the page, just select the image
    if (RelativeIndex >= 0) and (RelativeIndex < FImages.Count) then
      SetSelectedImage(TImageItem(FImages[RelativeIndex]), RelativeIndex);
  end;
end;

procedure TSkFlowmotion.PerformAnimationUpdate(DeltaMS: Cardinal);
var
  i, StartTick: Cardinal;
  ImageItem: TImageItem;
  Progress, Eased, Speed: Double;
  AnyAnimating, AllOut, NeedRepaint: Boolean;
  TempRect: TRect;
  TempZoom, TargetZoom: Double;
  SPP: TSmallPicParticle;
  ImgItem: TImageItem;
  VisRect: TRectF;
  L, T, R, B, Margin: Integer;
  FallX, FallY, FallW, FallH: Integer;
  CPUTick: Cardinal;
  CurrentCPU: Double;
  PerfTick: Cardinal;
  { LOCAL LIST REFERENCE - Critical for Thread Safety }
  LocalImagesList: TList;
  { Helper to check if we need to run the heavy physics loop }

  function NeedsInterpolationMath: Boolean;
  var
    i: Integer;
  begin
    Result := False;

    // 1. Always run math if clearing/falling/paging
    if FIsClearing or FFallingOut or FPageChangeInProgress then
    begin
      Result := True;
      Exit;
    end;

    // 1.2. CHECK FOR ACTIVE WAVE ---
    // If a wave is running, we MUST run math every frame to update the radius
    // and calculate distances/zooms.
    if FWaveActive then
    begin
      Result := True;
      Exit;
    end;

    // 1.5. Check for REPLICATOR LASER
    // If the entry style is Laser, we MUST run math to move the beam
    if FImageEntryStyle = iesReplicatorLaser then
    begin
      Result := True;
      Exit;
    end;

    // 2. Always run math if FHotItem is assigned
    // Because we need to animate the HotZoom in/out.
    if FHotItem <> nil then
    begin
      Result := True;
      Exit;
    end;

    // 3. Always run math if HoverAlive is ON (We need to update HoverX/Y)
    if FHoverAlive then
    begin
      Result := True;
      Exit;
    end;

    // 4. Always run math if Animated Background is ON
    if FAnimatedBackground then
    begin
      Result := True;
      Exit;
    end;

    // 5. If the Highlighter (Snake) is alive and moving, we MUST run physics.
    if (FAliveHighlighter <> nil) and (FAliveHighlighter.Active) then
    begin
      Result := True;
      Exit;
    end;

    // 6. Run math if an item is explicitly moving
    LocalImagesList := FImages;
    if Assigned(LocalImagesList) then
    begin
      for i := 0 to LocalImagesList.Count - 1 do
      begin
        ImageItem := TImageItem(LocalImagesList[i]);
        if Assigned(ImageItem) and (ImageItem.Animating or (Abs(ImageItem.FActualRotation - ImageItem.FTargetRotation) > 0.01) or (ImageItem.FIsInfoShowing and (ImageItem.FInfoProgress < 0.99))) then
        begin
          Result := True;
          Exit;
        end;
      end;
    end;
  end;

begin
  if (not Visible) then
    Exit;

  var DeltaTime: Double;
  DeltaTime := DeltaMS / 1000.0;
  if DeltaTime <= 0 then
    DeltaTime := 0.016;




  // ==========================================================
  // PERFORMANCE: SKIP HEAVY PHYSICS IF IDLE
  // ==========================================================
  // We skip if physics is NOT active AND no particles exist
  if not NeedsInterpolationMath then
  begin
    // Still update Breathing phase if enabled/hot (Just math, no repaint needed usually unless changed)
    if FBreathingEnabled and (FHotItem <> nil) and (FHotItem = FSelectedImage) then
      FBreathingPhase := Frac(FBreathingPhase + BREATHING_SPEED_PER_SEC * DeltaTime);

    // Still draw particles if they exist
    if (FParticles.Count > 0) or (Assigned(FSmallPicParticles) and (FSmallPicParticles.Count > 0)) then
      ThreadSafeRepaint;

    Exit;
  end;

  // SAFE REFERENCE
  LocalImagesList := FImages;
  NeedRepaint := False;
  PerfTick := GetTickCount;

  { --- Update Highlighter (Snake) --- }
  if Assigned(FAliveHighlighter) and FAliveHighlighter.Active then
    UpdateHighlighter(DeltaTime);

  // --- UPDATE WAVE RADIUS ---
  if FWaveActive then
  begin
    // Do NOT update radius if we are in Single Item mode (Radius < 0)
    // This keeps the "Single Item" flag alive without moving.
    if FWaveRadius >= 0 then
      FWaveRadius := FWaveRadius + (FWaveSpeed * DeltaTime);

    // Stop wave if it goes way off screen to save CPU
    if FWaveRadius > Max(Width, Height) * 1.5 then
      FWaveActive := False;

    // Ensure repaint happens so we see the effect
    NeedRepaint := True;
  end;


  // ==========================================================
  // PHASE 1: SMALL PIC SPAWNING (Only once)
  // ==========================================================
  if FIsClearing and FSpawningSmallPics then
  begin
    if not Assigned(FSmallPicParticles) then
      FSmallPicParticles := TList<TSmallPicParticle>.Create;

    if Assigned(LocalImagesList) and (LocalImagesList.Count > 0) then
    begin
      for i := 0 to LocalImagesList.Count - 1 do
      begin
        ImgItem := TImageItem(LocalImagesList[i]);
        if (ImgItem.SmallPicIndex >= 0) and (FSmallPicImageList <> nil) and (ImgItem.SmallPicIndex < FSmallPicImageList.Count) then
        begin
          VisRect := GetVisualRect(ImgItem);
          Margin := FSmallpicMargin;
          if FRoundEdges > 0 then
            Margin := Margin + Round(FRoundEdges * 0.7);

          SPP.Index := ImgItem.SmallPicIndex;
          SPP.Life := 1.0;
          SPP.Angle := 0;
          SPP.VAngle := (Random - 0.5) * 10.0;

          case FClearingStyle of
            iesFromTop:
              begin
                SPP.VX := (Random - 0.5) * 5.0;
                SPP.VY := 5.0 + Random * 5.0;
              end;
            iesFromBottom:
              begin
                SPP.VX := (Random - 0.5) * 5.0;
                SPP.VY := -(5.0 + Random * 5.0);
              end;
            iesFromLeft:
              begin
                SPP.VX := 5.0 + Random * 5.0;
                SPP.VY := (Random - 0.5) * 5.0;
              end;
            iesFromRight:
              begin
                SPP.VX := -(5.0 + Random * 5.0);
                SPP.VY := (Random - 0.5) * 5.0;
              end;
            iesRandom:
              begin
                SPP.VX := (Random - 0.5) * 10.0;
                SPP.VY := (Random - 0.5) * 10.0;
              end;
            iesExplode:
              begin
                SPP.VX := (Random - 0.5) * 20.0;
                SPP.VY := (Random - 0.5) * 20.0;
              end;
          else
            begin
              SPP.VX := 0;
              SPP.VY := 5.0;
            end;
          end;

          FSmallPicParticles.Add(SPP);
        end;
      end;
    end;
    FSpawningSmallPics := False;
  end;

  // ==========================================================
  // PHASE 2: SMALL PIC PHYSICS
  // ==========================================================
  if Assigned(FSmallPicParticles) and (FSmallPicParticles.Count > 0) then
  begin
    try
      i := FSmallPicParticles.Count - 1;
      while i >= 0 do
      begin
        if (i < 0) or (i >= FSmallPicParticles.Count) then
        begin
          Dec(i);
          Continue;
        end;
        SPP := FSmallPicParticles[i];
        if (SPP.Y > Self.Height) or (SPP.Y < -50) then
          SPP.Life := 0;
        SPP.X := SPP.X + (SPP.VX * DeltaTime * 10.0);
        SPP.Y := SPP.Y + (SPP.VY * DeltaTime * 10.0);
        SPP.Angle := SPP.Angle + (SPP.VAngle * DeltaTime);
        SPP.Life := SPP.Life - (DeltaTime * 0.8);
        if SPP.Life <= 0 then
          FSmallPicParticles.Delete(i)
        else
        begin
          FSmallPicParticles[i] := SPP;
          NeedRepaint := True;
        end;
        Dec(i);
      end;
    except
    end;
  end;

  // ==========================================================
  // PHASE 3: MATRIX BACKGROUND & NEURAL LINKS UPDATE
  // ==========================================================
  if FBackgroundEffect = uSkFlowEffects.beRealMatrix then
  begin
    if (Length(FMatrixCols) > 0) and Assigned(LocalImagesList) and (LocalImagesList.Count > 0) and FAnimatedBackground then
    begin
      uSkFlowEffects.UpdateMatrixPhysics(FMatrixCols, Width, Height, FMatrixSpeed, FMatrixFontSize, LocalImagesList.Count, FAnimatedBackground,
        function(Idx: Integer): string
        begin
          Result := Self.GetLiveImageDataString(Idx);
        end, DeltaTime);
      NeedRepaint := True;
    end;
  end;

  // --- UPDATE NEURAL LINKS POSITIONS ---
  if FBackgroundEffect = uSkFlowEffects.beNeuralLinks then
  begin
    // We regenerate the links every frame to match the moving images.
    // Since FNeuralLinks is a list of simple records (points), this is very fast.
    if FAnimatedBackground then
    begin
      GenerateNeuralLinks;
      NeedRepaint := True;
    end;
  end;

  // ==========================================================
  // PHASE 4: CLEARING ANIMATION
  // ==========================================================
  if FIsClearing then
  begin
    var ClearFinished: Boolean;
    StartTick := GetTickCount;
    AllOut := True;

    if not Assigned(LocalImagesList) or (LocalImagesList.Count = 0) then
    begin
      FIsClearing := False;
      Exit;
    end;

    for i := 0 to LocalImagesList.Count - 1 do
    begin
      if i >= LocalImagesList.Count then
        Break;
      ImageItem := TImageItem(LocalImagesList[i]);
      if ImageItem = nil then
        Continue;

      ClearFinished := False;

      if ImageItem.AnimationProgress < 1.0 then
      begin
        ImageItem.AnimationProgress := ImageItem.AnimationProgress + (FAnimationSpeed / 250);
        if ImageItem.AnimationProgress > 1.0 then
          ImageItem.AnimationProgress := 1.0;
        NeedRepaint := True;
      end;

      Progress := ImageItem.AnimationProgress;
      if FAnimationEasing then
        Progress := EaseInOutQuad(Progress);

      TempRect := Rect(Round(ImageItem.StartRect.Left + (ImageItem.TargetRect.Left - ImageItem.StartRect.Left) * Progress), Round(ImageItem.startRect.Top + (ImageItem.TargetRect.Top - ImageItem.startRect.Top) * Progress), Round(ImageItem.startRect.Right + (ImageItem.TargetRect.Right - ImageItem.startRect.Right) * Progress), Round(ImageItem.startRect.Bottom + (ImageItem.TargetRect.Bottom - ImageItem.startRect.Bottom) * Progress));

      if not EqualRect(ImageItem.CurrentRect, TempRect) then
      begin
        ImageItem.CurrentRect := TempRect;
        NeedRepaint := True;
      end;

      if (ImageItem.AnimationProgress >= 0.99) or (ImageItem.Alpha <= 1) then
        ClearFinished := True;

      var AlphaStep: Integer;
      AlphaStep := Max(1, Round(FAnimationSpeed * 20.0));
      if ImageItem.Alpha < ImageItem.TargetAlpha then
        ImageItem.Alpha := Min(ImageItem.TargetAlpha, ImageItem.Alpha + AlphaStep)
      else
        ImageItem.Alpha := Max(ImageItem.TargetAlpha, ImageItem.Alpha - AlphaStep);

      if ClearFinished then
        ImageItem.Visible := False
      else
        AllOut := False;

      if (GetTickCount - StartTick) > 2000 then
        AllOut := True;
    end;

    if AllOut then
    begin
      FIsClearing := False;
      TThread.Synchronize(nil,
        procedure
        begin
          FreeAllImagesAndClearLists;
        end);
      ThreadSafeFireAllAnimationsFinished;
      Exit;
    end;
  end;

  // ==========================================================
  // PHASE 4.5: LASER REPLICATOR (Build-Up Effect)
  // ==========================================================
  if Assigned(LocalImagesList) then
  begin
    for i := 0 to LocalImagesList.Count - 1 do
    begin
      ImageItem := TImageItem(LocalImagesList[i]);
      if ImageItem = nil then
        Continue;
      // Only process if we are using Laser style AND we haven't finished yet
      if (ImageItem.Direction = iesReplicatorLaser) and (ImageItem.AnimationProgress < 1.0) and (not ImageItem.FEntryCompleted) then
      begin
        var ScanY: Single;
        var ImgTop, ImgBottom: Single;
        ImgTop := ImageItem.TargetRect.Top;
        ImgBottom := ImageItem.TargetRect.Bottom;
        // 1. INCREASE PROGRESS
        // We use a speed factor so it feels like a scanning printer
        ImageItem.AnimationProgress := ImageItem.AnimationProgress + (FAnimationSpeed / 100);
        // 2. HARD CLAMP TO 1.0
        // This ensures we never exceed the limit
        if ImageItem.AnimationProgress > 1.0 then
          ImageItem.AnimationProgress := 1.0;
        // 3. SYNC ALPHA TO PROGRESS
        // The image is transparent at 0 progress, fully visible at 1.0
        ImageItem.Alpha := Round(ImageItem.AnimationProgress * 255);
        // Mark that we need to repaint the screen
        NeedRepaint := True;
      end;
      // ==========================================================
      // CHECK FOR COMPLETION OUTSIDE THE < 1.0 BLOCK
      // ==========================================================
      // Once progress hits 1.0, we must explicitly turn off the
      // 'Animating' flag so the engine stops processing this item
      // as a "Laser Entry" item and treats it as a normal static image.
      if (ImageItem.Direction = iesReplicatorLaser) and (ImageItem.AnimationProgress >= 0.99) then
      begin
        ImageItem.Animating := False;
        ImageItem.FEntryCompleted := True;
      end;
    end;
  end;

  // ==========================================================
  // PHASE 5: PAGE FALL-OUT
  // ==========================================================
  if FFallingOut then
  begin
    FPageOutProgress := FPageOutProgress + (FAnimationSpeed / 100);
    if FPageOutProgress >= 1.0 then
    begin
      FPageOutProgress := 1.0;
      FFallingOut := False;
      FInFallAnimation := False;
      if (FTargetPage >= 0) and (FTargetPage < GetPageCount) then
        ShowPage(FTargetPage);
    end
    else
    begin
      Eased := EaseInOutQuad(FPageOutProgress);
      if Assigned(LocalImagesList) then
      begin
        for i := 0 to LocalImagesList.Count - 1 do
        begin
          if i >= LocalImagesList.Count then
            Break;
          ImageItem := TImageItem(LocalImagesList[i]);
          FallX := Round(Width + 200);
          FallY := ImageItem.StartRect.Top;
          FallW := ImageItem.StartRect.Right - ImageItem.StartRect.Left;
          FallH := ImageItem.StartRect.Bottom - ImageItem.StartRect.Top;

          TempRect := Rect(Round(ImageItem.startRect.Left + (FallX - ImageItem.startRect.Left) * Eased), Round(ImageItem.startRect.Top + (FallY - ImageItem.startRect.Top) * Eased), Round(ImageItem.startRect.Right + ((FallX + FallW) - ImageItem.startRect.Right) * Eased), Round(ImageItem.startRect.Bottom + ((FallY + FallH) - ImageItem.startRect.Bottom) * Eased));

          if not EqualRect(ImageItem.CurrentRect, TempRect) then
          begin
            ImageItem.CurrentRect := TempRect;
            NeedRepaint := True;
          end;
        end;
      end;
    end;
  end
  else
  begin
    // ==========================================================
    // PHASE 6: NORMAL ITEM ANIMATIONS
    // ==========================================================
    if Assigned(LocalImagesList) then
    begin
      for i := 0 to LocalImagesList.Count - 1 do
      begin
        ImageItem := TImageItem(LocalImagesList[i]);
        if ImageItem = nil then
          Continue;
        if ((FDraggingSelected and (ImageItem = FSelectedImage) and (ImageItem.ZoomProgress >= 0.99)) or
            (FDraggingImage and (ImageItem = FDraggedImage))) then
          Continue;

        // --- CHECK FULLSCREEN COMPLETION ---
        if FIsZoomedToFill and (not FOnFullscreenEnterFired) and (ImageItem = FSelectedImage) then
        begin
          if (ImageItem.AnimationProgress >= 0.99) and (ImageItem.ZoomProgress >= 0.99) and (Abs(ImageItem.FActualRotation - ImageItem.FTargetRotation) <= ROTATION_EPSILON) then
          begin
            if Assigned(FOnFullscreenEnter) then
              TThread.Synchronize(nil,
                procedure
                begin
                  FOnFullscreenEnter(Self, FSelectedImage, FCurrentSelectedIndex);
                end);
            FOnFullscreenEnterFired := True;
          end;
        end;

        // --- FLUID INFO PANEL ANIMATION ---
        if ImageItem.FIsInfoShowing then
        begin
          if ImageItem.FInfoProgress < 1.0 then
          begin
            ImageItem.FInfoProgress := ImageItem.FInfoProgress + 0.05;
            if ImageItem.FInfoProgress > 1.0 then
              ImageItem.FInfoProgress := 1.0;
            NeedRepaint := True;
          end;
        end
        else
        begin
          if ImageItem.FInfoProgress > 0.0 then
          begin
            ImageItem.FInfoProgress := ImageItem.FInfoProgress - 0.05;
            if ImageItem.FInfoProgress < 0.0 then
              ImageItem.FInfoProgress := 0.0;
            NeedRepaint := True;
          end;
        end;

        // --- GLITCH DECAY ---
        if ImageItem.FGlitchIntensity > 0 then
        begin
          ImageItem.FGlitchIntensity := ImageItem.FGlitchIntensity - 0.05;
          if ImageItem.FGlitchIntensity < 0 then
            ImageItem.FGlitchIntensity := 0;
          NeedRepaint := True;
        end;

        // --- MAIN POSITION ANIMATION ---
        if ImageItem.AnimationProgress < 1.0 then
        begin
          TempZoom := Min(1.0, ImageItem.AnimationProgress + FAnimationSpeed / 100);
          if Abs(ImageItem.AnimationProgress - TempZoom) > 0.001 then
          begin
            ImageItem.AnimationProgress := TempZoom;
            NeedRepaint := True;
          end;
        end;

        // --- MARK ENTRY AS COMPLETED ---
        // The first entry (fly/laser) animation is finished; used to keep
        // already-present images from re-running their entry effect.
        if (not ImageItem.FEntryCompleted) and (ImageItem.AnimationProgress >= 0.99) then
          ImageItem.FEntryCompleted := True;

        // --- SELECTION ZOOM ---
        if ImageItem.IsSelected then
          TempZoom := Min(1.0, ImageItem.ZoomProgress + FAnimationSpeed / 100)
        else if ImageItem.ZoomProgress > 0.0 then
          TempZoom := Max(0.0, ImageItem.ZoomProgress - FAnimationSpeed / 100)
        else
          TempZoom := ImageItem.ZoomProgress;

        if Abs(ImageItem.ZoomProgress - TempZoom) > 0.001 then
        begin
          ImageItem.ZoomProgress := TempZoom;
          NeedRepaint := True;
        end;

        // --- COMBINE PROGRESS FOR INTERPOLATION ---
        Progress := Max(ImageItem.AnimationProgress, ImageItem.ZoomProgress);
        if FAnimationEasing then
          Progress := EaseInOutQuad(Progress);

        TempRect := Rect(Round(ImageItem.startRect.Left + (ImageItem.TargetRect.Left - ImageItem.startRect.Left) * Progress), Round(ImageItem.startRect.Top + (ImageItem.TargetRect.Top - ImageItem.startRect.Top) * Progress), Round(ImageItem.startRect.Right + (ImageItem.TargetRect.Right - ImageItem.startRect.Right) * Progress), Round(ImageItem.startRect.Bottom + (ImageItem.TargetRect.Bottom - ImageItem.startRect.Bottom) * Progress));

        if not EqualRect(ImageItem.CurrentRect, TempRect) then
        begin
          ImageItem.CurrentRect := TempRect;
          NeedRepaint := True;
        end;

        // --- ALPHA FADING LOGIC ---
        if ImageItem.IsSelected then
          ImageItem.TargetAlpha := FAlphaHotSelected
        else if (ImageItem = FHotItem) then
          ImageItem.TargetAlpha := FAlphaHotPhase
        else
          ImageItem.TargetAlpha := FAlphaStatic;

        if ImageItem.Alpha <> ImageItem.TargetAlpha then
        begin
          var AlphaStep: Integer;
          AlphaStep := Max(1, Round(FAnimationSpeed * 1.5));
          if ImageItem.Alpha < ImageItem.TargetAlpha then
            ImageItem.Alpha := Min(ImageItem.TargetAlpha, ImageItem.Alpha + AlphaStep)
          else
            ImageItem.Alpha := Max(ImageItem.TargetAlpha, ImageItem.Alpha - AlphaStep);
          NeedRepaint := True;
        end;

        ImageItem.Animating := not ((ImageItem.AnimationProgress >= 1.0) and ((ImageItem.ZoomProgress <= 0.0001) or (ImageItem.ZoomProgress >= 0.9999)) and EqualRect(ImageItem.CurrentRect, ImageItem.TargetRect) and (Abs(ImageItem.FHotZoom - ImageItem.FHotZoomTarget) <= 0.006));

        if ImageItem = FWasSelectedItem then
          if (ImageItem.ZoomProgress <= 0.0001) and EqualRect(ImageItem.CurrentRect, ImageItem.TargetRect) then
            FWasSelectedItem := nil;

        // --- HOVER ALIVE LOGIC ---
        if FHoverAlive then
        begin
          if FIsZoomedToFill and (ImageItem = FSelectedImage) and (not FHoverAliveOnFullscreen) then
            Continue;

          ImageItem.FHoverX := ImageItem.FHoverX + (ImageItem.FHoverVX * DeltaTime * FHoverAliveSpeed);
          ImageItem.FHoverY := ImageItem.FHoverY + (ImageItem.FHoverVY * DeltaTime * FHoverAliveSpeed);

          if ImageItem.FHoverX > FHoverAliveRange then
          begin
            ImageItem.FHoverX := FHoverAliveRange;
            ImageItem.FHoverVX := -Abs(ImageItem.FHoverVX);
          end
          else if ImageItem.FHoverX < -FHoverAliveRange then
          begin
            ImageItem.FHoverX := -FHoverAliveRange;
            ImageItem.FHoverVX := Abs(ImageItem.FHoverVX);
          end;

          if ImageItem.FHoverY > FHoverAliveRange then
          begin
            ImageItem.FHoverY := FHoverAliveRange;
            ImageItem.FHoverVY := -Abs(ImageItem.FHoverVY);
          end
          else if ImageItem.FHoverY < -FHoverAliveRange then
          begin
            ImageItem.FHoverY := -FHoverAliveRange;
            ImageItem.FHoverVY := Abs(ImageItem.FHoverVY);
          end;
          NeedRepaint := True;
        end;
      end;
    end;

    // ==========================================================
    // PHASE 7: ROTATION SMOOTHING
    // ==========================================================
    if not FIsRotating then
    begin
      if Assigned(LocalImagesList) then
      begin
        for i := 0 to LocalImagesList.Count - 1 do
        begin
          ImageItem := TImageItem(LocalImagesList[i]);
          if Abs(ImageItem.FActualRotation - ImageItem.FTargetRotation) > ROTATION_EPSILON then
          begin
            ImageItem.FActualRotation := ImageItem.FActualRotation + (ImageItem.FTargetRotation - ImageItem.FActualRotation) * ROTATION_SMOOTHING_SPEED;
            NeedRepaint := True;
          end
          else
          begin
            ImageItem.FActualRotation := ImageItem.FTargetRotation;
          end;
        end;
      end;
    end;

    // ==========================================================
    // PHASE 8: HOT TRACK ZOOM, BREATHING & WAVE EFFECT
    // ==========================================================
    if Assigned(LocalImagesList) then
    begin
      for i := 0 to LocalImagesList.Count - 1 do
      begin
        ImageItem := TImageItem(LocalImagesList[i]);
        if ImageItem = nil then
          Continue;
        if (FDraggingSelected and (ImageItem = FSelectedImage)) or
           (FDraggingImage and (ImageItem = FDraggedImage)) then
          Continue;
        // ---------------------------------------------------------
        // 0. CHECK FULLSCREEN SELECTED (Lock zoom to 1.0)
        // ---------------------------------------------------------
        if FIsZoomedToFill and (ImageItem = FSelectedImage) then
        begin
          ImageItem.FHotZoom := 1.0;
          ImageItem.FHotZoomTarget := 1.0;
          Continue;
        end;
        // ---------------------------------------------------------
        // 1. WAVE PHYSICS (The "Mexican Wave" OR Single Item Pulse)
        // ---------------------------------------------------------
        var WaveHit: Boolean;
        WaveHit := False;

        if FWaveActive and (not FIsZoomedToFill) and (ImageItem <> FSelectedImage) and (ImageItem <> FHotItem) then
        begin
          var VisualRect: TRectF;
          var ItemCenter: TPointF;
          var DistToWave: Single;
          VisualRect := GetVisualRect(ImageItem);
          ItemCenter.X := (VisualRect.Left + VisualRect.Right) / 2;
          ItemCenter.Y := (VisualRect.Top + VisualRect.Bottom) / 2;
          // Distance from wave center (click point) to image center
          DistToWave := Hypot(ItemCenter.X - FWaveCenter.X, ItemCenter.Y - FWaveCenter.Y);

          // --- MODE SWITCH ---
          // If Radius < 0, we are in "Single Item Pulse" mode
          if (FWaveRadius < 0) then
          begin
            // Only affect the item exactly at the center
            if (DistToWave < 10.0) then // 10px tolerance
            begin
              TargetZoom := FHotZoomMaxFactor;
              WaveHit := True;

              // --- STOP WAVE AFTER HIT ---
              // We disable the wave immediately.
              // This ensures it only happens ONCE.
              // In the next frame, WaveHit will be false,
              // and the logic below will return TargetZoom to 1.0.
              FWaveActive := False;
            end;
          end
          // --- STANDARD WAVE MODE (Radius >= 0) ---
          else
          begin
            // --- SOFT WAVE GRADIENT MATH ---
            var WaveIntensity: Single;
            var DistFromRingCenter: Single;
            // Distance of this item from the wave's center-line (Radius)
            DistFromRingCenter := Abs(DistToWave - FWaveRadius);

            // Check if we are roughly within the wave's influence
            if DistFromRingCenter <= (FWaveWidth / 2) then
            begin
              // We are inside the wave!
              // Calculate intensity: 0.0 (at edge) -> 1.0 (in middle)
              WaveIntensity := 1.0 - (DistFromRingCenter / (FWaveWidth / 2));
              // Clamp it
              if WaveIntensity < 0.0 then
                WaveIntensity := 0.0;
              if WaveIntensity > 1.0 then
                WaveIntensity := 1.0;
              // --- APPLY WAVE ZOOM BASED ON INTENSITY ---
              TargetZoom := 1.0 + ((FHotZoomMaxFactor - 1.0) * WaveIntensity);
              // Mark as hit so logic below knows to use this target
              WaveHit := True;
            end
            else
            begin
               // Outside wave, intensity is 0
              WaveHit := False;
            end;
          end;
        end;
        // ---------------------------------------------------------
        // 2. DETERMINE BASE STATE
        // ---------------------------------------------------------
        if (not FHotTrackZoom) and (ImageItem <> FSelectedImage) then
        begin
          if not WaveHit then
          begin
            if ImageItem.FHotZoom <> 1.0 then
            begin
              ImageItem.FHotZoomTarget := 1.0;
              NeedRepaint := True;
            end;
            Continue;
          end;
        end;
        if not ImageItem.Visible then
          Continue;
        // ---------------------------------------------------------
        // 3. CALCULATE TARGET ZOOM
        // ---------------------------------------------------------
        // Priority: Mouse Hover > Wave Hit > Selected/Breathing > Static
        if FIsMouseOverHandle or FIsMouseOverInfoIndicator then
        begin
          // Keep current zoom (usually means holding it still)
          TargetZoom := ImageItem.FHotZoom;
        end
        else
        begin
          // A. MOUSE HOVER (Highest Priority)
          if (ImageItem = FHotItem) then
          begin
            // If hovered item is ALSO Selected, do Breathing, don't lock zoom
            if (ImageItem = FSelectedImage) and FBreathingEnabled then
            begin
              if FDraggingSelected or (FDraggingImage and (ImageItem = FDraggedImage)) then
                TargetZoom := 1.0
              else
                TargetZoom := 1.02 + BREATHING_AMPLITUDE * 0.2 * (Sin(FBreathingPhase * 2 * Pi) + 1.0);
            end
            else
              TargetZoom := FHotZoomMaxFactor;
          end
          // B. WAVE HIT (Medium Priority - only if not hovered)
          else if WaveHit then
          begin
            // TargetZoom is already set by the Wave Logic above
            // We do nothing here, just fall through to Apply Physics
          end
          // C. SELECTED ITEM (Breathing Logic)
          else if (ImageItem = FSelectedImage) then
          begin
            if FBreathingEnabled then
            begin
              if FDraggingSelected or (FDraggingImage and (ImageItem = FDraggedImage)) then
              begin
                TargetZoom := 1.0;
              end
              else
              begin
                // Breathing INWARD only!
                // Sinus range -1 to 1 -> mapped to 1.0 down to (2.0 - BREATHING_AMPLITUDE)
                // With BREATHING_AMPLITUDE = 1.1 this gives a smooth 1.0 -> 0.9 -> 1.0 pulse
                TargetZoom := 2.0 - BREATHING_AMPLITUDE + (BREATHING_AMPLITUDE - 1.0) * Sin(FBreathingPhase * 2 * Pi);
              end;
            end
            else
            begin
              TargetZoom := 1.0;
            end;

            // If HotTrack is OFF globally, force to 1.0
            if not FHotTrackZoom then
              TargetZoom := 1.0;
          end
          // D. STATIC ITEM
          else
          begin
            TargetZoom := 1.0;
          end;
        end;
        // ---------------------------------------------------------
        // 4. APPLY PHYSICS (Smoothing)
        // ---------------------------------------------------------
        // Determine direction speed
        if ImageItem.FHotZoom < TargetZoom then
          Speed := HOT_ZOOM_IN_PER_SEC
        else
          Speed := HOT_ZOOM_OUT_PER_SEC;

        // Interpolate
        ImageItem.FHotZoom := ImageItem.FHotZoom + (TargetZoom - ImageItem.FHotZoom) * Speed * DeltaTime;

        // Update the "Public" Target variable used by other checks
        if not FHotTrackZoom then
          ImageItem.FHotZoomTarget := 1.0
        else
          ImageItem.FHotZoomTarget := TargetZoom;

        // ---------------------------------------------------------
        // 5. CLAMPING
        // ---------------------------------------------------------
        // Clamp to Min (allow inward breathing below 1.0, but never shrink to nothing)
        if ImageItem.FHotZoom < 0.8 then
          ImageItem.FHotZoom := 0.8;

        NeedRepaint := True;
      end;
    end;

    { --- Update Breathing Phase }
    if not FDraggingSelected then
      if FBreathingEnabled and (FHotItem <> nil) and (FHotItem = FSelectedImage) then
        FBreathingPhase := Frac(FBreathingPhase + BREATHING_SPEED_PER_SEC * DeltaTime);
  end;

  // Force repaint if background is fading
  if (FBackgroundEffect = beFade) and (FBackgroundFadestage < uSkFlowEffects.MAX_BG_FADE_STEPS) then
    NeedRepaint := True;

  { --- Check if any animations are still running (SAFE VERSION) --- }
  AnyAnimating := FFallingOut;

  // Always run loop if HoverAlive is active to keep thread alive
  if FHoverAlive then
    AnyAnimating := True;

  // Always run loop if AnimatedBackground is active
  if FAnimatedBackground then
    AnyAnimating := True;

  if Assigned(LocalImagesList) and not AnyAnimating then
  begin
    for i := 0 to LocalImagesList.Count - 1 do
    begin
      ImageItem := TImageItem(LocalImagesList[i]);
      if not ((ImageItem.AnimationProgress >= 1.0) and ((ImageItem.ZoomProgress <= 0.0001) or (ImageItem.ZoomProgress >= 0.9999)) and EqualRect(ImageItem.CurrentRect, ImageItem.TargetRect) and (Abs(ImageItem.FHotZoom - ImageItem.FHotZoomTarget) <= 0.006)) then
      begin
        AnyAnimating := True;
        Break;
      end;
    end;
  end;

  if (not FIsClearing) and (FAllFiles.Count = 0) and (FAnimationThread <> nil) then
  begin
    FAnimationThread.Stop;
  end;

  if NeedRepaint or AnyAnimating then
    ThreadSafeRepaint;
end;

// --------------------------------------------------------------
// BOOM / DELETE PHYSICS
// --------------------------------------------------------------
{procedure TSkFlowMotion.DoAnimateBoom(AImageItem: TImageItem; ASync: Boolean);
var
  TempRect: TRectF;
  SP: TSmallPicParticle;
  RandomDir: Integer;
  // Vars for Explosion logic
  ImageCX, ImageCY: Single;
begin
  RandomDir := Random(8) + 1; // 1..8 = 4 directions x 2 diagonals
    // 2. Calculate Center of deleted image
    // VisualRect includes "Zoom" or "Wall Sliding" visual state.
  TempRect := GetVisualRect(AImageItem);

  ImageCX := (TempRect.Left + TempRect.Right) / 2;
  ImageCY := (TempRect.Top + TempRect.Bottom) / 2;

    // 3. Spawn 4 Particles (TopLeft, TopRight, BottomLeft, BottomRight)
  // We use 8 directions (4 corners * 2 diagonals)
  // TSmallPicParticle Index 1
  // Top-Left (0)
  SP.Index := AImageItem.SmallPicIndex;

  // Position (Center + Margin + Offset)
  SP.X := ImageCX - 8; // Fixed Left relative to center
  SP.Y := ImageCY - 8; // Fixed Top relative to center

  SP.Life := 1.0; // Fully Visible

  // Direction: Top-Left -> Move Up / Left
  if (RandomDir = 1) then
  begin
    SP.VX := -10.0 + Random * 10.0; // Move UP (Negative Y)
    SP.VY := -(10.0 + Random * 10.0);
      // Rotate Clockwise (Random start)
    SP.Angle := 10.0 + Random * 10.0; // 10 to 20 deg
    SP.VAngle := -(10.0 + Random * 10.0);
  end
  else if (RandomDir = 2) then
  begin
      // Top-Right (1)
    SP.X := ImageCX + 8.0; // Right
    SP.Y := ImageCY - 8.0; // Top
    SP.VX := 10.0 + Random * 10.0;
    SP.VY := -(10.0 + Random * 10.0);
    SP.Angle := 135 + (Random - 0.5) * 20.0;
    SP.VAngle := -(10.0 + Random * 10.0);
  end
  else if (RandomDir = 3) then
  begin
      // Bottom-Left (1)
    SP.X := ImageCX - 8.0; // Left
    SP.Y := ImageCY + 8.0; // Bottom
    SP.VX := -(10.0 + Random * 10.0);
    SP.VY := 10.0 + Random * 10.0;
    SP.Angle := -45 + (Random - 0.5) * 20.0;
    SP.VAngle := 5.0 + Random * 10.0;
  end
  else if (RandomDir = 4) then
  begin
      // Bottom-Right (1)
    SP.X := ImageCX + 8.0; // Right
    SP.Y := ImageCY + 8.0; // Bottom
    SP.VX := -(10.0 + Random * 10.0);
    SP.VY := 10.0 + Random * 10.0;
    SP.Angle := 45 + (Random - 0.5) * 20.0;
    SP.VAngle := -5.0 + Random * 10.0;
  end
  else if (RandomDir = 5) then
  begin
      // Explosion (All 4 diagonals)
    SP.X := ImageCX;
    SP.Y := ImageCY;

      // Velocity: Random direction (Outward)
    SP.VX := (Random - 0.5) * 30.0;
    SP.VY := (Random - 0.5) * 30.0;

      // Rotation: Fast spin
    SP.Angle := Random * 2 * 30.0;
    SP.VAngle := 20.0 * Random * 10.0;

    SP.Life := 1.0;
    SP.Index := SP.Index; // Re-use index (TopLeft)

    FSmallPicParticles.Add(SP);

      // Top-Right
    SP.Index := SP.Index; // Re-use index
    SP.VX := -SP.VX; // Mirror X
    SP.VY := SP.VY;     // Mirror Y
    SP.Angle := -SP.Angle; // Mirror Angle
    SP.VAngle := -SP.VAngle;
    FSmallPicParticles.Add(SP);

      // Bottom-Left
    SP.Index := SP.Index;
    SP.VX := -SP.VX;
    SP.VY := -SP.VY;
    SP.Angle := -SP.Angle;
    SP.VAngle := SP.VAngle;
    SP.Life := 1.0;
    FSmallPicParticles.Add(SP);

      // Bottom-Right
    SP.Index := SP.Index;
    SP.VX := -SP.VX;
    SP.VY := -SP.VY;
    SP.Angle := SP.Angle;
    SP.VAngle := -SP.VAngle;
    SP.Life := 1.0;
    FSmallPicParticles.Add(SP);
  end;

end;       }


// -----------------------------------------------------------------------------
// LAYOUT ALGORITHM (SORTED GRID)
// -----------------------------------------------------------------------------

procedure TSkFlowmotion.CalculateLayout;
begin
  case FFlowLayout of
    flSorted:
      CalculateLayoutSorted;
    flPlaceholder:
      CalculateLayoutPLACEHOLDER;
  end;
end;

procedure TSkFlowmotion.CalculateLayoutPLACEHOLDER;
begin
  //for other layout
  if FImages.Count = 0 then
    Exit;
  if FInFallAnimation then
    Exit;
  //...........make one

end;

procedure TSkFlowmotion.CalculateLayoutSorted;
var
  Cols, Rows, i, c, r, BestCols, BestRows: Integer;
  ImageItem: TImageItem;
  BaseCellWidth, BaseCellHeight: Integer;
  VCount, AddforZoomed: Integer;
  Grid: TBooleanGrid;
  SpanCols, SpanRows: Integer;
  Placed: Boolean;
  MaxCellWidth: Double;
  ImageAspectRatio: Double;
  VisibleImages: TList;
  SortList: TList;
  TotalCellEstimate: Integer;
  MinCols, MaxColsToTry: Integer;
  PotentialCellWidth, PotentialCellHeight, CellArea: Double;
  CenterX, CenterY: Single;
  SelGridCol, SelGridRow: Integer;
  GridCClamped, GridRClamped: Integer;

  function CompareImageSize(A, B: Pointer): Integer;
  var
    AreaA, AreaB: Int64;
  begin
    if Assigned(TImageItem(A).SkImage) and Assigned(TImageItem(B).SkImage) then
    begin
      AreaA := Int64(TImageItem(A).SkImage.Width) * TImageItem(A).SkImage.Height;
      AreaB := Int64(TImageItem(B).SkImage.Width) * TImageItem(B).SkImage.Height;
      if AreaA > AreaB then
        Result := -1
      else if AreaA < AreaB then
        Result := 1
      else
        Result := 0;
    end
    else
      Result := 0;
  end;

begin
  if FImages.Count = 0 then
    Exit;
  if FInFallAnimation then
    Exit;
  if FIsClearing then
    Exit;

  { --- Phase 1: Collect Visible Images --- }
  // === GRID STABILITY ===
  // We include Selected Image in VisibleImages ONLY if Zooming In Place.
  // This keeps Grid Size (Cols, Rows) stable and prevents rearrangement.
  // If Zoom To Center, we exclude it to create space/hole.
  AddforZoomed := 0;
  VisibleImages := TList.Create;
  try
    for i := 0 to FImages.Count - 1 do
    begin
      ImageItem := TImageItem(FImages[i]);
      if FDraggingSelected and (ImageItem = FSelectedImage) then
        Continue; // Skip layout for dragged selected image

      if (not ImageItem.IsSelected) or (not FZoomSelectedtoCenter) or (not FKeepSpaceforZoomed) then
        VisibleImages.Add(ImageItem);

    end;
    if VisibleImages.Count = 0 then
      Exit;

    { --- Phase 2: Sort by size (Largest first) --- }
    if not FSorted then
    begin
      SortList := TList.Create;
      try
        SortList.Assign(VisibleImages);
        SortList.Sort(@CompareImageSize);
        VisibleImages.Assign(SortList);
      finally
        SortList.Free;
      end;
    end;

    { --- Phase 3: Estimate Grid Size --- }
    // === RAISE GRID SIZE (Higher Slack) ===
    // When KeepSpaceforZoomed and ZoomSelectedtoCenter are TRUE, we must
    // estimate the grid size as if there are MORE items, to create free space.
    if (FSelectedImage <> nil) and FKeepSpaceforZoomed and FZoomSelectedtoCenter then
      VCount := VisibleImages.Count + 3
    else
      VCount := VisibleImages.Count; // Standard exact count

    TotalCellEstimate := 0;
    for i := 0 to VisibleImages.Count - 1 do
    begin
      ImageItem := TImageItem(VisibleImages[i]);
      if not Assigned(ImageItem.SkImage) then
        Continue;
      ImageAspectRatio := ImageItem.SkImage.Width / ImageItem.SkImage.Height;
      if ImageAspectRatio > 1.4 then
        Inc(TotalCellEstimate, 2)
      else if ImageAspectRatio < 0.75 then
        Inc(TotalCellEstimate, 2)
      else
        Inc(TotalCellEstimate, 1);
    end;
    if TotalCellEstimate < VCount then
      TotalCellEstimate := VCount;

    { --- Phase 4: Find Optimal Grid Configuration --- }
    MaxCellWidth := 0;
    BestCols := 0;
    BestRows := 0;
    MinCols := Trunc(Max(3.0, Sqrt(Double(TotalCellEstimate))));
    MaxColsToTry := TotalCellEstimate;
    if MaxColsToTry > 1000 then
      MaxColsToTry := 1000;

    for c := MinCols to MaxColsToTry do
    begin
      r := Ceil(TotalCellEstimate / c);
      if r < 3 then
        r := 3;
      PotentialCellWidth := (Width - FSpacing * (c + 1)) / c;
      PotentialCellHeight := (Height - FSpacing * (r + 1)) / r;
      if (PotentialCellWidth < MIN_CELL_SIZE) or (PotentialCellHeight < MIN_CELL_SIZE) then
        Continue;
      if PotentialCellWidth > MaxCellWidth then
      begin
        MaxCellWidth := PotentialCellWidth;
        BestCols := c;
        BestRows := r;
      end;
    end;
    if BestCols = 0 then
    begin
      BestCols := Trunc(Max(3.0, Sqrt(Double(TotalCellEstimate))));
      BestRows := Max(3, Ceil(TotalCellEstimate / BestCols));
    end;
    if (FSelectedImage <> nil) and FKeepSpaceforZoomed and FZoomSelectedtoCenter then
      Cols := BestCols + 1
    else
      Cols := BestCols;
    Rows := BestRows;

    { --- Phase 5: Place Images in Grid --- }
    BaseCellWidth := Trunc(Max(Double(MIN_CELL_SIZE), (Width - FSpacing * (Cols + 1)) / Cols));
    BaseCellHeight := Trunc(Max(Double(MIN_CELL_SIZE), (Height - FSpacing * (Rows + 1)) / Rows));

    SetLength(Grid, Rows, Cols);
    for r := 0 to Rows - 1 do
      for c := 0 to Cols - 1 do
        Grid[r, c] := False;

    // *** SMART 2x2 BLOCKING ***
    // We block space around selected image to keep others away.
    // This works for both "Zoom To Center" (Blocks Center) and "Zoom In Place" (Blocks At Pos).  //-last one not good enough for now
    if FKeepSpaceforZoomed and FZoomSelectedtoCenter and Assigned(FSelectedImage) then
    begin
      if (FSelectedImage.TargetRect.Right > FSelectedImage.TargetRect.Left) and (FSelectedImage.TargetRect.Bottom > FSelectedImage.TargetRect.Top) then
      begin
        CenterX := (FSelectedImage.TargetRect.Left + FSelectedImage.TargetRect.Right) / 2;
        CenterY := (FSelectedImage.TargetRect.Top + FSelectedImage.TargetRect.Bottom) / 2;
      end
      else
      begin
        CenterX := (FSelectedImage.CurrentRect.Left + FSelectedImage.CurrentRect.Right) / 2;
        CenterY := (FSelectedImage.CurrentRect.Top + FSelectedImage.CurrentRect.Bottom) / 2;
      end;

      if (BaseCellWidth + FSpacing) > 0 then
        SelGridCol := Trunc((CenterX - FSpacing) / (BaseCellWidth + FSpacing))
      else
        SelGridCol := 0;

      if (BaseCellHeight + FSpacing) > 0 then
        SelGridRow := Trunc((CenterY - FSpacing) / (BaseCellHeight + FSpacing))
      else
        SelGridRow := 0;

      if SelGridCol < 0 then
        SelGridCol := 0;
      if SelGridCol >= Cols then
        SelGridCol := Cols - 1;
      if SelGridRow < 0 then
        SelGridRow := 0;
      if SelGridRow >= Rows then
        SelGridRow := Rows - 1;

      // Block 2x2 area (Indices: Row-1, Row, Row+1 x Col-1, Col, Col+1)
      // This ensures other images don't sit right next to the selected one.
      for r := Max(0, SelGridRow - 1) to Min(Rows - 1, SelGridRow + 1) do
        for c := Max(0, SelGridCol - 1) to Min(Cols - 1, SelGridCol + 1) do
          Grid[r, c] := True;
    end;

    // Place other images
    for i := 0 to VisibleImages.Count - 1 do
    begin
      ImageItem := TImageItem(VisibleImages[i]);
      if not Assigned(ImageItem.SkImage) then
        Continue;

      // *** PLACE SELECTED ITEM (MARK OCCUPIED) ***
      // If Zoom In Place, Selected is included in VisibleImages.
      // We must place it to mark the grid cell occupied, but keep it zoomed.
      if ImageItem.IsSelected and (not FZoomSelectedtoCenter) then
      begin
        // Mark the grid cell occupied so others don't overlap.
        // We assume the item corresponds to the current placement loop (r, c).
        // But we need to know WHICH cell.
        // We can't easily know which cell inside this loop without complex state.
        // ALTERNATIVE: We let it fall through to PlaceImage logic below.
      end;

      // *** FREEFLOAT LOGIC ***
      if FFreeFloat and (not IsRectEmpty(ImageItem.TargetRect)) then
      begin
        if IsRectEmpty(ImageItem.OriginalTargetRect) then
          ImageItem.OriginalTargetRect := ImageItem.TargetRect;
        Continue;
      end;

      // *** KEEP ALREADY-PLACED ITEMS AT THEIR POSITION ***
      // Only items the user dragged to a custom position (FHasCustomPos)
      // keep their rect; their cells are marked occupied so new items fill
      // the remaining free cells instead. All other items are re-placed
      // so they reliably return to their grid cell after zoom-out.
      if ImageItem.FHasCustomPos and (not FPageChangeInProgress) then
      begin
        // Derive the grid cell of the current position from the cell metrics
        if (BaseCellWidth + FSpacing) > 0 then
          SelGridCol := Trunc((((ImageItem.TargetRect.Left + ImageItem.TargetRect.Right) div 2) - FSpacing) / (BaseCellWidth + FSpacing))
        else
          SelGridCol := 0;
        if (BaseCellHeight + FSpacing) > 0 then
          SelGridRow := Trunc((((ImageItem.TargetRect.Top + ImageItem.TargetRect.Bottom) div 2) - FSpacing) / (BaseCellHeight + FSpacing))
        else
          SelGridRow := 0;

        if SelGridCol < 0 then
          SelGridCol := 0;
        if SelGridCol >= Cols then
          SelGridCol := Cols - 1;
        if SelGridRow < 0 then
          SelGridRow := 0;
        if SelGridRow >= Rows then
          SelGridRow := Rows - 1;

        // Wide/tall images occupy two cells, exactly like fresh placement
        ImageAspectRatio := ImageItem.SkImage.Width / ImageItem.SkImage.Height;
        if ImageAspectRatio > 1.4 then
        begin
          SpanCols := 2;
          SpanRows := 1;
        end
        else if ImageAspectRatio < 0.75 then
        begin
          SpanCols := 1;
          SpanRows := 2;
        end
        else
        begin
          SpanCols := 1;
          SpanRows := 1;
        end;

        MarkAreaOccupied(Grid, SelGridRow, SelGridCol, SpanRows, SpanCols);
        Continue;
      end;

      // Normal Placement Logic
      ImageAspectRatio := ImageItem.SkImage.Width / ImageItem.SkImage.Height;
      if ImageAspectRatio > 1.4 then
      begin
        SpanCols := 2;
        SpanRows := 1;
      end
      else if ImageAspectRatio < 0.75 then
      begin
        SpanCols := 1;
        SpanRows := 2;
      end
      else
      begin
        SpanCols := 1;
        SpanRows := 1;
      end;

      Placed := False;
      { Try to find a free spot }
      for r := 0 to Rows - SpanRows do
      begin
        for c := 0 to Cols - SpanCols do
        begin
          if IsAreaFree(Grid, r, c, SpanRows, SpanCols) then
          begin
            if PlaceImage(ImageItem, Grid, r, c, SpanRows, SpanCols, BaseCellWidth, BaseCellHeight) then
              Placed := True;
            Break;
          end;
        end;
        if Placed then
          Break;
      end;
      { Fallback: Force to 1x1 if needed }
      if not Placed then
      begin
        for r := 0 to Rows - 1 do
        begin
          for c := 0 to Cols - 1 do
          begin
            if IsAreaFree(Grid, r, c, 1, 1) then
            begin
              PlaceImage(ImageItem, Grid, r, c, 1, 1, BaseCellWidth, BaseCellHeight);
              Placed := True;
              Break;
            end;
          end;
          if Placed then
            Break;
        end;
      end;
    end;

  { --- HIGHLIGHTER LOGIC: UPDATE TARGET IF LAYOUT CHANGED --- }
  // If the highlighter is active and targeting the selected image,
  // we need to update the target because the layout just moved the image!
    if (FAliveHighlighter <> nil) and (FAliveHighlighter.Active) and Assigned(FSelectedImage) then
    begin
    // Check if the selected image is actually in our visual list (FImages)
      if FImages.IndexOf(FSelectedImage) >= 0 then
        SendAliveHighlighterToImage(FCurrentSelectedIndex);
    end;

  finally
    VisibleImages.Free;
  end;
end;

function TSkFlowmotion.IsAreaFree(const Grid: TBooleanGrid; Row, Col, SpanRows, SpanCols: Integer): Boolean;
var
  r, c: Integer;
begin
  { --- Phase 1: Bounds Check --- }
  if (Row < 0) or (Col < 0) or (Row + SpanRows > Length(Grid)) or (Col + SpanCols > Length(Grid[0])) then
  begin
    Result := False;
    Exit;
  end;

  { --- Phase 2: Normal Grid Occupation Check --- }
  // This checks cells that were marked by MarkGridRectsOverlapping
  // (Or normally occupied items)
  for r := Row to Row + SpanRows - 1 do
    for c := Col to Col + SpanCols - 1 do
      if Grid[r, c] then
      begin
        Result := False;
        Exit;
      end;

  { --- Phase 3: User Defined KeepAreaFreeRect Check --- }
  if not IsRectEmpty(FKeepAreaFreeRect) then
  begin
    if IntersectRect(FKeepAreaFreeRect, Rect(0, 0, 0, 0)) then // Dummy rect
    begin
      // Simplified check: reject if new placement intersects user rect
      Result := False;
      Exit;
    end;
  end;

  Result := True;
end;

procedure TSkFlowmotion.MarkAreaOccupied(var Grid: TBooleanGrid; Row, Col, SpanRows, SpanCols: Integer);
var
  r, c: Integer;
begin
  for r := Row to Row + SpanRows - 1 do
    for c := Col to Col + SpanCols - 1 do
      if (r >= 0) and (r < Length(Grid)) and (c >= 0) and (c < Length(Grid[0])) then
        Grid[r, c] := True;
end;

function TSkFlowmotion.PlaceImage(ImageItem: TImageItem; var Grid: TBooleanGrid; Row, Col, SpanRows, SpanCols: Integer; BaseCellWidth, BaseCellHeight: Integer): Boolean;
var
  X, Y: Integer;
  CellWidth, CellHeight: Integer;
  ImageSize: TSize;
  DummyRect: TRect;
  OldTargetRect: TRect;
  NewTargetRect: TRect;
  TargetSnapSize: TSize;
begin
  if ImageItem.SkImage = nil then
  begin
    Result := True;
    Exit;
  end;
  { Calculate cell position and size }
  X := FSpacing + Col * (BaseCellWidth + FSpacing);
  Y := FSpacing + Row * (BaseCellHeight + FSpacing);
  CellWidth := SpanCols * BaseCellWidth + (SpanCols - 1) * FSpacing;
  CellHeight := SpanRows * BaseCellHeight + (SpanRows - 1) * FSpacing;
  { Optimal image size preserving aspect ratio }
  ImageSize := GetOptimalSize(ImageItem.SkImage.Width, ImageItem.SkImage.Height, CellWidth, CellHeight);
  { Center image in cell }
  X := X + (CellWidth - ImageSize.cx) div 2;
  Y := Y + (CellHeight - ImageSize.cy) div 2;
  { Bounds clamping }
  if X < 0 then
    X := 0;
  if Y < 0 then
    Y := 0;
  if X + ImageSize.cx > Width then
    X := trunc(Width - ImageSize.cx);
  if Y + ImageSize.cy > Height then
    Y := trunc(Height - ImageSize.cy);

  OldTargetRect := ImageItem.TargetRect;
  NewTargetRect := Rect(X, Y, X + ImageSize.cx, Y + ImageSize.cy);

  { === PIXEL-EXACT CHECK FOR KeepAreaFreeRect === }
  if not IsRectEmpty(FKeepAreaFreeRect) then
  begin
    if IntersectRect(DummyRect, NewTargetRect, FKeepAreaFreeRect) then
    begin
      Result := False;
      Exit;
    end;
  end;

  ImageItem.TargetRect := NewTargetRect;

  if (not ImageItem.FEntryCompleted) or (not EqualRect(OldTargetRect, NewTargetRect)) then
  begin
    if IsRectEmpty(ImageItem.CurrentRect) then
      ImageItem.StartRect := ImageItem.TargetRect
    else
      ImageItem.StartRect := ImageItem.CurrentRect;
    ImageItem.AnimationProgress := 0;
    ImageItem.Animating := True;
  end;

  if not ImageItem.Animating then
  begin
    TargetSnapSize.cx := ImageSize.cx;
    TargetSnapSize.cy := ImageSize.cy;
    UpdateGridSnapshot(ImageItem, TargetSnapSize);
  end;

  MarkAreaOccupied(Grid, Row, Col, SpanRows, SpanCols);
  Result := True;
end;


procedure TSkFlowmotion.SetCornerRadius(const Value: Single);
begin
  if FCornerRadius <> Value then
  begin
    FCornerRadius := Value;
    Repaint;
  end;
end;

procedure TSkFlowmotion.SetRotationAllowed(const Value: Boolean);
begin
  FRotationAllowed := Value;
end;

procedure TSkFlowmotion.SetAnimatedBackground(const Value: Boolean);
begin
  if FAnimatedBackground <> Value then
  begin
    FAnimatedBackground := Value;
    if FAnimatedBackground and (FBackgroundEffect = uSkFlowEffects.beRealMatrix) then
      InitMatrix;
    Repaint;
  end;
end;

function TSkFlowmotion.GetRotateHandleRect(const ItemRect: TRect): TRect;
var
  Margin, HandleSize: Integer;
begin
  HandleSize := FRotateHandleSize; // Size of the dot
  Margin := FSmallpicMargin;     // Distance from edge
  //raise matching to round edges
  if FRoundEdges > 0 then
    Margin := Margin + Round(FRoundEdges * 0.7);

  case FRotateHandlePosition of
    spTopLeft:
      Result := Rect(ItemRect.Left + Margin, ItemRect.Top + Margin, ItemRect.Left + Margin + HandleSize, ItemRect.Top + Margin + HandleSize);
    spTopRight:
      Result := Rect(ItemRect.Right - Margin - HandleSize, ItemRect.Top + Margin, ItemRect.Right - Margin, ItemRect.Top + Margin + HandleSize);
    spBottomLeft:
      Result := Rect(ItemRect.Left + Margin, ItemRect.Bottom - Margin - HandleSize, ItemRect.Left + Margin + HandleSize, ItemRect.Bottom - Margin);
    spBottomRight:
      Result := Rect(ItemRect.Right - Margin - HandleSize, ItemRect.Bottom - Margin - HandleSize, ItemRect.Right - Margin, ItemRect.Bottom - Margin);
  end;
end;

end.

