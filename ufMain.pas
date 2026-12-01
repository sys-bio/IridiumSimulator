unit ufMain;

{ Application shell.

  Responsibilities:
    * Own the single TModelSession (the model state).
    * Own the single TFrameSliderContainer (the shared slider panel).
    * Own the plot.
    * Host the analysis frames in LayoutContainer; show one at a time.
    * Implement IAnalysisContext so frames can reach shared services
      without referring back to frmMain. }

interface

uses
  {$IFDEF MSWINDOWS}
      Winapi.Windows, Winapi.ShellAPI,
  {$ENDIF}
  {$IFDEF POSIX}
      Posix.Stdlib,
  {$ENDIF POSIX}

  System.SysUtils,
  FMX.Styles,
  System.Types,
  System.UIConsts,
  System.UITypes,
  System.Classes,
  System.Variants,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Graphics, FMX.Dialogs,
  FMX.Memo.Types, FMX.Controls.Presentation, FMX.ScrollBox, FMX.Memo,
  FMX.StdCtrls, FMX.Layouts,
  System.Skia, FMX.Skia,
  System.JSON,
  Generics.Collections,
  SkPlotPaintBox,
  uRR2DSimpleMatrix,
  uAnalysisTypes,
  uModelSession,
  uFrameSliderContainer,
  uFrameTimeCourse,
  uFrameSteadyState,
  uFrameParameterScan,
  uFrameMetadata,
  ufAbout,
  uColorList,
  FMX.Menus,
  FMX.Edit,
  FMX.EditBox,
  FMX.BehaviorManager,
  FMX.NumberBox,
  FMX.Objects,
  uBuiltInModels,
  uCommonTypes,
  uPreferences,
  Sim.Meta,
  Sim.Meta.Types,
  Sim.Meta.Model,
  Sim.Meta.Registry,
  Sim.Meta.Python,
  uAsciiExport,
  Sim.Meta.SedML.Export,
  uMetaExperiments,
  uMetaOutput,
  uMetaSymbolProvider,
  FMX.SpinBox, FMX.TabControl,
  FMX.ListBox,
  System.Math.Vectors, FMX.Controls3D,
  FMX.Layers3D, uSkiaCodeEditor, uPlotAnnotation, uRhoMarkdownViewer,
  System.Math, System.Threading, uBioModelsCache,
  { The checker: its options record and registry appear in the class
    declaration below, so both belong in the interface uses. }
  ufRateLawOptions, RateLaw.Registry;

const
    VERSION = '1.0.1';

type
  TfrmMain = class(TForm, IAnalysisContext)
    Layout1: TLayout;
    Layout2: TLayout;
    Layout3: TLayout;
    Layout4: TLayout;
    Layout6: TLayout;
    SliderContainer: TLayout;
    LayoutContainer: TLayout;
    MainMenu1: TMainMenu;
    mnuFile: TMenuItem;
    mnuEdit: TMenuItem;
    mnuSave: TMenuItem;
    mnuQuit: TMenuItem;
    OpenDialogAnt: TOpenDialog;
    SaveDialogAnt: TSaveDialog;
    SavePDFDialog: TSaveDialog;
    Splitter1: TSplitter;
    mnuNew: TMenuItem;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    mnuHelp: TMenuItem;
    mnuGeneralHelp: TMenuItem;
    mnuHelpAntimony: TMenuItem;
    MenuItem6: TMenuItem;
    mnuAbout: TMenuItem;
    btnNew: TSpeedButton;
    Image8: TImage;
    btnLoadAntimony: TSpeedButton;
    Image1: TImage;
    btnSave: TSpeedButton;
    Image9: TImage;
    Rectangle2: TRectangle;
    btnTimeCourse: TSpeedButton;
    Image2: TImage;
    btnSteadyState: TSpeedButton;
    Image3: TImage;
    btnScan: TSpeedButton;
    Image6: TImage;
    LayoutEditorPanel: TLayout;
    Layout7: TLayout;
    chkShowLineNumbers: TCheckBox;
    spFontSize: TSpinBox;
    lblFontSize: TLabel;
    mnuImportSBML: TMenuItem;
    mnuExportSBML: TMenuItem;
    MenuItem5: TMenuItem;
    SaveSBMLDialog: TSaveDialog;
    OpenSBMLDialog: TOpenDialog;
    SaveCSVDialog: TSaveDialog;
    StyleBook1: TStyleBook;
    Splitter2: TSplitter;
    TabControl1: TTabControl;
    tbPlot: TTabItem;
    tbTextView: TTabItem;
    Layout8: TLayout;
    Layout5: TLayout;
    chkAutoscaleX: TCheckBox;
    chkAutoScaleY: TCheckBox;
    lblXMin: TLabel;
    lblYMin: TLabel;
    lblYMax: TLabel;
    lblXMax: TLabel;
    chkShowLegend: TCheckBox;
    btnEditGraph: TButton;
    btnLoadCSV: TButton;
    btnClearData: TButton;
    OpenDialog1: TOpenDialog;
    btnShowData: TButton;
    moTextView: TMemo;
    Layout9: TLayout;
    btnExportCSV: TButton;
    nubDecimalPlaces: TSpinBox;
    Label1: TLabel;
    btnCopyToClipBoard: TButton;
    tbSteadyState: TTabItem;
    sbSteadyState: TScrollBox;
    edtXMin: TEdit;
    edtXMax: TEdit;
    edtYMin: TEdit;
    edtYMax: TEdit;
    Layout3D1: TLayout3D;
    pnlButtons: TLayout;
    Rectangle1: TRectangle;
    btnGeneratePython: TSpeedButton;
    Image4: TImage;
    pnlExampleModels: TLayout;
    cboExampleModels: TComboBox;
    Label2: TLabel;
    Plot: TSkPlotPaintBox;
    mnuGoToWedIridium: TMenuItem;
    GroupBox1: TGroupBox;
    Label3: TLabel;
    cboLoadedFilename: TComboBox;
    Label4: TLabel;
    lblParameterName: TLabel;
    btnCopyToStorage: TButton;
    Label5: TLabel;
    chkOverlayData: TCheckBox;
    moAntimony: TSkiaCodeEditor;
    tbHelp: TTabItem;
    HelpViewer: TRhoMarkdownViewer;
    Layout10: TLayout;
    btnAntimonyHelp: TButton;
    btnSimulationHelp: TButton;
    btnLighDark: TButton;
    mnuExportTelluriumScript: TMenuItem;
    mnuExportSEDMLFile: TMenuItem;
    mnuExportCOMBINEArchve: TMenuItem;
    MenuItem9: TMenuItem;
    mnuSaveAs: TMenuItem;
    mnuLoadRecentFile: TMenuItem;
    btnModelChecker: TSpeedButton;
    Image5: TImage;
    tbMarkdownOutput: TTabItem;
    Layout11: TLayout;
    ReportViewer: TRhoMarkdownViewer;
    btnReportLighDark: TButton;
    btnCopyReport: TButton;
    btnSaveReportToPDF: TButton;
    btnStochastic: TSpeedButton;
    Image7: TImage;
    mnuEditUndo: TMenuItem;
    mnuEditRedo: TMenuItem;
    mnuEditSep1: TMenuItem;
    mnuEditCut: TMenuItem;
    mnuEditCopy: TMenuItem;
    mnuEditPaste: TMenuItem;
    mnuEditSep2: TMenuItem;
    mnuEditSelectAll: TMenuItem;
    procedure mnuEditUndoClick(Sender: TObject);
    procedure mnuEditRedoClick(Sender: TObject);
    procedure mnuEditCutClick(Sender: TObject);
    procedure mnuEditCopyClick(Sender: TObject);
    procedure mnuEditPasteClick(Sender: TObject);
    procedure mnuEditSelectAllClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure btnTimeCourse1Click(Sender: TObject);
    procedure btnSteadyStateClick(Sender: TObject);
    procedure moAntimony1ChangeTracking(Sender: TObject);
    procedure mnuLoadFileClick(Sender: TObject);
    procedure mnuSaveClick(Sender: TObject);
    procedure chkAutoscaleXChange(Sender: TObject);
    procedure chkAutoScaleYChange(Sender: TObject);
    procedure chkShowLegendChange(Sender: TObject);
    procedure btnEditGraphClick(Sender: TObject);
    procedure btnLoadCSVClick(Sender: TObject);
    procedure btnClearDataClick(Sender: TObject);
    procedure mnuNewClick(Sender: TObject);
    procedure mnuQuitClick(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    { A close was asked for while a stochastic ensemble was running, refused,
      and is waiting for the run to unwind. }
    procedure EnsembleFinished(Sender: TObject);
    procedure mnuHelpAntimonyClick(Sender: TObject);
    procedure btnLoadAntimonyClick(Sender: TObject);
    procedure btnSaveClick(Sender: TObject);
    procedure btnScanClick(Sender: TObject);
    procedure spFontSizeChange(Sender: TObject);
    procedure mnuExportSBMLClick(Sender: TObject);
    procedure mnuImportSBMLClick(Sender: TObject);
    procedure btnShowDataClick(Sender: TObject);
    procedure mnuAboutClick(Sender: TObject);
    procedure btnExportCSVClick(Sender: TObject);
    procedure nubDecimalPlacesChange(Sender: TObject);
    procedure btnCopyToClipBoardClick(Sender: TObject);
    procedure TabControl1Change(Sender: TObject);
    procedure moAntimony1PresentationNameChoosing(Sender: TObject;
      var PresenterName: string);
    procedure chkShowLineNumbersChange(Sender: TObject);
    procedure cboExampleModelsChange(Sender: TObject);
    procedure edtXMinKeyDow(Sender: TObject; var Key: Word;
      var KeyChar: WideChar; Shift: TShiftState);
    procedure edtXMinExit(Sender: TObject);
    procedure edtXMaxExit(Sender: TObject);
    procedure edtXMaxKeyDown(Sender: TObject; var Key: Word;
      var KeyChar: WideChar; Shift: TShiftState);
    procedure edtYMinKeyDown(Sender: TObject; var Key: Word;
      var KeyChar: WideChar; Shift: TShiftState);
    procedure edtYMinExit(Sender: TObject);
    procedure edtYMaxKeyDown(Sender: TObject; var Key: Word;
      var KeyChar: WideChar; Shift: TShiftState);
    procedure edtYMaxExit(Sender: TObject);
    procedure FormPaint(Sender: TObject; Canvas: TCanvas; const ARect: TRectF);
    procedure btnGeneratePythonClick(Sender: TObject);
    procedure btnModelCheckerClick(Sender: TObject);
    procedure RateLawOptionsClick(Sender: TObject);
    procedure btnGenerateMetaScriptClick(Sender: TObject);
    procedure mnuGoToWedIridiumClick(Sender: TObject);
    procedure mnuGeneralHelpClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure FormDestroy(Sender: TObject);
    procedure cboLoadedFilenameChange(Sender: TObject);
    procedure btnCopyToStorageClick(Sender: TObject);
    procedure Splitter2MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Single);
    procedure Splitter2Moved(Sender: TObject);
    procedure moAntimony1ViewportPositionChange(Sender: TObject;
      const OldViewportPosition, NewViewportPosition: TPointF;
      const ContentSizeChanged: Boolean);
    procedure btnAntimonyHelpClick(Sender: TObject);
    procedure btnSimulationHelpClick(Sender: TObject);
    procedure btnRateLawHelpClick(Sender: TObject);
    procedure btnLighDarkClick(Sender: TObject);

    procedure mnuExportTelluriumScriptClick(Sender: TObject);
    procedure mnuExportSEDMLFileClick(Sender: TObject);
    procedure mnuExportCOMBINEArchveClick(Sender: TObject);
    procedure mnuSaveAsClick(Sender: TObject);
    procedure btnReportLighDarkClick(Sender: TObject);
    procedure btnCopyReportClick(Sender: TObject);
    procedure btnSaveReportToPDFClick(Sender: TObject);
    procedure btnStochasticClick(Sender: TObject);
  private
    FSession:          TModelSession;
    FSliderFrame:      TFrameSliderContainer;
    FFrameTimeCourse:  TFrameTimeCourse;
    FFrameSteadyState: TFrameSteadyState;
    FFrameParameterScan: TFrameParameterScan;
    { The metadata report. Not an analysis: it computes nothing and plots
      nothing, so ActiveAnalysisKey deliberately has no entry for it and
      the shell's plot-styling / loaded-data bookkeeping skips it. }
    FFrameMetadata:    TFrameMetadata;
    FActiveFrame:      TFrame;

    { When True, the next PlotBeginRebuild skips its styling snapshot. Set on
      every frame switch so the incoming frame's first rebuild does not capture
      the outgoing frame's leftover series under the incoming frame's key. }
    FSuppressPlotSnapshot: Boolean;

    { The X-axis title PlotData derived from the X column, and the value it
      held when the last snapshot was taken. A styling snapshot serialises
      the axis title TEXT along with its font and colour, so restoring it
      after a rebuild puts the previous X column's name back — which is why
      changing the X selection redrew the plot but left the label behind.
      Comparing the restored text against the auto value at snapshot time
      tells the two cases apart: unchanged means nobody had renamed the
      axis, so the fresh column name should win; different means the user
      (or an @plot xlabel) titled it deliberately and it must be kept. }
    FAutoXTitle:         string;
    FSnapshotAutoXTitle: string;

    { ── BioModels search ──────────────────────────────────────────────
      A search box in the top strip whose results drop down under it.
      Every control here is built in code: the .fmx is multi-megabyte and
      the dropdown has to be a child of the FORM rather than of the strip,
      so it can overhang the panels below.

      The cache object is touched only by the search task, which is
      serialised through FBioSearchRunning / FBioSearchAgain — one search
      at a time, with at most one more queued. Fetching a model uses its
      own short-lived cache object, so a click during a search cannot
      share the HTTP client with it. }
    FBioCache:         TBiomodelsCache;
    FBioSearchEdit:    TEdit;
    FBioSearchList:    TListBox;
    FBioSearchTimer:   TTimer;
    { The term the visible results describe, so a reply that arrives after
      the user has typed on can be recognised as stale and dropped. }
    FBioSearchTerm:    string;
    FBioSearchRunning: Boolean;
    FBioSearchAgain:   Boolean;
    FBioFetching:      Boolean;
    { OnChangeTracking does not distinguish typing from an assignment, so
      the "Loading..." message this code puts in the box would otherwise
      be searched for. }
    FBioSuppressSearch: Boolean;

    FCurrentFileName : String;
    { Which example the Examples combo is showing, so a cancelled load can
      put the box back on it. -1 until one has been loaded. }
    FLastExampleIndex: Integer;

    { Window bounds, splitter positions and the recent-files list, read at
      startup and written at shutdown. Never nil once FormCreate has run. }
    FPrefs: TIridiumPreferences;
    FireEvent: Boolean;
    FIsModifiedSinceLastSave: Boolean;

    FDragging  : Boolean;

    { The rate law report, as markdown, held so the Copy button has a source
      and so the viewer can be refilled after a theme switch. It is NOT
      consulted by the Text tab: the report has its own panel, which is what
      lets BuildTextView go back to meaning "the active panel's results". }
    FRateLawReport: string;

    { The checker's settings, restored from preferences at start-up.
      Held here rather than on the registry because the registry is
      rebuilt from disk on every check and would not carry them. }
    FRateLawOptions: TRateLawOptions;
    { Loaded CSV overlays, one catalogue per analysis panel, keyed by
      ActiveAnalysisKey. Owns its values. Reach it through CurrentPanelData
      rather than indexing directly — panels are created on first use. }
    FDataFilesByPanel : TObjectDictionary<string, TPanelDataFiles>;

    { False until the parameter-scan panel is first shown for the current model,
      at which point its observables are seeded from the time-course selection —
      once only. Set back to False on a structural model reload so the next
      model seeds afresh. }
    FScanObservablesSeeded : Boolean;

    { A close was requested while a stochastic ensemble was running. The close
      was refused; EnsembleFinished re-issues it once the run has unwound. }
    FClosePending : Boolean;

    { Stable colour per simulation observable. A series' colour is decided the
      first time that name is plotted and remembered here, so it never depends
      on the observable's position in the (alphabetically sorted) selection set.
      Without this, adding/removing one species re-indexed the palette for every
      other one, producing repeated colours and a curve changing colour when it
      was unchecked and rechecked. Reset on a structural model reload. }
    FSimColorByName : TDictionary<string, TAlphaColor>;

    { ── simulation metadata ────────────────────────────────────────────────
      The model's own @simulate / @plot / @scan block, parsed from the editor
      text. Both objects are rebuilt on every parse; nothing may hold a
      reference across one. See uMetaExperiments for the grouping rules. }
    FMeta:        TSimulationMetadata;
    FExperiments: TMetaExperimentSet;

    { Full path of the loaded model, or '' for untitled / example models.
      Metadata resolves a 'file' key against the directory holding the
      model, never the process working directory (spec 11.4), so the path
      matters and the bare FCurrentFileName will not do. }
    FCurrentFilePath: string;

    { The metadata as it stood when it was last applied to the panels.
      Compared on reload so an edited block can be OFFERED rather than
      applied behind the user's back. }
    FAppliedMetaSig: string;

    { Global opt-out. Off still parses, still reports diagnostics and still
      fills the Experiments list — it only stops the block touching the
      user's controls when a model is opened. }
    FApplyMetaOnOpen: Boolean;

    { The notice strip above the plot. A metadata block lives inside a
      comment and is otherwise invisible, so a model that carries one has
      to say so; without this the presets appear to arrive from nowhere. }
    { ── in-app help ────────────────────────────────────────────────────────
      The Help tab holds a markdown viewer beside the editor, so a document
      can be read while the model it describes is being written. The
      documents are ordinary .md files on disk, deliberately: a lab can
      annotate or extend them, which embedding them in the executable would
      prevent. }
    FHelpDocId:   string;    { document currently loaded, '' if none }
    FHelpScrollY: Single;    { kept current by OnScroll, so returning to
                               the tab resumes where the reader was }
    FHelpDark:    Boolean;

    FMetaBar:      TLayout;
    FMetaBarLabel: TLabel;
    FMetaBarApply: TButton;
    FMetaBarView:  TButton;
    FMetaBarWrite: TButton;
    FMetaBarClose: TButton;
    FMnuMetaApply: TMenuItem;
    { Metadata ▸ Run Experiment. Its children are rebuilt from the
      experiment set every time the Metadata menu is opened, so the list
      describes the block as the editor currently spells it. }
    FMnuMetaRun:   TMenuItem;

    { ── metadata export ────────────────────────────────────────────────────
      Tellurium, SED-ML and COMBINE, all driven from the parsed metadata
      rather than from the panels — so a file authored by hand exports the
      same as one built through the GUI. The existing Python button on the
      time-course panel is a different thing and stays: it exports what is
      on screen, for users who have not learned the metadata format. }
    { Drop every series on the plot — simulation output and loaded overlay data
      alike — plus the loaded-data bookkeeping. For use when the model itself
      changes and nothing on the old plot still describes it. }
    procedure ClearPlotAndLoadedData;
    procedure ClearLoadedDataFiles;
    procedure ClearAllLoadedDataFiles;

    { The loaded-data catalogue of the panel currently showing, created on
      first use. Never nil. }
    function  CurrentPanelData: TPanelDataFiles;

    { Frame-switch halves of the per-panel overlay handling: remember what the
      outgoing panel had on screen, then put the incoming panel's data back. }
    procedure CapturePanelDataState;
    procedure RestorePanelDataState;

    { Loaded data overlays belong to the panel they were loaded on. Styling the
      user edits on a plotted overlay is copied back into that panel's stored
      clones so it survives re-selection and panel switches. }
    procedure SyncOverlayStyleToStorage;

    { Drop the per-analysis plot-styling snapshots (but not DEFAULT_STYLE_KEY),
      for use when the model changes and the old panel styling no longer applies. }
    procedure ClearPanelStyleSnapshots;

    procedure CreateSession;
    procedure CreateSliderContainer;
    procedure CreateAnalysisFrames;

    { Locate a help document. Returns False, with APath naming the places
      searched, when it cannot be found. }
    function  FindHelpFile(const AFileName: string; out APath: string): Boolean;
    procedure ShowHelpDoc(const AId: string; const AAnchor: string = '');
    procedure HelpScrolled(Sender: TObject);
    procedure HelpLinkClicked(Sender: TObject; const AUrl: string);

    { The menu items are designer-created, so only their enabled state is
      managed here. The three routines below are the exports proper,
      called from the .fmx OnClick stubs — named for what they do rather
      than for a menu item, so a caption or a menu move breaks nothing. }
    procedure UpdateExportMenuState;
    procedure ExportTelluriumScript;
    procedure ExportSedML;
    function  SbmlRootNamespace(const ASbml: string): string;
    function  BuildRateLawRegistry: TRateLawRegistry;
    function  RateLawUserDir: string;
    function  RateLawProjectDir: string;
    procedure SaveRateLawOptions;
    procedure ShowRateLawReport;
    procedure CreateRateLawMenu;
    function  BuildTextView: string;
    procedure ExportOmexArchive;
    { Somewhere to write to, defaulted from the model's own name. }
    function  AskExportPath(const ATitle, AFilter, ADefaultExt: string;
                            out APath: string): Boolean;

    { Saving the model itself.

        SaveModelToPath  writes to APath and adopts it as the model's own
                         — name, caption, and the path metadata resolves a
                         'file' key against.
        DoSaveModelAs    always asks.
        DoSaveModel      asks only when there is nowhere to write yet.

      All three answer False when nothing was written, whether the user
      cancelled or the write failed, so a caller can tell "saved" from
      "not saved" — which is what an unsaved-changes prompt needs. }
    function  SaveModelToPath(const APath: string): Boolean;
    function  DoSaveModelAs: Boolean;
    function  DoSaveModel: Boolean;

    { May the current document be thrown away? Call this FIRST in anything
      that replaces what is in the editor — Open, New, Import SBML, an
      example, a BioModels download, closing the app.

      AAction completes 'Save it before ...', e.g. 'opening another model'.
      Answers True when there is nothing to lose, when the user saved, or
      when they chose to discard; False when they cancelled or the save did
      not happen — and False always means "do nothing at all", so a caller
      must exit without touching the editor. }
    function  ConfirmDiscardChanges(const AAction: string): Boolean;

    { Open APath as the current model — the one route in, shared by
      File > Open and the recent-files menu, so both leave the app in the
      same state. Answers False if the file could not be read. Does NOT
      ask about unsaved changes: the caller does that first, because only
      the caller can word the question. }
    function  LoadModelFromFile(const APath: string): Boolean;

    { Preferences. Applied once the form exists and captured as it goes. }
    procedure ApplyPreferences;
    procedure CapturePreferences;
    procedure RebuildRecentFilesMenu;
    procedure RecentFileClick(Sender: TObject);
    procedure NoteRecentFile(const APath: string);
    { Convert the current model to SBML. SED-ML references quantities by
      XPath into SBML, so the archive cannot be built without it. }
    function  BuildSbml(out ASbml: string; out AError: string): Boolean;
    { The export report. Anything dropped or approximated must reach the
      user — someone depositing an archive for a journal needs to know
      what it does and does not capture. }
    procedure ShowExportReport(const AWhat, APath: string;
                               ADiags: TDiagnosticList);

    procedure CreateMetaBar;
    procedure CreateMetaMenu;

    { BioModels search — see the implementation section for how the pieces
      fit together. }
    procedure CreateBioModelsSearch;
    procedure BioSearchChanged(Sender: TObject);
    procedure BioSearchKeyDown(Sender: TObject; var Key: Word;
                               var KeyChar: WideChar; Shift: TShiftState);
    procedure BioSearchTimerTick(Sender: TObject);
    procedure StartBioSearch;
    procedure ShowBioResults(const AResults: TBiomodelArray;
                             const ATerm: string);
    procedure ShowBioMessage(const AText: string);
    procedure PositionBioList;
    procedure HideBioList;
    procedure BioResultClick(const Sender: TCustomListBox;
                             const Item: TListBoxItem);
    procedure LoadBiomodelSBML(const ASBML, AModelID, ATitle: string);
    procedure ShowMetaBar(const AText: string; AShowApply: Boolean);
    procedure HideMetaBar;
    procedure MetaBarApplyClick(Sender: TObject);
    procedure MetaBarCloseClick(Sender: TObject);
    procedure MetaBarViewClick(Sender: TObject);
    procedure MetaBarWriteClick(Sender: TObject);
    procedure OutputStateChanged;
    procedure MetaMenuApplyClick(Sender: TObject);
    procedure MetaMenuOpening(Sender: TObject);
    procedure RebuildRunExperimentMenu;
    procedure MetaRunExperimentClick(Sender: TObject);

    { Re-read the metadata block from the editor. AApplyToPanels = True only
      on the paths that OPEN a model. }
    procedure ParseMetadata(AApplyToPanels: Boolean);
    procedure ApplyMetadataToPanels;
    function  MetadataSignature: string;

    { Settings-store key for the currently active analysis frame, or '' if none
      / unrecognised. Used to persist plot styling per analysis. }
    function ActiveAnalysisKey: string;

    procedure CheckNumberKeys (edt : TEdit; var Key: Word; var KeyChar: WideChar; Shift: TShiftState);

    function  GetAntimonyText: string;
    procedure SessionStateChanged(Sender: TObject);
    procedure ShowAnalysisFrame(ATarget: TFrame);

    procedure SessionModelReloaded(Sender: TObject;  AParameterSetChanged: Boolean);
    procedure AppendToAntimonySource(const ABlock: string;
                                     AReplace: Boolean = False);

    { IAnalysisContext }
    function  GetSession: TModelSession;
    function  GetSliderContainer: TFrameSliderContainer;
    function  GetSteadyStateHost: TScrollBox;
    procedure ShowSteadyStateTab;
    procedure RefreshTextView;
    function  GetMetadata: TSimulationMetadata;
    function  GetMetaExperiments: TMetaExperimentSet;
    procedure ShowHelp(const ATopic: string);

    procedure PlotData(const AData: T2DMatrix;
                       const AXAxisName: string;
                       const AYAxisNames: TArray<string>);
    procedure PlotSetXAxisTitle(const ATitle: string);
    function  PlotColorForName(const AName: string): TAlphaColor;
    procedure PlotStyleEnsembleGroups(AAlpha: Byte; AWidth: Single);
    procedure PlotClearSimulationSeries;
    { Every kind of computed output, as opposed to a data overlay the user
      loaded. Both skSimulation and skEnsemble belong to whichever analysis
      produced them and must go together -- clearing only skSimulation leaves
      the previous run's stochastic trajectories on the plot, where they look
      like part of the new result. }
    procedure ClearComputedSeries;
    procedure PlotAddSeries(ASeries: TObject);
    procedure PlotRedraw;
    procedure PlotBeginRebuild;
    procedure PlotEndRebuild;
    procedure PlotRecolorSimulationSeries(const ANextColor: TFunc<TAlphaColor>);
    procedure PlotApplyMetaStyle(ACmd: TPlotCommand);
    { The '@plot' describing the figure currently on screen, over the task
      ASourceLabel names. The shell builds this rather than the panel: the
      plot is the shell's, and what is drawn is what the command must
      describe. Caller frees. }
    function  BuildMetaPlotCommand(const ASourceLabel: string;
                                   const AYNames: TArray<string>): TPlotCommand;
    procedure PlotCaptureUserStyle;
    procedure PlotRestoreUserStyle;
    { Settings-store key for the active panel's pre-metadata styling, or ''
      if no analysis panel is active. }
    function  UserStyleKey: string;
    function  PlotGetSimulationSeriesInfo: TArray<TPlotSeriesColorInfo>;
    function  PlotGetPlotInfo: TPlotInfo;

    function SelectPdfFileForSaving : string;

    procedure CopyTextToTextWindow (AString : String);

    { What the Edit menu acts on. A menu shortcut is dispatched BEFORE the
      focused control sees the key, so Ctrl+C in, say, a time-course spin
      edit reaches the menu, not the edit. Routing on focus keeps every text
      control's clipboard working; anything else falls back to the Antimony
      editor when it is on screen. nil when there is nothing to act on. }
    function  EditMenuTarget: TFmxObject;
    { The designer stores Ctrl shortcuts; on macOS the convention is Cmd, and
      Ctrl+key is a different key there. Re-maps the Edit items at startup. }
    procedure AdaptEditMenuShortcuts;
  public
    { Public declarations }
    procedure SplitterBeforeMove;
    procedure SplitterAfterMove;
  end;

var
  frmMain: TfrmMain;

implementation

{$R *.fmx}

uses
  IOUtils, uPlotSeries, uColorManager, uAntimonyAPI, uAntimonyTypes, uRoadRunner, ufPlotEditor, uMySplitter, uLanguageKeywords,
  uMetaScriptGen,
  uRateLawModelSource,
  RateLaw.Types, RateLaw.Static, RateLaw.Report;

const
  DEFAULT_SLIDER_HEIGHT = 322.0;

  { TSkPlotPaintBox's own construction defaults. Used only to decide
    whether a generated '@plot' should mention a font size at all — a
    figure still at these sizes has nothing to say about them. }
  DEFAULT_TITLE_FONT_SIZE = 16.0;
  DEFAULT_AXES_FONT_SIZE  = 14.0;

  { Reserved settings-store key holding the plot's pristine styling, captured
    once at startup. Restored for any analysis panel that hasn't been visited
    yet, so a fresh panel starts from defaults (linear axes, autoscale) rather
    than inheriting the styling the previously used panel left on the shared
    plot. Never a real ActiveAnalysisKey, so it can't collide with a panel. }
  DEFAULT_STYLE_KEY = '__default__';

  DefaultModel = '''
      // Load a model from disk, type in a model,
      // or pick one of the example models from
      // the Examples menu

      // Note // is used to indicate a comment

      // eg

      A -> B; k1*A
      B -> C; k2*B
      k1 = 0.35; k2 = 0.2
      A = 10

      // If you're not sure what to do, just
      // click the simulate button to the left
  ''';

{ NOTE: a local TModelErrorState used to be declared here, shadowing the
  real one in uCommonTypes that uAntimonyAPI actually returns. Its only
  user was the SBML export, which declared a variable of the shadow type,
  never assigned it, and then read it — writing whatever happened to be on
  the stack. Removed rather than fixed in place, so the same mistake
  cannot be made again. }


procedure TfrmMain.CheckNumberKeys (edt : TEdit; var Key: Word;  var KeyChar: WideChar; Shift: TShiftState);
var
  CurrentText: string;
begin
  CurrentText := edt.Text;

  // 1. Always allow control keys (Backspace, Delete, Arrow keys, Enter, Tab)
  if KeyChar = #0 then
    Exit;

  // 2. Reject any character not in the allowed scientific notation set
  if not CharInSet(KeyChar, ['0'..'9', '.', 'e', 'E', '+', '-']) then
  begin
    Key := 0;     // Discard the hardware key stroke
    KeyChar := #0; // Discard the character token
    Exit;
  end;

  // 3. Prevent duplicate decimal points
  if (KeyChar = '.') and CurrentText.Contains('.') then
  begin
    Key := 0;
    KeyChar := #0;
    Exit;
  end;

  // 4. Prevent duplicate 'e' or 'E' exponent indicators
  if (CharInSet(KeyChar, ['e', 'E'])) and (CurrentText.Contains('e') or CurrentText.Contains('E')) then
  begin
    Key := 0;
    KeyChar := #0;
    Exit;
  end;
end;
{ ── form lifecycle ───────────────────────────────────────────────────────── }

procedure TfrmMain.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  { First, and outside the try below: the window is still whole here, so
    its bounds and the splitter positions are still readable. Failing to
    write them must not stop the app closing, which Save already
    guarantees by swallowing its own errors. }
  CapturePreferences;
  FPrefs.Save;

  try
    FreeAndNil(FPrefs);
    FSession.Free;
    // Frames and slider frame are owned by Self (TComponent ownership) and will be freed automatically.
    Action := TCloseAction.caFree;
  except
    on E: Exception do
     begin
     ShowMessage('An internal error occurred: ' + E.Message);
     Action := TCloseAction.caFree;
     end;
  end;
end;

{ A stochastic ensemble pumps Application.ProcessMessages so its Cancel button
  stays live -- which means this can be reached from INSIDE the run loop. Let
  the close proceed there and teardown frees the RoadRunner instance while the
  next repeat is about to call into it: an access violation inside the DLL,
  reported by the loop's own error handler as "stochastic run failed".

  So the close is refused, the run is asked to stop, and OnEnsembleFinished
  re-issues it once the loop has genuinely unwound. Re-issued through
  TThread.ForceQueue so it lands on a later message, never on the stack that
  is still inside the run. To the user it is one click with a short pause. }
procedure TfrmMain.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if (FFrameTimeCourse <> nil) and FFrameTimeCourse.IsRunningEnsemble then
  begin
    FClosePending := True;
    FFrameTimeCourse.RequestCancelEnsemble;
    CanClose := False;
    Exit;
  end;

  CanClose := ConfirmDiscardChanges('quitting');
end;

procedure TfrmMain.EnsembleFinished(Sender: TObject);
begin
  if not FClosePending then Exit;
  FClosePending := False;
  { Not Close directly: this runs from the run loop's finally, so the stack is
    still inside RunStochastic. }
  TThread.ForceQueue(nil, procedure begin Close end);
end;

procedure TfrmMain.FormCreate(Sender: TObject);
var
  errMsgAnsi: AnsiString;
  errMsg:     string;
begin
  // This is part of a hack to avoid the tmemo snapping
  // to the top when a user moves the spitters. TMySplitter
  // allows us access the splitter movement before it tries
  // to redraw stuff.
  PPointer(Splitter1)^ := TMySplitter;
  PPointer(Splitter2)^ := TMySplitter;

  AdaptEditMenuShortcuts;

  moAntimony.BackgroundColor := $FF1F1F1F;
  moAntimony.textColor := $FFFFFFFF;
  moAntimony.CaretColor := $FF808080;
  moAntimony.FontSize := 16;
  moAntimony.GutterColor := $FF272727;
  moAntimony.GutterTextColor := $FF808080;
  moAntimony.Highlighter.UseAntimony;
  moAntimony.Highlighter.AddKeywords(AntimonyKeywords);
  moAntimony.Highlighter.MetadataTagColor := claCoral;
  moAntimony.Highlighter.MetadataColor := claLightblue;

  moAntimony.SelectionColor := claCadetblue;//  claCornflowerblue;
  moAntimony.CaretColor := claWhite;

  //moAntimony.SetText (DefaultModel);

  TabControl1.ActiveTab := tbPlot;

  FDataFilesByPanel := TObjectDictionary<string, TPanelDataFiles>.Create([doOwnsValues]);
  FSimColorByName := TDictionary<string, TAlphaColor>.Create;

  { Before anything that might want them. Load never raises and never
    leaves FPrefs nil, so the rest of startup can use it unguarded. }
  FPrefs := TIridiumPreferences.Create;
  FPrefs.Load;

  FLastExampleIndex := -1;
  FireEvent := False;

 for var i := 0 to BuiltInModels.Count - 1 do
     cboExampleModels.Items.AddObject(BuiltInModels[i].DisplayName, BuiltInModels[i]);

  if not LoadAntimonyLibrary(errMsg) then
     begin
     { errMsg distinguishes "not found" from "found but too old" (missing
       entry points), which this message alone cannot. }
     Showmessage ('Unable to load the Antimony library. This is usually the result of a bad installation.'
       + sLineBreak + sLineBreak + errMsg);
     Halt;
     end;
  if not uRoadRunner.loadRoadRunner(errMsgAnsi) then
     begin
     Showmessage ('Unable to find the libRoadRunner library. This is usually the result of a bad installation: ' + string(errMsgAnsi) + ')');
     Halt;
     end;

  CreateSession;
  CreateSliderContainer;
  CreateAnalysisFrames;

  { Declare what this build cannot realise, which is what makes "unknown to
    the format" and "known but not supported here" different messages
    (conformance C5) — the user's remedy differs. Kept out of the registry
    table so the shared library stays tool-neutral. }
  TMetaRegistry.SetUnsupported(['bifurcation', 'sensitivity', 'figure'], []);

  FMeta := TSimulationMetadata.Create;
  FMeta.ToolName    := 'Iridium';
  FMeta.ToolVersion := VERSION;
  { Leave SupportsContinuation False: without a continuation algorithm a
    scan over a steady state may converge to different branches at adjacent
    parameter values and miss multistability entirely, producing a curve
    that looks plausible and is wrong (spec 9.3). The library warns and
    skips it for us. }
  FApplyMetaOnOpen := True;
  CreateMetaBar;
  CreateMetaMenu;
  CreateBioModelsSearch;

  { Restored before the menu is built, so the first check uses what the
    user chose last time rather than the defaults. }
  FRateLawOptions := TRateLawOptions.Default;
  if FPrefs <> nil then
  begin
    FRateLawOptions.Dynamic     := FPrefs.CheckDynamic;
    FRateLawOptions.ShowNotes   := FPrefs.CheckShowNotes;
    FRateLawOptions.DisabledIds := FPrefs.CheckDisabledLaws;
  end;
  CreateRateLawMenu;
  UpdateExportMenuState;
  OutputStateChanged;

  Plot.AutoXScaling := True;
  Plot.AutoYScaling := True;
  Plot.LegendStyle.Visible := True;

  { Snapshot the pristine plot styling now, before any user edits, as the
    baseline a never-visited panel restores. Must precede the first
    ShowAnalysisFrame below. }
  Plot.SaveSettings(DEFAULT_STYLE_KEY);

  FIsModifiedSinceLastSave := False;

  chkAutoscaleX.IsChecked := Plot.AutoXScaling;
  chkAutoscaleY.IsChecked := Plot.AutoYScaling;
  chkShowLegend.IsChecked := Plot.LegendStyle.Visible;

  edtXMin.Enabled := False; edtXmax.Enabled := False;
  lblXMin.Enabled := False; lblXMax.Enabled := False;

  edtYMin.Enabled := False; edtYmax.Enabled := False;
  lblYMin.Enabled := False; lblYMax.Enabled := False;

  edtXMin.Text := '0';
  edtXMax.Text := '20';
  edtYMin.Text := '0';
  edtYMax.Text := '10';

  spFontSize.Value := 16;
  //moAntimony.Font.Size := spFontSize.Value;
  moAntimony.FontSize := spFontSize.Value;

  { Edits to the source must mark the session dirty so the next EnsureLoaded
    re-parses instead of simulating the previously loaded model. Wired here
    rather than in the .fmx: TSkiaCodeEditor fires OnChange on text mutation
    only (not on SetText / load), which is exactly the dirty signal we want. }
  moAntimony.OnChange := moAntimony1ChangeTracking;

  { The three help buttons are wired in the .fmx. These two are not
    designer-visible events, so they are assigned here: OnScroll keeps the
    reading position current, OnLinkClick keeps cross-references inside
    the app instead of opening a browser. }
  HelpViewer.OnScroll    := HelpScrolled;
  HelpViewer.OnLinkClick := HelpLinkClicked;

  { The designed title is the auto title until PlotData derives one, so the
    first rebuild's comparison in PlotEndRebuild has something valid to
    measure against. }
  FAutoXTitle := Plot.XAxisTitle.Text;

  ShowAnalysisFrame(FFrameTimeCourse);   { default view }

  { Last, once every panel and splitter exists: applying a stored layout
    before the controls it sizes are in place would be measured against
    the designed sizes and then overwritten. }
  ApplyPreferences;
  RebuildRecentFilesMenu;

  FireEvent := True;
end;

procedure TfrmMain.FormDestroy(Sender: TObject);
begin
   { doOwnsValues frees each TPanelDataFiles, which frees its datasets. }
   FDataFilesByPanel.Free;
   FSimColorByName.Free;
   { Experiments hold borrowed references into FMeta, so they go first. }
   FExperiments.Free;
   FMeta.Free;
   FBioCache.Free;
end;

{ The overlay catalogue of the panel showing now. Panels get one on first use,
  so every caller can treat the result as present. }
function TfrmMain.CurrentPanelData: TPanelDataFiles;
var
  Key: string;
begin
  Key := ActiveAnalysisKey;
  if not FDataFilesByPanel.TryGetValue(Key, Result) then
  begin
    Result := TPanelDataFiles.Create;
    FDataFilesByPanel.Add(Key, Result);
  end;
end;

{ Drop the loaded data of the panel showing now, and the UI that describes it.
  Other panels keep theirs. }
procedure TfrmMain.ClearLoadedDataFiles;
begin
  CurrentPanelData.ClearFiles;

  FireEvent := False;
  try
    cboLoadedFilename.Clear;
  finally
    FireEvent := True;
  end;
  lblParameterName.Text := 'None';
end;

{ Drop every panel's loaded data. For a model change, where no dataset on any
  panel still describes what is loaded. }
procedure TfrmMain.ClearAllLoadedDataFiles;
begin
  FDataFilesByPanel.Clear;   { doOwnsValues frees the panels and their datasets }

  FireEvent := False;
  try
    cboLoadedFilename.Clear;
  finally
    FireEvent := True;
  end;
  lblParameterName.Text := 'None';
end;

procedure TfrmMain.ClearPlotAndLoadedData;
begin
  Plot.ClearSeries;
  ClearAllLoadedDataFiles;
  Plot.Redraw;
end;

{ Drop the per-analysis plot-styling snapshots (but not DEFAULT_STYLE_KEY),
  for use when the model changes and the old panel styling no longer applies.
  Delete the three analysis keys individually rather than ClearAllSettings, so
  the pristine DEFAULT_STYLE_KEY baseline survives a model change and can still
  style a freshly-visited panel. DeleteSettings is a no-op for absent keys. }
procedure TfrmMain.ClearPanelStyleSnapshots;
begin
  Plot.DeleteSettings('TimeCourse');
  Plot.DeleteSettings('ParameterScan');
  Plot.DeleteSettings('SteadyState');
end;

{ Copy styling the user edited on the plotted data series back into the stored
  clones, so the dropdown's clear-and-re-add (cboLoadedFilenameChange) — and a
  panel switch — re-shows a dataset with the marker colour/shape the user last
  gave it rather than the as-loaded defaults. Matched by SeriesId; only styling
  is copied, the stored data points are left as they were. Only the showing
  panel's datasets can be on the plot, so only its catalogue is searched. }
procedure TfrmMain.SyncOverlayStyleToStorage;
var
  I, J, K: Integer;
  PS: TPlotSeries;
  Style: TJSONObject;
  Files: TList<TLoadDataFile>;
begin
  Files := CurrentPanelData.Files;

  for I := 0 to Plot.Series.Count - 1 do
  begin
    PS := Plot.Series[I];
    if PS.SeriesKind <> skData then Continue;

    for J := 0 to Files.Count - 1 do
      for K := 0 to Files[J].Series.Count - 1 do
        if Files[J].Series[K].SeriesId = PS.SeriesId then
        begin
          Style := PS.SaveStyleToJson;
          try
            Files[J].Series[K].LoadStyleFromJson(Style);
          finally
            Style.Free;
          end;
        end;
  end;
end;

{ Remember what the outgoing panel had on screen: the user's styling edits, the
  exact set of overlays drawn (several, with "overlay data" on) and the dropdown
  selection. Call while that panel is still the active one — the state is stored
  under ActiveAnalysisKey. }
procedure TfrmMain.CapturePanelDataState;
var
  Panel: TPanelDataFiles;
  I: Integer;
begin
  SyncOverlayStyleToStorage;

  Panel := CurrentPanelData;
  Panel.DisplayedIds.Clear;
  for I := 0 to Plot.Series.Count - 1 do
    if Plot.Series[I].SeriesKind = skData then
      Panel.DisplayedIds.Add(Plot.Series[I].SeriesId);

  Panel.SelectedIndex := cboLoadedFilename.ItemIndex;
end;

{ Put the incoming panel's overlays back: refill the filename dropdown from its
  catalogue and re-draw the datasets it was showing. Call after FActiveFrame has
  been switched. A panel with no loaded data ends up with a clear plot and an
  empty dropdown, which is the point — data does not leak between panels.

  The dropdown is refilled from Files in order, so SelectedIndex indexes both. }
procedure TfrmMain.RestorePanelDataState;
var
  Panel: TPanelDataFiles;
  I, J: Integer;
begin
  Plot.ClearSeriesKind(skData);
  Panel := CurrentPanelData;

  { Repopulating fires OnChange, which would re-plot and overwrite the stored
    selection — suppress it and set the plot up here instead. }
  FireEvent := False;
  try
    cboLoadedFilename.Clear;
    for I := 0 to Panel.Files.Count - 1 do
      cboLoadedFilename.Items.Add(Panel.Files[I].FileName);

    if (Panel.SelectedIndex >= 0) and
       (Panel.SelectedIndex < cboLoadedFilename.Items.Count) then
      cboLoadedFilename.ItemIndex := Panel.SelectedIndex
    else
      cboLoadedFilename.ItemIndex := -1;
  finally
    FireEvent := True;
  end;

  if cboLoadedFilename.ItemIndex >= 0 then
    lblParameterName.Text := Panel.Files[cboLoadedFilename.ItemIndex].ParameterName
  else
    lblParameterName.Text := 'None';

  for I := 0 to Panel.Files.Count - 1 do
    for J := 0 to Panel.Files[I].Series.Count - 1 do
      if Panel.DisplayedIds.IndexOf(Panel.Files[I].Series[J].SeriesId) >= 0 then
        Plot.AddSeries(Panel.Files[I].Series[J].Clone);
end;


procedure TfrmMain.SplitterBeforeMove;
begin
  FDragging := True;
end;

procedure TfrmMain.SplitterAfterMove;
begin
  TThread.ForceQueue(nil,
    procedure
    begin
      FDragging := False;
    end);
end;

procedure TfrmMain.FormPaint(Sender: TObject; Canvas: TCanvas;
  const ARect: TRectF);
begin
end;

{ ── construction helpers ─────────────────────────────────────────────────── }

procedure TfrmMain.CreateSession;
begin
  FSession := TModelSession.Create;
  FSession.OnNeedAntimonyText := GetAntimonyText;
  FSession.AddStateListener(SessionStateChanged);
  FSession.AddReloadedListener(SessionModelReloaded);
end;

procedure TfrmMain.CreateSliderContainer;
begin
  FSliderFrame := TFrameSliderContainer.Create(Self);
  FSliderFrame.Parent  := SliderContainer;
  FSliderFrame.Align   := TAlignLayout.Client;
  FSliderFrame.Visible := True;
end;

procedure TfrmMain.CreateAnalysisFrames;
begin
  FFrameTimeCourse := TFrameTimeCourse.Create(Self);
  FFrameTimeCourse.Parent  := LayoutContainer;
  FFrameTimeCourse.Align   := TAlignLayout.Client;
  FFrameTimeCourse.Visible := False;
  FFrameTimeCourse.SetContext(Self);
  { So a close asked for mid-ensemble can be completed once the run stops
    rather than tearing the engine down underneath it. }
  FFrameTimeCourse.OnEnsembleFinished := EnsembleFinished;

  FFrameSteadyState := TFrameSteadyState.Create(Self);
  FFrameSteadyState.Parent  := LayoutContainer;
  FFrameSteadyState.Align   := TAlignLayout.Client;
  FFrameSteadyState.Visible := False;
  FFrameSteadyState.SetContext(Self);

  FFrameParameterScan := TFrameParameterScan.Create(Self);
  FFrameParameterScan.Parent  := LayoutContainer;
  FFrameParameterScan.Align   := TAlignLayout.Client;
  FFrameParameterScan.Visible := False;
  FFrameParameterScan.SetContext(Self);

  FFrameMetadata := TFrameMetadata.Create(Self);
  FFrameMetadata.Parent  := LayoutContainer;
  FFrameMetadata.Align   := TAlignLayout.Client;
  FFrameMetadata.Visible := False;
  FFrameMetadata.SetContext(Self);
end;

{ ── metadata export ──────────────────────────────────────────────────────── }

{ The three export items live in the .fmx, created in the designer, which
  is why they sit above Quit where they belong — appending them in code
  put them after it. Only their enabled state is managed here. }

procedure TfrmMain.UpdateExportMenuState;
var
  Ready: Boolean;
begin
  { These exports describe the experiments the FILE defines, so without a
    metadata block there is nothing to export. Disabled rather than
    failing on click — an item that cannot work should look like it. }
  Ready := (FMeta <> nil) and FMeta.HasMetadata and
           (Length(FMeta.Runnable) > 0);

  mnuExportTelluriumScript.Enabled := Ready;
  mnuExportSEDMLFile.Enabled       := Ready;
  mnuExportCOMBINEArchve.Enabled   := Ready;
end;

function TfrmMain.AskExportPath(const ATitle, AFilter, ADefaultExt: string;
  out APath: string): Boolean;
var
  Dlg: TSaveDialog;
begin
  APath := '';
  Dlg := TSaveDialog.Create(nil);
  try
    Dlg.Title      := ATitle;
    Dlg.Filter     := AFilter;
    Dlg.DefaultExt := ADefaultExt;
    Dlg.Options    := Dlg.Options + [TOpenOption.ofOverwritePrompt];

    { Default to the model's own name and folder — an export almost always
      belongs beside the model it came from. }
    if FCurrentFilePath <> '' then
    begin
      Dlg.InitialDir := ExtractFilePath(FCurrentFilePath);
      Dlg.FileName   := TPath.GetFileNameWithoutExtension(FCurrentFilePath) +
                        '.' + ADefaultExt;
    end
    else
      Dlg.FileName := 'experiment.' + ADefaultExt;

    Result := Dlg.Execute;
    if Result then
      APath := Dlg.FileName;
  finally
    Dlg.Free;
  end;
end;

function TfrmMain.BuildSbml(out ASbml: string; out AError: string): Boolean;
var
  Info: uAntimonyTypes.TModelErrorState;
begin
  ASbml  := '';
  AError := '';
  Info := antimonyToSBML(GetAntimonyText);
  Result := Info.ok;
  if Result then
    ASbml := Info.sbmlStr
  else
    AError := Info.errMsg;
end;

procedure TfrmMain.ShowExportReport(const AWhat, APath: string;
  ADiags: TDiagnosticList);
var
  I: Integer;
  SB: TStringBuilder;
begin
  { A clean export says so briefly. A lossy one has to say what was lost,
    because the user cannot see it from the file and will not find out
    until something downstream is missing. }
  if (ADiags = nil) or (ADiags.Count = 0) then
  begin
    ShowMessage(AWhat + ' written to' + sLineBreak + APath);
    Exit;
  end;

  SB := TStringBuilder.Create;
  try
    SB.AppendLine(AWhat + ' written to');
    SB.AppendLine(APath);
    SB.AppendLine;
    SB.AppendLine(Format('%d item(s) could not be represented exactly:',
      [ADiags.Count]));
    SB.AppendLine;
    for I := 0 to ADiags.Count - 1 do
      SB.AppendLine('  ' + ADiags.Format(I));
    ShowMessage(SB.ToString);
  finally
    SB.Free;
  end;
end;

procedure TfrmMain.ExportTelluriumScript;
var
  Exporter: TPythonExporter;
  Path:     string;
  Symbols:  ISymbolProvider;
begin
  if not AskExportPath('Export Tellurium script',
                       'Python script (*.py)|*.py|All files (*.*)|*.*',
                       'py', Path) then Exit;

  { Symbols are optional here — with them the column selections match the
    specification's defaults, without them they narrow to what the file
    references and the report says so. Loading is not computing, so this
    does not breach the rule that results need an explicit click. }
  try
    if FSession.EnsureLoaded then
      Symbols := TRoadRunnerSymbolProvider.Create(FSession);
  except
    on E: Exception do
      Symbols := nil;   { export the script anyway; the report will note it }
  end;

  Exporter := TPythonExporter.Create(FMeta, GetAntimonyText, Symbols);
  try
    try
      WriteAsciiFile(Path, Exporter.ExportToString);
    except
      on E: Exception do
      begin
        ShowMessage('Export failed: ' + E.Message);
        Exit;
      end;
    end;
    ShowExportReport('Tellurium script', Path, Exporter.Diagnostics);
  finally
    Exporter.Free;
  end;
end;

{ The default namespace declared on the <sbml> root of ASbml, which is what
  the SED-ML's XPath targets have to be resolved against. Empty when it
  cannot be found, in which case the exporter keeps its own default rather
  than writing something wrong. Deliberately a text scan: the level and
  version of what libantimony emits is not ours to assume, and pulling in
  an XML parser to read one attribute would be a poor trade. }
function TfrmMain.SbmlRootNamespace(const ASbml: string): string;
var
  Start, Stop, Tag: Integer;
  Head: string;
begin
  Result := '';

  Tag := Pos('<sbml', ASbml);
  if Tag = 0 then Exit;

  Stop := Pos('>', ASbml, Tag);
  if Stop = 0 then Exit;
  Head := Copy(ASbml, Tag, Stop - Tag + 1);

  { xmlns=, not xmlns:something= — the default namespace is the one the
    unprefixed element names are in. }
  Start := Pos('xmlns="', Head);
  if Start = 0 then Exit;
  Inc(Start, Length('xmlns="'));

  Stop := Pos('"', Head, Start);
  if Stop = 0 then Exit;

  Result := Copy(Head, Start, Stop - Start);
end;

procedure TfrmMain.ExportSedML;
var
  Exporter: TSedMLExporter;
  Path, Err: string;
  Sbml:     string;
  Symbols:  ISymbolProvider;
begin
  { SED-ML identifies quantities by XPath into SBML, so it cannot be
    written without a model that loads. Fail early and say why. }
  try
    if not FSession.EnsureLoaded then
    begin
      ShowMessage('The model must load before it can be exported: ' +
                  FSession.LastError);
      Exit;
    end;
  except
    on E: Exception do
    begin
      ShowMessage('The model must load before it can be exported: ' +
                  E.Message);
      Exit;
    end;
  end;

  if not BuildSbml(Sbml, Err) then
  begin
    ShowMessage('Could not convert the model to SBML: ' + Err);
    Exit;
  end;

  if not AskExportPath('Export SED-ML',
                       'SED-ML (*.sedml)|*.sedml|XML (*.xml)|*.xml',
                       'sedml', Path) then Exit;

  Symbols  := TRoadRunnerSymbolProvider.Create(FSession);
  Exporter := TSedMLExporter.Create(FMeta, Symbols);
  try
    { So the sbml: prefix the targets use is declared as the namespace this
      model is actually in. }
    if SbmlRootNamespace(Sbml) <> '' then
      Exporter.SbmlNamespace := SbmlRootNamespace(Sbml);
    try
      WriteAsciiFile(Path, AsciiXml(Exporter.ExportToString));
    except
      on E: Exception do
      begin
        ShowMessage('Export failed: ' + E.Message);
        Exit;
      end;
    end;
    ShowExportReport('SED-ML', Path, Exporter.Diagnostics);
  finally
    Exporter.Free;
  end;
end;

procedure TfrmMain.mnuExportSEDMLFileClick(Sender: TObject);
begin
  ExportSedML;
end;

procedure TfrmMain.mnuExportTelluriumScriptClick(Sender: TObject);
begin
  ExportTelluriumScript;
end;

procedure TfrmMain.mnuExportCOMBINEArchveClick(Sender: TObject);
begin
  ExportOmexArchive;
end;

procedure TfrmMain.ExportOmexArchive;
var
  Exporter: TSedMLExporter;
  Path, Err: string;
  Sbml:     string;
  Symbols:  ISymbolProvider;
begin
  try
    if not FSession.EnsureLoaded then
    begin
      ShowMessage('The model must load before it can be exported: ' +
                  FSession.LastError);
      Exit;
    end;
  except
    on E: Exception do
    begin
      ShowMessage('The model must load before it can be exported: ' +
                  E.Message);
      Exit;
    end;
  end;

  if not BuildSbml(Sbml, Err) then
  begin
    ShowMessage('Could not convert the model to SBML: ' + Err);
    Exit;
  end;

  if not AskExportPath('Export COMBINE archive',
                       'COMBINE archive (*.omex)|*.omex|All files (*.*)|*.*',
                       'omex', Path) then Exit;

  Symbols  := TRoadRunnerSymbolProvider.Create(FSession);
  Exporter := TSedMLExporter.Create(FMeta, Symbols);
  try
    if SbmlRootNamespace(Sbml) <> '' then
      Exporter.SbmlNamespace := SbmlRootNamespace(Sbml);
    try
      { The archive carries the SBML, the SED-ML, the original Antimony
        with its metadata block, and Dublin Core from @meta. }
      Exporter.ExportToOmex(Path, Sbml);
      AsciiZipTextEntries(Path);
    except
      on E: Exception do
      begin
        ShowMessage('Export failed: ' + E.Message);
        Exit;
      end;
    end;
    ShowExportReport('COMBINE archive', Path, Exporter.Diagnostics);
  finally
    Exporter.Free;
  end;
end;

{ ── in-app help ──────────────────────────────────────────────────────────── }

type
  THelpDoc = record
    Id:       string;   { what ShowHelp names, and what deep links use }
    FileName: string;
    Title:    string;
  end;

const
  { Adding a document is an entry here plus a button; nothing else in the
    help code knows how many there are. }
  HELP_DOCS: array[0..2] of THelpDoc = (
    (Id: 'antimony'; FileName: 'ANTIMONY_MANUAL.md'; Title: 'The Antimony language'),
    (Id: 'metadata'; FileName: 'METADATA_MANUAL.md'; Title: 'Simulation metadata'),
    (Id: 'ratelaws'; FileName: 'RATE_LAW_MANUAL.md'; Title: 'Adding a rate law')
  );

function TfrmMain.FindHelpFile(const AFileName: string;
  out APath: string): Boolean;
var
  ExeDir: string;
  Tried:  TStringList;
  Candidate: string;
  I: Integer;
begin
  Result := False;
  APath  := '';
  ExeDir := ExtractFilePath(ParamStr(0));

  Tried := TStringList.Create;
  try
    { Beside the executable and in its Help folder are where a deployed
      build looks. The two relative paths let a development build read the
      documents straight out of the repository, so the manual can be
      edited and re-read without copying anything. }
    Tried.Add(TPath.Combine(ExeDir, AFileName));
    Tried.Add(TPath.Combine(TPath.Combine(ExeDir, 'Help'), AFileName));
    Tried.Add(TPath.Combine(TPath.Combine(ExeDir, '..\..\Help'), AFileName));
    Tried.Add(TPath.Combine(TPath.Combine(ExeDir, '..\..'), AFileName));

    for I := 0 to Tried.Count - 1 do
    begin
      Candidate := Tried[I];
      if TFile.Exists(Candidate) then
      begin
        APath := Candidate;
        Exit(True);
      end;
    end;

    { Report where we looked, so a missing document is something the user
      can fix rather than a blank panel. }
    APath := Tried.Text;
  finally
    Tried.Free;
  end;
end;

procedure TfrmMain.ShowHelpDoc(const AId: string; const AAnchor: string);
var
  I, Found: Integer;
  Path:     string;
begin
  Found := -1;
  for I := Low(HELP_DOCS) to High(HELP_DOCS) do
    if SameText(HELP_DOCS[I].Id, AId) then
    begin
      Found := I;
      Break;
    end;
  if Found < 0 then Exit;

  { Only reload when the document actually changes: re-reading would throw
    away the reader's position for no reason. }
  if not SameText(FHelpDocId, AId) then
  begin
    if FindHelpFile(HELP_DOCS[Found].FileName, Path) then
      HelpViewer.LoadFromFile(Path)
    else
      { Rendered as markdown, so it reads as a page rather than an error
        box, and names both the file and the places searched. }
      HelpViewer.MarkdownText :=
        '# ' + HELP_DOCS[Found].Title + sLineBreak + sLineBreak +
        'This help document could not be found.' + sLineBreak + sLineBreak +
        'Looking for **' + HELP_DOCS[Found].FileName + '** in:' +
        sLineBreak + sLineBreak +
        '```' + sLineBreak + Path + '```' + sLineBreak + sLineBreak +
        'Help documents are ordinary markdown files. Putting one at any ' +
        'of those locations will make it appear here, so they can be ' +
        'edited, extended or replaced to suit.';

    FHelpDocId   := AId;
    FHelpScrollY := 0;
    { LoadFromFile leaves the viewer light or dark as it was; re-apply so
      a document loaded after the theme was switched matches. }
    if FHelpDark then
      HelpViewer.ApplyTheme(rtDark);
  end;

  TabControl1.ActiveTab := tbHelp;

  if AAnchor <> '' then
    HelpViewer.ScrollToAnchor(AAnchor)
  else
    HelpViewer.SetScrollPos(FHelpScrollY);
end;

procedure TfrmMain.ShowHelp(const ATopic: string);
var
  P: Integer;
begin
  { 'metadata' or 'metadata#parameter-scans'. }
  P := Pos('#', ATopic);
  if P > 0 then
    ShowHelpDoc(Copy(ATopic, 1, P - 1), Copy(ATopic, P + 1, MaxInt))
  else
    ShowHelpDoc(ATopic);
end;

procedure TfrmMain.HelpScrolled(Sender: TObject);
begin
  { Track the position continuously rather than trying to catch the moment
    the tab is left — TabControl1.OnChange fires after the switch and does
    not say what was left behind. }
  if TabControl1.ActiveTab = tbHelp then
    FHelpScrollY := HelpViewer.ScrollY;
end;

procedure TfrmMain.HelpLinkClicked(Sender: TObject; const AUrl: string);
var
  I: Integer;
  Target: string;
begin
  { A bare '#anchor' is a jump within the current document. }
  if AUrl.StartsWith('#') then
  begin
    HelpViewer.ScrollToAnchor(AUrl);
    Exit;
  end;

  { A link to another help document, by file name or by id, keeps the
    reader inside the app. Without this every cross-reference would open
    a browser on a file:// URL, or nothing at all. }
  Target := AUrl;
  for I := Low(HELP_DOCS) to High(HELP_DOCS) do
    if SameText(Target, HELP_DOCS[I].FileName) or
       SameText(Target, HELP_DOCS[I].Id) then
    begin
      ShowHelpDoc(HELP_DOCS[I].Id);
      Exit;
    end;

  { Anything else is a real URL: hand it to the browser. }
  {$IFDEF MSWINDOWS}
  ShellExecute(0, 'OPEN', PChar(AUrl), '', '', SW_SHOWNORMAL);
  {$ENDIF}
  {$IFDEF POSIX}
  _system(PAnsiChar('open ' + AnsiString(AUrl)));
  {$ENDIF}
end;

{ ── simulation metadata ──────────────────────────────────────────────────── }

procedure TfrmMain.CreateMetaBar;

  function MakeButton(const AText: string; AWidth: Single;
                      AHandler: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(Self);
    Result.Parent    := FMetaBar;
    Result.Align     := TAlignLayout.Right;
    Result.Margins.Rect := RectF(4, 5, 4, 5);
    Result.Width     := AWidth;
    Result.Text      := AText;
    Result.OnClick   := AHandler;
  end;

begin
  { Top of the plot area rather than of an analysis panel: the notice
    concerns the model, not whichever panel happens to be showing, and the
    plot area is the one region visible in every mode. }
  FMetaBar := TLayout.Create(Self);
  FMetaBar.Parent  := Layout8;
  FMetaBar.Align   := TAlignLayout.Top;
  FMetaBar.Height  := 34;
  FMetaBar.Visible := False;

  FMetaBarClose := MakeButton('Dismiss', 80, MetaBarCloseClick);
  FMetaBarView  := MakeButton('View', 70, MetaBarViewClick);
  FMetaBarWrite := MakeButton('Write', 90, MetaBarWriteClick);
  FMetaBarWrite.Visible := False;
  FMetaBarApply := MakeButton('Reload settings', 130, MetaBarApplyClick);

  FMetaBarLabel := TLabel.Create(Self);
  FMetaBarLabel.Parent  := FMetaBar;
  FMetaBarLabel.Align   := TAlignLayout.Client;
  FMetaBarLabel.Margins.Rect := RectF(8, 0, 8, 0);
  FMetaBarLabel.VertTextAlign := TTextAlign.Center;
end;

{ ── BioModels search ─────────────────────────────────────────────────────
  Type in the box at the top right; matching models drop down beneath it;
  clicking one downloads its SBML, converts it to Antimony and loads it the
  same way Import SBML does.

  Both the search and the download run off the UI thread — the first search
  of a session downloads the whole cache document, which is far too slow to
  do between keystrokes on the main thread. }

procedure TfrmMain.CreateBioModelsSearch;
var
  Host: TLayout;
begin
  FBioCache := TBiomodelsCache.Create;

  Host := TLayout.Create(Self);
  Host.Parent := Layout4;
  Host.Align  := TAlignLayout.Right;
  Host.Width  := 320;

  FBioSearchEdit := TEdit.Create(Self);
  FBioSearchEdit.Parent      := Host;
  FBioSearchEdit.Align       := TAlignLayout.Client;
  FBioSearchEdit.Margins.Rect := RectF(6, 10, 10, 10);
  FBioSearchEdit.TextPrompt  := 'Search BioModels';
  FBioSearchEdit.Hint        := 'Type at least three characters; ' +
                                'click a result to load that model';
  FBioSearchEdit.ShowHint    := True;
  FBioSearchEdit.OnChangeTracking := BioSearchChanged;
  FBioSearchEdit.OnKeyDown        := BioSearchKeyDown;

  { A child of the FORM, not of the 50-pixel strip, which would clip it to
    its own height. }
  FBioSearchList := TListBox.Create(Self);
  FBioSearchList.Parent      := Self;
  FBioSearchList.Visible     := False;
  FBioSearchList.Height      := 300;
  FBioSearchList.OnItemClick := BioResultClick;

  { Debounce. Searching on every keystroke would queue a search per
    character typed; 350ms is long enough that ordinary typing produces
    one search at the end of a word. }
  FBioSearchTimer := TTimer.Create(Self);
  FBioSearchTimer.Enabled  := False;
  FBioSearchTimer.Interval := 350;
  FBioSearchTimer.OnTimer  := BioSearchTimerTick;
end;

procedure TfrmMain.BioSearchChanged(Sender: TObject);
begin
  if FBioSuppressSearch then Exit;

  FBioSearchTimer.Enabled := False;

  { Below three characters the term matches most of the repository, which
    is neither useful nor quick to render. }
  if Length(Trim(FBioSearchEdit.Text)) < 3 then
  begin
    HideBioList;
    Exit;
  end;

  FBioSearchTimer.Enabled := True;
end;

procedure TfrmMain.BioSearchKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
begin
  if Key = vkEscape then
  begin
    HideBioList;
    Key := 0;
  end
  else if Key = vkReturn then
  begin
    { Don't make the user wait out the debounce. }
    FBioSearchTimer.Enabled := False;
    StartBioSearch;
    Key := 0;
  end;
end;

procedure TfrmMain.BioSearchTimerTick(Sender: TObject);
begin
  FBioSearchTimer.Enabled := False;
  StartBioSearch;
end;

procedure TfrmMain.StartBioSearch;
var
  Term: string;
begin
  Term := Trim(FBioSearchEdit.Text);
  if Term = '' then
  begin
    HideBioList;
    Exit;
  end;

  FBioSearchTerm := Term;

  { One search at a time, with at most one queued behind it. The slow part
    is the cache download the first search does, and a newer term needs it
    just the same — so wait for it rather than starting a second. }
  if FBioSearchRunning then
  begin
    FBioSearchAgain := True;
    Exit;
  end;

  FBioSearchRunning := True;
  ShowBioMessage('Searching...');

  TTask.Run(
    procedure
    var
      Res:    TBiomodelArray;
      Err:    string;
      Wanted: string;
    begin
      Wanted := Term;
      Err    := '';
      try
        Res := FBioCache.Search(Wanted, 40);
      except
        on E: Exception do
        begin
          Res := nil;
          Err := E.Message;
        end;
      end;

      TThread.Queue(nil,
        procedure
        begin
          FBioSearchRunning := False;

          if Err <> '' then
            ShowBioMessage('Search failed: ' + Err)
          else if Wanted = FBioSearchTerm then
            { Stale otherwise: the user typed on while this was running,
              and the queued search below is about to replace it. }
            ShowBioResults(Res, Wanted);

          if FBioSearchAgain then
          begin
            FBioSearchAgain := False;
            StartBioSearch;
          end;
        end);
    end);
end;

procedure TfrmMain.ShowBioResults(const AResults: TBiomodelArray;
  const ATerm: string);
var
  I:    Integer;
  Item: TListBoxItem;
  Desc: string;
begin
  if Length(AResults) = 0 then
  begin
    ShowBioMessage('No models match "' + ATerm + '"');
    Exit;
  end;

  FBioSearchList.BeginUpdate;
  try
    FBioSearchList.Clear;
    for I := 0 to High(AResults) do
    begin
      Desc := AResults[I].Title;
      if Desc = '' then
        Desc := AResults[I].Name;

      Item := TListBoxItem.Create(FBioSearchList);
      Item.Parent := FBioSearchList;
      Item.Text   := AResults[I].ID + '   ' + Desc;
      { The id is what GetModel needs; the row text is for reading. }
      Item.TagString := AResults[I].ID;
      Item.Hint      := Trim(AResults[I].Authors + '  ' + AResults[I].Journal +
                             '  ' + AResults[I].Date);
      Item.ShowHint  := Item.Hint <> '';
    end;
  finally
    FBioSearchList.EndUpdate;
  end;

  PositionBioList;
end;

{ A one-row list saying what is going on. The row carries no id, so
  clicking it does nothing. }
procedure TfrmMain.ShowBioMessage(const AText: string);
var
  Item: TListBoxItem;
begin
  FBioSearchList.BeginUpdate;
  try
    FBioSearchList.Clear;
    Item := TListBoxItem.Create(FBioSearchList);
    Item.Parent    := FBioSearchList;
    Item.Text      := AText;
    Item.TagString := '';
    Item.Enabled   := False;
  finally
    FBioSearchList.EndUpdate;
  end;

  PositionBioList;
end;

procedure TfrmMain.PositionBioList;
var
  P: TPointF;
  W: Single;
begin
  W := 520;
  if W > ClientWidth - 16 then
    W := ClientWidth - 16;

  { Hang the list from the bottom-right corner of the box, so it grows
    leftwards and never runs off the right edge of the window. }
  P := FBioSearchEdit.LocalToAbsolute(
         PointF(FBioSearchEdit.Width, FBioSearchEdit.Height + 2));

  FBioSearchList.Width      := W;
  FBioSearchList.Position.X := Max(8, P.X - W);
  FBioSearchList.Position.Y := P.Y;
  FBioSearchList.Visible    := True;
  FBioSearchList.BringToFront;
end;

procedure TfrmMain.HideBioList;
begin
  if FBioSearchList = nil then Exit;
  FBioSearchList.Visible := False;
  FBioSearchList.Clear;
end;

procedure TfrmMain.BioResultClick(const Sender: TCustomListBox;
  const Item: TListBoxItem);
var
  ModelID: string;
  Title:   string;
begin
  if Item = nil then Exit;

  ModelID := Item.TagString;
  if ModelID = '' then Exit;   { a status row, not a result }

  { One download at a time; the button-equivalent here is the row itself,
    and a second click while the first is in flight would race it. }
  if FBioFetching then Exit;

  Title := Item.Text;

  { Hide now, empty later. TCustomListBox.MouseUp goes on using Item after
    OnItemClick returns (MouseSelectFinish, Item.ScreenToLocal, Item.MouseUp),
    so clearing the list here — which destroys every item, this one included —
    leaves that return path walking freed memory. Windows' allocator keeps the
    block readable and it survives; macOS returns it and the click AVs. }
  FBioSearchList.Visible := False;
  TThread.ForceQueue(nil,
    procedure
    begin
      if (FBioSearchList <> nil) and (not FBioSearchList.Visible) then
        FBioSearchList.Clear;
    end);

  FBioFetching := True;
  FBioSearchEdit.Enabled := False;
  FBioSuppressSearch := True;
  try
    FBioSearchEdit.Text := 'Loading ' + ModelID + '...';
  finally
    FBioSuppressSearch := False;
  end;

  TTask.Run(
    procedure
    var
      SBML: string;
      Err:  string;
      Fetch: TBiomodelsCache;
    begin
      SBML := '';
      Err  := '';
      { Its own cache object: the shared one may be mid-search on the
        search task, and they would be sharing an HTTP client. }
      Fetch := TBiomodelsCache.Create;
      try
        try
          SBML := Fetch.GetModel(ModelID);
        except
          on E: Exception do
            Err := E.Message;
        end;
      finally
        Fetch.Free;
      end;

      TThread.Queue(nil,
        procedure
        begin
          FBioFetching := False;
          FBioSearchEdit.Enabled := True;
          FBioSuppressSearch := True;
          try
            FBioSearchEdit.Text := '';
          finally
            FBioSuppressSearch := False;
          end;

          if Err <> '' then
          begin
            ShowMessage('Could not download ' + ModelID + ': ' + Err);
            Exit;
          end;

          LoadBiomodelSBML(SBML, ModelID, Title);
        end);
    end);
end;

{ The same route Import SBML takes, so a downloaded model arrives in the
  same state as an opened one: nothing computed, no stale plot, and the
  metadata block (SBML has none, but the conversion may produce comments)
  parsed on the way in. }
procedure TfrmMain.LoadBiomodelSBML(const ASBML, AModelID, ATitle: string);
var
  Ant: string;
  AntInfo: uAntimonyTypes.TModelErrorState;
begin
  if Trim(ASBML) = '' then
  begin
    ShowMessage(AModelID + ' returned an empty document.');
    Exit;
  end;

  AntInfo := uAntimonyAPI.sbmlToAntimony(ASBML);
  Ant := AntInfo.sbmlStr;   { holds the Antimony; the field name is historical }
  if (not AntInfo.ok) or (Trim(Ant) = '') then
  begin
    ShowMessage('Could not convert ' + AModelID + ' to Antimony. ' +
                'The model may use SBML features Antimony cannot express.' +
                sLineBreak + sLineBreak + AntInfo.errMsg);
    Exit;
  end;

  { Asked here rather than before the download: the search dropdown fires
    this off a click, and the model is already on the wire by the time
    anything can be shown. Wasting the fetch is better than replacing the
    editor without asking. Runs on the UI thread (TThread.Queue), so a
    modal prompt is safe. }
  if not ConfirmDiscardChanges('loading the downloaded model') then Exit;

  FSession.Unload;
  ClearPlotAndLoadedData;
  moAntimony.SetText(Ant);

  { Downloaded, not opened from disk: no path, so Save prompts for one. }
  FCurrentFileName := AModelID + '.ant';
  FCurrentFilePath := '';
  Caption := 'Iridium II: ' + FCurrentFileName;
  FSession.ClearDirty;
  FIsModifiedSinceLastSave := False;

  ParseMetadata(True);
end;

procedure TfrmMain.CreateMetaMenu;
var
  Top:  TMenuItem;
  Item: TMenuItem;
begin
  { Built in code so the .fmx — which is multi-megabyte — does not have to
    be edited for it. }
  Top := TMenuItem.Create(Self);
  MainMenu1.InsertObject(2, Top);
  Top.Text   := 'Metadata';
  { Opening the menu re-reads the block from the editor, so the run list
    describes what is typed there now rather than what was parsed at the
    last reload. Without this, editing a block and going straight to the
    menu would offer the previous set of labels. }
  Top.OnClick := MetaMenuOpening;

  Item := TMenuItem.Create(Self);
  Item.Parent  := Top;
  Item.Text    := 'Experiments and Diagnostics...';
  Item.OnClick := MetaBarViewClick;

  { Apply an experiment to its own panel and compute it. The one place in
    Iridium where metadata causes a computation — which is why it is
    named for what it does, and why nothing else in the feature does it. }
  FMnuMetaRun := TMenuItem.Create(Self);
  FMnuMetaRun.Parent := Top;
  FMnuMetaRun.Text   := 'Run Experiment';
  { Filled now, not on first open. Nothing parses at start-up, so left
    empty the submenu gains its placeholder row the first time the menu
    opens -- a change of row count, which on macOS recreates the native
    menu bar and closes the menu as it opens (see
    RebuildRunExperimentMenu). The start-up model has no metadata block,
    so the first open's parse finds the same single row. }
  RebuildRunExperimentMenu;

  Item := TMenuItem.Create(Self);
  Item.Parent := Top;
  Item.Text   := '-';

  { The opt-out. Off still parses, still reports and still fills the
    selectors — it only stops the block writing into the user's controls
    when a model is opened. Deliberately global: a per-file "ignore this
    one" would have nowhere to live except the file itself, and writing a
    'please ignore me' marker into someone's model is worse than the
    problem it solves. }
  FMnuMetaApply := TMenuItem.Create(Self);
  FMnuMetaApply.Parent    := Top;
  FMnuMetaApply.Text      := 'Apply Settings When Opening a Model';
  FMnuMetaApply.IsChecked := FApplyMetaOnOpen;
  FMnuMetaApply.OnClick   := MetaMenuApplyClick;
end;

procedure TfrmMain.MetaMenuApplyClick(Sender: TObject);
begin
  FApplyMetaOnOpen := not FApplyMetaOnOpen;
  FMnuMetaApply.IsChecked := FApplyMetaOnOpen;
end;

procedure TfrmMain.MetaBarViewClick(Sender: TObject);
begin
  ShowAnalysisFrame(FFrameMetadata);
end;

procedure TfrmMain.MetaMenuOpening(Sender: TObject);
begin
  { A parse, never an apply: opening a menu must not write into the
    user's controls. This refreshes the experiment set and diagnostics
    from the current editor text, which is what the run list is built
    from. }
  ParseMetadata(False);   { rebuilds the run list on its way out }
end;

{ One row per experiment, labelled as the selector labels it. Unusable
  ones are listed and disabled, carrying their reason, for the same
  reason the selector lists them (C5): the user is looking here for the
  thing that is missing. }
{ Items are UPDATED IN PLACE and only added or removed when the row count
  changes. This is what keeps the menu open on macOS. Adding or removing a
  child of any main-menu item makes FMX recreate the whole native menu bar
  (TMenuItem.DoUpdateMenu -> TMainMenu.RecreateOSMenu), and on macOS this
  runs from the Metadata menu's OnClick, which Cocoa fires from
  menuWillOpen -- i.e. with the menu already open. Freeing and recreating
  the rows on every open therefore closed the menu as it opened, and every
  click repeated it: a flicker, never a menu. Text and Enabled are pushed
  to the native item without a recreate, so a re-parse that leaves the
  number of rows alone costs nothing. Windows runs the handler before the
  popup is built, which is why it never showed there.

  An edit that adds or removes an experiment still changes the count, so
  on macOS the first open after one closes once; the next open finds the
  count matching and stays. }
procedure TfrmMain.RebuildRunExperimentMenu;

  procedure SetRow(AItem: TMenuItem; const AText, ALabel: string;
    AEnabled: Boolean; AOnClick: TNotifyEvent);
  begin
    AItem.Text      := AText;
    { By label, never by index: the set is rebuilt wholesale on every
      re-parse, and this menu outlives the objects it was built from. }
    AItem.TagString := ALabel;
    AItem.Enabled   := AEnabled;
    AItem.OnClick   := AOnClick;
  end;

var
  I, Rows: Integer;
  Exp:     TMetaExperiment;
  Item:    TMenuItem;
begin
  if FMnuMetaRun = nil then Exit;

  { An always-empty submenu is a dead end, so with no experiments there
    is one disabled row saying why it is empty. }
  if (FExperiments = nil) or (FExperiments.Count = 0) then
    Rows := 1
  else
    Rows := FExperiments.Count;

  { Structural change only when the shape differs. }
  if FMnuMetaRun.ItemsCount <> Rows then
  begin
    while FMnuMetaRun.ItemsCount > Rows do
      FMnuMetaRun.Items[FMnuMetaRun.ItemsCount - 1].Free;
    while FMnuMetaRun.ItemsCount < Rows do
    begin
      Item := TMenuItem.Create(Self);
      Item.Parent := FMnuMetaRun;
    end;
  end;

  if (FExperiments = nil) or (FExperiments.Count = 0) then
  begin
    SetRow(FMnuMetaRun.Items[0], 'No experiments in this model', '', False, nil);
    Exit;
  end;

  for I := 0 to FExperiments.Count - 1 do
  begin
    Exp := FExperiments[I];
    SetRow(FMnuMetaRun.Items[I], Exp.DisplayText, Exp.LabelText,
      Exp.Usable, MetaRunExperimentClick);
  end;
end;

procedure TfrmMain.MetaRunExperimentClick(Sender: TObject);
var
  ALabel: string;
  Exp:    TMetaExperiment;
begin
  if not (Sender is TMenuItem) then Exit;
  ALabel := TMenuItem(Sender).TagString;

  if FExperiments = nil then Exit;
  Exp := FExperiments.FindByLabel(ALabel);
  if Exp = nil then
  begin
    { The block was edited between the menu being built and this click. }
    ShowMessage('"' + ALabel + '" is no longer defined in this model.');
    Exit;
  end;
  if not Exp.Usable then
  begin
    ShowMessage('This experiment cannot be used: ' + Exp.Reason);
    Exit;
  end;

  { Switch to the panel that owns the task kind first, so the run happens
    where the user can watch it, and so the frame's compute plots onto the
    panel's own styling. }
  case Exp.Kind of
    mekTimeCourse:
      begin
        ShowAnalysisFrame(FFrameTimeCourse);
        FFrameTimeCourse.RunExperiment(ALabel);
      end;
    mekScan:
      begin
        ShowAnalysisFrame(FFrameParameterScan);
        FFrameParameterScan.RunExperiment(ALabel);
      end;
    mekSteadyState:
      begin
        ShowAnalysisFrame(FFrameSteadyState);
        FFrameSteadyState.RunExperiment(ALabel);
      end;
  end;
end;

{ ── @output: writing the data files a block describes ────────────────────── }

procedure TfrmMain.OutputStateChanged;
var
  Provider: IMetaOutputProvider;
  Exp:      TMetaExperiment;
  Outs:     TArray<TOutputCommand>;
begin
  if FMetaBarWrite = nil then Exit;

  Exp := nil;
  if Supports(FActiveFrame, IMetaOutputProvider, Provider) then
    Exp := Provider.GetOutputExperiment;

  if Exp = nil then
  begin
    FMetaBarWrite.Visible := False;
    Exit;
  end;

  { Say what pressing it will do, so the user need not go back to the
    block to find out which file they are about to write. }
  Outs := Exp.Outputs;
  if Length(Outs) = 1 then
    if Outs[0].FileName <> '' then
      FMetaBarWrite.Text := 'Write ' + Outs[0].FileName
    else
      FMetaBarWrite.Text := 'Show data'
  else
    FMetaBarWrite.Text := Format('Write %d files', [Length(Outs)]);

  FMetaBarLabel.Text := 'Experiment ' + Exp.LabelText +
                        ' defines output for this result.';
  FMetaBarWrite.Visible := True;
  FMetaBarApply.Visible := False;
  { Results have just appeared and the block has something to do with
    them — worth re-showing the bar even if it was dismissed earlier,
    since this is a new and actionable state rather than the same notice
    repeated. }
  FMetaBar.Visible := True;
end;

procedure TfrmMain.MetaBarWriteClick(Sender: TObject);
var
  Provider: IMetaOutputProvider;
  Exp:      TMetaExperiment;
  Data:     T2DMatrix;
  Cmd:      TOutputCommand;
  Text, Err, Path: string;
  Written:  Integer;
  ToPanel:  string;
begin
  if not Supports(FActiveFrame, IMetaOutputProvider, Provider) then Exit;

  Exp  := Provider.GetOutputExperiment;
  Data := Provider.GetOutputData;
  if (Exp = nil) or (Data = nil) or (FMeta = nil) then Exit;

  Written := 0;
  ToPanel := '';

  for Cmd in Exp.Outputs do
  begin
    if (not Cmd.Supported) or (not Cmd.Valid) then Continue;

    { ProvenanceLines comes from the library, so this file and the one the
      exported Python script writes are byte-identical — the cheapest
      check that the two paths agree. }
    if not BuildOutputText(Cmd, Data, FMeta.ProvenanceLines(Cmd),
                           Text, Err) then
    begin
      ShowMessage('Cannot write ' + Cmd.DisplayName + ': ' + Err);
      Continue;
    end;

    { No 'file' key means the tool's own output panel (spec 10). }
    if Cmd.FileName = '' then
    begin
      ToPanel := ToPanel + Text;
      Continue;
    end;

    { Resolved against the directory holding the model, never the process
      working directory; the validator has already rejected absolute
      paths and '..' segments. }
    Path := Cmd.ResolvedFilePath(FMeta.ModelPath);

    if TFile.Exists(Path) then
      if MessageDlg('Overwrite ' + Path + '?', TMsgDlgType.mtConfirmation,
                    [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbNo], 0) <> mrYes then
        Continue;

    try
      WriteAsciiFile(Path, Text);
      Inc(Written);
    except
      on E: Exception do
        ShowMessage('Could not write ' + Path + ': ' + E.Message);
    end;
  end;

  if ToPanel <> '' then
    CopyTextToTextWindow(ToPanel);

  if Written > 0 then
    ShowMessage(Format('%d file(s) written to %s',
      [Written, ExtractFilePath(FMeta.ModelPath)]));
end;

procedure TfrmMain.ShowMetaBar(const AText: string; AShowApply: Boolean);
begin
  if FMetaBar = nil then Exit;
  FMetaBarLabel.Text   := AText;
  FMetaBarApply.Visible := AShowApply;
  FMetaBar.Visible     := True;
end;

procedure TfrmMain.HideMetaBar;
begin
  if FMetaBar <> nil then
    FMetaBar.Visible := False;
end;

procedure TfrmMain.MetaBarCloseClick(Sender: TObject);
begin
  HideMetaBar;
end;

procedure TfrmMain.MetaBarApplyClick(Sender: TObject);
begin
  { The user asking for the edited block, explicitly. This is the only way
    metadata reaches the controls outside of opening a model. }
  ApplyMetadataToPanels;
  HideMetaBar;
end;

{ What the panels were populated from, so an edit to the block can be
  detected on the next reload. Built from the parsed objects rather than
  the raw text so that reformatting or a comment change is not mistaken
  for a change of experiment. }
function TfrmMain.MetadataSignature: string;
var
  Cmd: TMetaCommandBase;
  SB:  TStringBuilder;
begin
  if FMeta = nil then Exit('');
  SB := TStringBuilder.Create;
  try
    for Cmd in FMeta.Commands do
      SB.Append(Cmd.Name).Append('|')
        .Append(Cmd.AutoLabel).Append('|')
        .Append(Cmd.SettingsSummary).Append(#10);
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

procedure TfrmMain.ParseMetadata(AApplyToPanels: Boolean);
var
  Symbols: ISymbolProvider;
  Changed: Boolean;
  Count:   Integer;
begin
  if FMeta = nil then Exit;

  { Symbol checking needs a loaded model. Before the first Simulate there
    isn't one, and passing nil is the documented way to ask for a
    syntax-only check rather than a wrong one — every name would otherwise
    be reported as unknown. The parse is repeated with real symbols once
    the model loads, which upgrades the diagnostics in place. }
  if FSession.IsLoaded then
    Symbols := TRoadRunnerSymbolProvider.Create(FSession)
  else
    Symbols := nil;

  { False means ERRORS; warnings still return True. Either way the
    diagnostics are worth showing and the valid commands are worth using,
    so the result is deliberately not tested here. }
  FMeta.ParseSource(GetAntimonyText, FCurrentFilePath, Symbols);

  FreeAndNil(FExperiments);
  FExperiments := TMetaExperimentSet.Create(FMeta);

  if AApplyToPanels then
  begin
    if FApplyMetaOnOpen then
      ApplyMetadataToPanels
    else
      FAppliedMetaSig := MetadataSignature;   { treat as seen, not applied }

    Count := FExperiments.CountUsable;
    if Count = 1 then
      ShowMetaBar('This model defines an experiment in its metadata block. ' +
        'Its settings have been loaded into the panels; nothing has been run.',
        False)
    else if Count > 1 then
      ShowMetaBar(Format(
        'This model defines %d experiments in its metadata block. ' +
        'Their settings have been loaded into the panels; nothing has been run.',
        [Count]), False)
    else if FMeta.HasMetadata then
      ShowMetaBar('This model has a metadata block, but none of its ' +
                  'experiments can be used. See the diagnostics.', False)
    else
      HideMetaBar;
  end
  else
  begin
    { A reload, not an open. Re-parsing refreshes the diagnostics and the
      experiment list, but must not touch the controls: EnsureLoaded
      reloads after any edit, so applying here would overwrite the values
      the user had just typed. If the block itself changed, offer it. }
    Changed := (FAppliedMetaSig <> '') and
               (MetadataSignature <> FAppliedMetaSig);
    if Changed then
      ShowMetaBar('The experiment definitions in this model have changed.',
                  True);
  end;

  { The frames read their experiments back through the context, so they
    have to be told the set was replaced. Applying to the controls is a
    separate decision, made above. }
  if FFrameTimeCourse <> nil then
    FFrameTimeCourse.MetadataChanged(False);
  if FFrameParameterScan <> nil then
    FFrameParameterScan.MetadataChanged(False);
  if FFrameSteadyState <> nil then
    FFrameSteadyState.MetadataChanged(False);
  if FFrameMetadata <> nil then
    FFrameMetadata.Refresh;
  UpdateExportMenuState;
  RebuildRunExperimentMenu;
end;

procedure TfrmMain.ApplyMetadataToPanels;
begin
  if FExperiments = nil then Exit;

  { Each panel takes the first usable experiment of its own kind. No panel
    switching and no computation: the block fills controls, and the user
    presses the panel's own compute button when they want a result. }
  if FFrameTimeCourse <> nil then
    FFrameTimeCourse.MetadataChanged(True);
  if FFrameParameterScan <> nil then
    FFrameParameterScan.MetadataChanged(True);
  if FFrameSteadyState <> nil then
    FFrameSteadyState.MetadataChanged(True);

  FAppliedMetaSig := MetadataSignature;
end;

function TfrmMain.GetMetadata: TSimulationMetadata;
begin
  Result := FMeta;
end;

function TfrmMain.GetMetaExperiments: TMetaExperimentSet;
begin
  Result := FExperiments;
end;

{ ── memo / session bridge ────────────────────────────────────────────────── }

function TfrmMain.GetAntimonyText: string;
begin
  //Result := moAntimony.Text;
  Result := moAntimony.GetText;
end;


procedure TfrmMain.mnuAboutClick(Sender: TObject);
var
  AntimonyVersion: string;
begin
  frmAbout := TfrmAbout.Create(nil);
  frmAbout.lblRoadRunner.Text := 'Using libroadRunner version: ' + TRoadRunner.getVersionStr();
  frmAbout.lbllibSBML.Text := string(TRoadrunner.getlibSBMLVersion());
  { libantimony has no instance: it is a C library with one global state,
    loaded once in FormCreate, and the bindings expose it as plain unit
    functions. Qualified because TRoadRunner has a getVersionStr too.
    Returns '' from a build that does not export it (pre-3.2). }
  AntimonyVersion := uAntimonyAPI.getVersionStr;
  if AntimonyVersion = '' then
    AntimonyVersion := 'unknown';
  frmAbout.lblibAntimony.Text := 'Using libantimony version: ' + AntimonyVersion;
  frmAbout.lbSkia.Text := 'Using skia: ' + SkVersion + ', Milestone: ' + SkVersion;
  frmAbout.lblWho.Text := 'Developed at the Sauro Lab, University of Washington, Seattle';
  frmAbout.lbVersion.Text := 'Iridium version: ' + VERSION;
  frmAbout.ShowModal;
  frmAbout.Free;
end;


procedure TfrmMain.mnuExportSBMLClick(Sender: TObject);
var
  Sbml, Err: string;
begin
  { Convert before asking where to put it: a model that will not convert
    should say so rather than send the user through a save dialog first. }
  if not BuildSbml(Sbml, Err) then
  begin
    ShowMessage('Could not convert the model to SBML: ' + Err);
    Exit;
  end;

  if SaveSBMLDialog.Execute then
    WriteAsciiFile(SaveSBMLDialog.FileName, AsciiXml(Sbml));
end;

procedure TfrmMain.mnuGeneralHelpClick(Sender: TObject);
var
  myurl: string;
begin
  myurl := 'https://github.com/sys-bio/IridiumSimulator';
{$IFDEF MSWINDOWS}
  ShellExecute(0, 'OPEN', PChar(myurl), '', '', SW_SHOWNORMAL);
{$ENDIF MSWINDOWS}
{$IFDEF POSIX}
  _system(PAnsiChar('open ' + AnsiString(myurl)));
{$ENDIF POSIX}
end;

procedure TfrmMain.mnuGoToWedIridiumClick(Sender: TObject);
var
  myurl: string;
begin
  myurl := 'https://sys-bio.github.io/WebIridium/';
{$IFDEF MSWINDOWS}
  ShellExecute(0, 'OPEN', PChar(myurl), '', '', SW_SHOWNORMAL);
{$ENDIF MSWINDOWS}
{$IFDEF POSIX}
  _system(PAnsiChar('open ' + AnsiString(myurl)));
{$ENDIF POSIX}
end;

procedure TfrmMain.mnuHelpAntimonyClick(Sender: TObject);
var
  myurl: string;
begin
  myurl := 'https://tellurium.readthedocs.io/en/latest/antimony.html';
{$IFDEF MSWINDOWS}
  ShellExecute(0, 'OPEN', PChar(myurl), '', '', SW_SHOWNORMAL);
{$ENDIF MSWINDOWS}
{$IFDEF POSIX}
  _system(PAnsiChar('open ' + AnsiString(myurl)));
{$ENDIF POSIX}
end;

procedure TfrmMain.mnuImportSBMLClick(Sender: TObject);
var SBMLString: String;
    AntInfo: uAntimonyTypes.TModelErrorState;
begin
  if not ConfirmDiscardChanges('importing an SBML model') then Exit;

  if OpenSBMLDialog.Execute then
    begin
      SBMLString := TFile.ReadAllText(OpenSBMLDialog.FileName);
      if SBMLString = '' then exit;

      { Converted before anything is torn down. The old code assigned the
        result straight into the editor, so a document Antimony could not
        express replaced the user's model with an empty buffer and said
        nothing. }
      AntInfo := uAntimonyAPI.sbmlToAntimony(SBMLString);
      if (not AntInfo.ok) or (Trim(AntInfo.sbmlStr) = '') then
        begin
        ShowMessage('Could not convert this SBML to Antimony. The model may ' +
                    'use SBML features Antimony cannot express.' +
                    sLineBreak + sLineBreak + AntInfo.errMsg);
        Exit;
        end;

      FSession.Unload;
      ClearPlotAndLoadedData;
      moAntimony.SetText (AntInfo.sbmlStr);   { holds the Antimony }
      FCurrentFilePath := '';
      FSession.ClearDirty;
      FIsModifiedSinceLastSave := False;
      { SBML carries no metadata block, so this normally just clears the
        previous model's experiments — which is the point. }
      ParseMetadata(True);
    end;
end;

function TfrmMain.LoadModelFromFile(const APath: string): Boolean;
var
  Text: string;
begin
  Result := False;

  { Read before anything is torn down. A file that cannot be read must
    leave the model on screen exactly as it was — unloading first and
    failing afterwards would cost the user the document they still had. }
  try
    Text := TFile.ReadAllText(APath);
  except
    on E: Exception do
    begin
      ShowMessage('Could not read' + sLineBreak + APath + sLineBreak +
                  sLineBreak + E.Message);
      Exit;
    end;
  end;

  FSession.Unload;
  ClearPlotAndLoadedData;
  moAntimony.SetText(Text);

  FCurrentFileName := ExtractFileName(APath);
  FCurrentFilePath := APath;
  Caption := 'Iridium II: ' + FCurrentFileName;
  FSession.ClearDirty;
  { Freshly installed document: unmodified by definition. SetText raises
    no OnChange, so nothing would otherwise clear a flag left True by
    edits to the model this one replaced — and Save would then write
    without asking, or the close prompt would nag about changes that no
    longer exist. }
  FIsModifiedSinceLastSave := False;
  ParseMetadata(True);

  NoteRecentFile(APath);
  Result := True;
end;

procedure TfrmMain.mnuLoadFileClick(Sender: TObject);
begin
  if not ConfirmDiscardChanges('opening another model') then Exit;
  if OpenDialogAnt.Execute then
    LoadModelFromFile(OpenDialogAnt.FileName);
end;

procedure TfrmMain.mnuNewClick(Sender: TObject);
var
  WasModified: Boolean;
begin
  { Read before the guard: a successful save inside it clears the flag, and
    the second question below must not then fire as well. }
  WasModified := FIsModifiedSinceLastSave;

  if not ConfirmDiscardChanges('starting a new model') then Exit;

  { New discards the plot and every loaded data overlay along with the text,
    and none of that can be recovered — so it confirms even when nothing has
    been edited, which is the one case the guard above says nothing about.
    An empty editor has nothing to lose, so don't nag in that case. }
  if (not WasModified) and (Trim(moAntimony.GetText) <> '') then
    if MessageDlg('Clear the current model and start a new model?',
                  TMsgDlgType.mtConfirmation,
                  [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbNo], 0) <> mrYes then
      Exit;

  //moAntimony.Text := '';
  moAntimony.SetText('');
  FSession.Unload;
  ClearPlotAndLoadedData;
  FFrameTimeCourse.SetSimulationParameters(20, 200);

  { Back to the untitled state — the old file name no longer describes what is
    in the editor. Set after Unload: the session's state-changed listener
    rewrites Caption, so this has to be the last word. }
  FCurrentFileName := 'untitled.ant';
  FCurrentFilePath := '';
  Caption := 'Iridium II: ' + FCurrentFileName;
  FIsModifiedSinceLastSave := False;
  { An empty editor has no experiments; this clears the previous model's. }
  ParseMetadata(True);
end;

procedure TfrmMain.mnuQuitClick(Sender: TObject);
begin
  Close;
end;

{ -- Edit menu ------------------------------------------------------------- }

function TfrmMain.EditMenuTarget: TFmxObject;
var
  F: IControl;
begin
  Result := nil;
  F := Focused;
  if F <> nil then
  begin
    Result := F.GetObject;
    if (Result is TSkiaCodeEditor) or (Result is TCustomEdit) or
       (Result is TCustomMemo) then
      Exit;
    Result := nil;
  end;
  if moAntimony.ParentedVisible then
    Result := moAntimony;
end;

procedure TfrmMain.AdaptEditMenuShortcuts;
{$IFDEF MACOS}
  procedure CtrlToCmd(AItem: TMenuItem);
  begin
    if AItem.ShortCut and scCtrl <> 0 then
      AItem.ShortCut := (AItem.ShortCut and not scCtrl) or scCommand;
  end;
var
  I: Integer;
{$ENDIF}
begin
{$IFDEF MACOS}
  for I := 0 to mnuEdit.ItemsCount - 1 do
    CtrlToCmd(mnuEdit.Items[I]);
  { Ctrl+Y is a Windows idiom; the Mac one is Shift+Cmd+Z. }
  mnuEditRedo.ShortCut := scCommand or scShift or Ord('Z');
{$ENDIF}
end;

procedure TfrmMain.mnuEditUndoClick(Sender: TObject);
var
  T: TFmxObject;
begin
  T := EditMenuTarget;
  if T is TSkiaCodeEditor then TSkiaCodeEditor(T).Undo
  else if T is TCustomEdit then TCustomEdit(T).Undo
  else if T is TCustomMemo then TCustomMemo(T).UnDo;
end;

procedure TfrmMain.mnuEditRedoClick(Sender: TObject);
var
  T: TFmxObject;
begin
  { FMX's own edits have no redo. }
  T := EditMenuTarget;
  if T is TSkiaCodeEditor then TSkiaCodeEditor(T).Redo;
end;

procedure TfrmMain.mnuEditCutClick(Sender: TObject);
var
  T: TFmxObject;
begin
  T := EditMenuTarget;
  if T is TSkiaCodeEditor then TSkiaCodeEditor(T).CutSelection
  else if T is TCustomEdit then TCustomEdit(T).CutToClipboard
  else if T is TCustomMemo then TCustomMemo(T).CutToClipboard;
end;

procedure TfrmMain.mnuEditCopyClick(Sender: TObject);
var
  T: TFmxObject;
begin
  T := EditMenuTarget;
  if T is TSkiaCodeEditor then TSkiaCodeEditor(T).CopySelection
  else if T is TCustomEdit then TCustomEdit(T).CopyToClipboard
  else if T is TCustomMemo then TCustomMemo(T).CopyToClipboard;
end;

procedure TfrmMain.mnuEditPasteClick(Sender: TObject);
var
  T: TFmxObject;
begin
  T := EditMenuTarget;
  if T is TSkiaCodeEditor then TSkiaCodeEditor(T).PasteClipboard
  else if T is TCustomEdit then TCustomEdit(T).PasteFromClipboard
  else if T is TCustomMemo then TCustomMemo(T).PasteFromClipboard;
end;

procedure TfrmMain.mnuEditSelectAllClick(Sender: TObject);
var
  T: TFmxObject;
begin
  T := EditMenuTarget;
  if T is TSkiaCodeEditor then TSkiaCodeEditor(T).SelectAll
  else if T is TCustomEdit then TCustomEdit(T).SelectAll
  else if T is TCustomMemo then TCustomMemo(T).SelectAll;
end;

{ -- preferences --------------------------------------------------------- }

procedure TfrmMain.ApplyPreferences;
var
  L, T, W, H: Integer;
begin
  if FPrefs = nil then Exit;

  if FPrefs.HasWindowBounds then
  begin
    L := FPrefs.WindowLeft;
    T := FPrefs.WindowTop;
    W := FPrefs.WindowWidth;
    H := FPrefs.WindowHeight;

    { Sanity-checked, not trusted. The screen this was saved on may be
      gone — an unplugged second monitor leaves bounds that put the window
      somewhere the user cannot reach, and a window they cannot reach is
      worse than one in the wrong place. Anything implausible falls back to
      the designed size, centred. }
    if (W < 640) or (H < 480) or
       (L < Screen.DesktopLeft - W + 100) or
       (L > Screen.DesktopLeft + Screen.DesktopWidth - 100) or
       (T < Screen.DesktopTop) or
       (T > Screen.DesktopTop + Screen.DesktopHeight - 100) then
    begin
      Position := TFormPosition.ScreenCenter;
    end
    else
    begin
      Position := TFormPosition.Designed;
      SetBounds(L, T, W, H);
    end;
  end;

  { Splitter positions. Applied as the size of the panel each splitter
    resizes: Splitter1 sizes SliderContainer from the bottom, Splitter2
    sizes Layout3 from the right. Guarded against a stored value that
    would leave nothing of the editor visible. }
  if (FPrefs.SliderPanelHeight > 50) and
     (FPrefs.SliderPanelHeight < ClientHeight - 150) then
    SliderContainer.Height := FPrefs.SliderPanelHeight;

  if (FPrefs.OutputPanelWidth > 100) and
     (FPrefs.OutputPanelWidth < ClientWidth - 200) then
    Layout3.Width := FPrefs.OutputPanelWidth;
end;

procedure TfrmMain.CapturePreferences;
begin
  if FPrefs = nil then Exit;

  { Bounds are only worth remembering from a normal window: a maximised or
    minimised one reports the screen, or nothing, and restoring that as a
    "size" loses whatever the user had actually arranged. }
  if WindowState = TWindowState.wsNormal then
  begin
    FPrefs.WindowLeft   := Round(Left);
    FPrefs.WindowTop    := Round(Top);
    FPrefs.WindowWidth  := Round(Width);
    FPrefs.WindowHeight := Round(Height);
    FPrefs.HasWindowBounds := True;
  end;

  FPrefs.SliderPanelHeight := SliderContainer.Height;
  FPrefs.OutputPanelWidth  := Layout3.Width;
end;

procedure TfrmMain.NoteRecentFile(const APath: string);
begin
  if FPrefs = nil then Exit;
  FPrefs.AddRecentFile(APath);
  RebuildRecentFilesMenu;
  { Written now rather than only at shutdown: a crash or a kill should not
    cost the user the list, and it is one small file. }
  FPrefs.Save;
end;

procedure TfrmMain.RebuildRecentFilesMenu;
var
  I:    Integer;
  Item: TMenuItem;
  Path: string;
begin
  if mnuLoadRecentFile = nil then Exit;

  while mnuLoadRecentFile.ItemsCount > 0 do
    mnuLoadRecentFile.Items[0].Free;

  if (FPrefs = nil) or (FPrefs.RecentCount = 0) then
  begin
    { An always-empty submenu is a dead end. Say why it is empty. }
    Item := TMenuItem.Create(Self);
    Item.Parent  := mnuLoadRecentFile;
    Item.Text    := 'No recent files';
    Item.Enabled := False;
    Exit;
  end;

  for I := 0 to FPrefs.RecentCount - 1 do
  begin
    Path := FPrefs.RecentFiles[I];
    Item := TMenuItem.Create(Self);
    Item.Parent := mnuLoadRecentFile;
    { '&' in a path would otherwise be eaten as an accelerator, and a
      folder called 'R&D' would come out as 'RD'. }
    Item.Text      := StringReplace(Path, '&', '&&', [rfReplaceAll]);
    { The path travels on the item, not in its caption: the caption is for
      reading and may be escaped or shortened, the tag is what we open. }
    Item.TagString := Path;
    Item.OnClick   := RecentFileClick;
  end;
end;

procedure TfrmMain.RecentFileClick(Sender: TObject);
var
  Path: string;
begin
  if not (Sender is TMenuItem) then Exit;
  Path := TMenuItem(Sender).TagString;
  if Path = '' then Exit;

  { Checked before the discard prompt, so a file that has been moved or
    deleted does not first make the user decide about saving. }
  if not TFile.Exists(Path) then
  begin
    ShowMessage('This file is no longer there:' + sLineBreak + Path +
                sLineBreak + sLineBreak +
                'It has been removed from the recent files list.');
    FPrefs.RemoveRecentFile(Path);
    RebuildRecentFilesMenu;
    FPrefs.Save;
    Exit;
  end;

  if not ConfirmDiscardChanges('opening another model') then Exit;
  LoadModelFromFile(Path);
end;

function TfrmMain.ConfirmDiscardChanges(const AAction: string): Boolean;
var
  Answer: Integer;
begin
  Result := True;

  { Nothing to lose: never nag. An untouched document and an empty editor
    are both safe to replace without a word. }
  if not FIsModifiedSinceLastSave then Exit;
  if Trim(moAntimony.GetText) = '' then Exit;

  { Three answers, not two. The old wording ('...are you sure?') made the
    user choose between losing their work and abandoning what they were
    trying to do — when what they almost always want is the third thing,
    to keep both. Cancel stays, because changing your mind about the
    action itself is a different answer from discarding the model. }
  Answer := MessageDlg(
    Format('%s has unsaved changes.' + sLineBreak + sLineBreak +
           'Save it before %s?', [FCurrentFileName, AAction]),
    TMsgDlgType.mtConfirmation,
    [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbNo, TMsgDlgBtn.mbCancel], 0);

  case Answer of
    { DoSaveModel prompts for a path when the model has never been written,
      and answers False if that dialog was cancelled or the write failed.
      Carrying that answer out is what stops a cancelled Save As from
      quietly discarding the model anyway. }
    mrYes: Result := DoSaveModel;
    mrNo:  Result := True;
  else
    Result := False;
  end;
end;

function TfrmMain.SaveModelToPath(const APath: string): Boolean;
begin
  Result := False;
  if APath = '' then Exit;

  { Guarded: a read-only file, a removed USB stick or a path the user has
    no rights to all raise here, and an unhandled exception out of a Save
    looks to the user like the save silently worked. }
  try
    TFile.WriteAllText(APath, moAntimony.GetText);
  except
    on E: Exception do
    begin
      ShowMessage('Could not save the model to' + sLineBreak + APath +
                  sLineBreak + sLineBreak + E.Message);
      Exit;
    end;
  end;

  { The file just written IS the model now. The path matters beyond the
    caption: metadata resolves a 'file' key against the directory holding
    the model (spec 11.4), so an '@output file: "run.csv"' follows the
    model to wherever it was saved. }
  FCurrentFilePath := APath;
  FCurrentFileName := ExtractFileName(APath);
  Caption := 'Iridium II: ' + FCurrentFileName;
  FIsModifiedSinceLastSave := False;

  { A model just written IS a file the user has been working on, and the
    one they are most likely to want back — Save As in particular creates a
    path that has never been through Open. }
  NoteRecentFile(APath);
  Result := True;
end;

function TfrmMain.DoSaveModelAs: Boolean;
begin
  { Default to where the model already lives, under the name it already
    has — Save As is nearly always "the same thing, somewhere else" or
    "a variant beside the original", and both start from here. }
  if FCurrentFilePath <> '' then
  begin
    SaveDialogAnt.InitialDir := ExtractFilePath(FCurrentFilePath);
    SaveDialogAnt.FileName   := ExtractFileName(FCurrentFilePath);
  end
  else if FCurrentFileName <> '' then
    SaveDialogAnt.FileName := FCurrentFileName;

  { '.ant' is what Iridium names models itself — the built-in models, a
    BioModels download — so it is what a name typed without an extension
    should become. The dialog still offers .txt, which older models use. }
  SaveDialogAnt.DefaultExt := 'ant';

  Result := SaveDialogAnt.Execute;
  if Result then
    Result := SaveModelToPath(SaveDialogAnt.FileName);
end;

function TfrmMain.DoSaveModel: Boolean;
begin
  { No path means the model has never been written: an untitled document,
    a built-in example, a BioModels download or an imported SBML. There is
    nothing to overwrite, so Save has to ask — which is Save As. }
  if FCurrentFilePath = '' then
    Result := DoSaveModelAs
  else
    Result := SaveModelToPath(FCurrentFilePath);
end;

procedure TfrmMain.mnuSaveAsClick(Sender: TObject);
begin
  DoSaveModelAs;
end;

procedure TfrmMain.mnuSaveClick(Sender: TObject);
begin
  DoSaveModel;
end;

procedure TfrmMain.moAntimony1ChangeTracking(Sender: TObject);
begin
  FIsModifiedSinceLastSave := True;
  FSession.MarkDirty;
end;

procedure TfrmMain.moAntimony1PresentationNameChoosing(Sender: TObject;
  var PresenterName: string);
begin
  // The choice of the presentation class by the control
  //PresenterName := 'RichEditStyled';
end;

procedure TfrmMain.moAntimony1ViewportPositionChange(Sender: TObject;
  const OldViewportPosition, NewViewportPosition: TPointF;
  const ContentSizeChanged: Boolean);
begin
  //if FDragging and ContentSizeChanged then
  //  moAntimony.ViewportPosition := FSavedViewport
  //else if not FDragging then
  //  FSavedViewport := NewViewportPosition;
end;

procedure TfrmMain.edtXMaxExit(Sender: TObject);
var
  Value: Double;
begin
  if not TryStrToFloat(edtXMax.Text.Trim, Value, TFormatSettings.Invariant) then
     begin
     showmessage ('Number not entered correctly');
     edtXMax.SetFocus;
     end
  else
     begin
     Plot.AxisLimits.MaxX := Value;
     Plot.Redraw;
     end;
end;


procedure TfrmMain.edtXMaxKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
begin
  CheckNumberKeys(edtXmax, Key, KeyChar, Shift);
end;

procedure TfrmMain.edtXMinExit(Sender: TObject);
var
  Value: Double;
begin
  if not TryStrToFloat(edtXMin.Text.Trim, Value, TFormatSettings.Invariant) then
     begin
     showmessage ('Number not entered correctly');
     edtXMin.SetFocus;
     end
  else
     begin
     Plot.AxisLimits.MinX := Value;
     Plot.Redraw;
     end;
end;


procedure TfrmMain.edtXMinKeyDow(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
begin
  CheckNumberKeys(edtXmin, Key, KeyChar, Shift);
end;

procedure TfrmMain.edtYMaxExit(Sender: TObject);
var
  Value: Double;
begin
  if not TryStrToFloat(edtYMax.Text.Trim, Value, TFormatSettings.Invariant) then
     begin
     showmessage ('Number not entered correctly');
     edtYMax.SetFocus;
     end
  else
     begin
     Plot.AxisLimits.MaxY := Value;
     Plot.Redraw;
     end;
end;

procedure TfrmMain.edtYMaxKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
begin
  CheckNumberKeys(edtYMax, Key, KeyChar, Shift);
end;

procedure TfrmMain.edtYMinExit(Sender: TObject);
var
  Value: Double;
begin
  if not TryStrToFloat(edtYMin.Text.Trim, Value, TFormatSettings.Invariant) then
     begin
     showmessage ('Number not entered correctly');
     edtYMin.SetFocus;
     end
  else
     begin
     Plot.AxisLimits.MinY := Value;
     Plot.Redraw;
     end;
end;

procedure TfrmMain.edtYMinKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
begin
  CheckNumberKeys(edtYMin, Key, KeyChar, Shift);
end;

procedure TfrmMain.nubDecimalPlacesChange(Sender: TObject);
var
  Provider: ITextViewProvider;
begin
  { For the plot-based panels this spin is the only notion of precision and
    BuildTextView applies it directly. A panel that formats its own results
    has its own decimals control as well, so tell it — otherwise turning
    this dial would rebuild the text at a precision the panel's numbers do
    not have, and appear to do nothing. }
  if Supports(FActiveFrame, ITextViewProvider, Provider) then
    Provider.SetDisplayDecimals(trunc(nubDecimalPlaces.Value));

  moTextView.Text := BuildTextView;
end;

procedure TfrmMain.SessionModelReloaded(Sender: TObject;
  AParameterSetChanged: Boolean);
begin
  if AParameterSetChanged then
  begin
    { A structurally different model means series names no longer match the
      stored per-analysis styling, so discard it rather than mis-applying it
      to unrelated series. A compatible in-place edit keeps the styling.
      DEFAULT_STYLE_KEY is preserved — the pristine baseline is model-agnostic. }
    ClearPanelStyleSnapshots;
    { Observable colours belong to the old model's names; start the new model's
      palette fresh from the first colour. }
    FSimColorByName.Clear;
    TColorManager.ResetCycle;
    { New parameter set — let the scan panel re-seed its observables from the
      time-course selection when it is next shown. }
    FScanObservablesSeeded := False;
    FSliderFrame.ClearSliders;
    FSliderFrame.LoadParams(FSession.GetTunableNames,    { <-- refresh catalogue }
                            FSession.GetTunableValues);
  end
  else
    FSliderFrame.RefreshValues(FSession.GetTunableNames,
                               FSession.GetTunableValues);

  { Re-parse, but do NOT re-apply. Now that a model is loaded the parse can
    check symbols, which upgrades "unknown name" diagnostics that a
    syntax-only parse could not produce. Applying here would be wrong: this
    fires from EnsureLoaded, which runs after any edit, so it would
    overwrite whatever the user had just typed into the panel. }
  ParseMetadata(False);
end;


procedure TfrmMain.SessionStateChanged(Sender: TObject);
begin
  { Model identity may have changed (dirty or unloaded). Sliders attached to
    the previous parameter set are no longer trustworthy -> clear them.
    Frames will rebuild on demand when the user clicks their slider button. }
  { Sliders are cleared only when the model goes unloaded entirely (e.g.
    after a failed parse). Becoming dirty no longer touches them — that's
    decided at reload time by SessionModelReloaded. }
  if not FSession.IsLoaded then
  begin
    { Model gone -> stored per-analysis plot styling is meaningless.
      DEFAULT_STYLE_KEY is preserved as the model-agnostic baseline. }
    ClearPanelStyleSnapshots;
    FSliderFrame.ClearSliders;
    { Also hide the panel itself so it doesn't linger from the previous model. }
    if FSliderFrame.ParamPanelVisible then
      FSliderFrame.ToggleParamPanel;
  end;

  if FSession.IsLoaded and (not FSession.IsDirty) then
    Caption := 'Simulator — model loaded'
  else if FSession.IsLoaded and FSession.IsDirty then
    Caption := 'Simulator — model loaded (edits pending)'
  else
    Caption := 'Simulator — no model loaded';
end;

{ ── frame switching ──────────────────────────────────────────────────────── }

procedure TfrmMain.ShowAnalysisFrame(ATarget: TFrame);
var
  Switching: Boolean;
begin
  Switching := ATarget <> FActiveFrame;

  { Loaded data belongs to the panel it was loaded on, so the outgoing panel's
    overlays come off the plot and into its own store. Runs before FActiveFrame
    moves, while ActiveAnalysisKey still names the outgoing panel. }
  if Switching and (ActiveAnalysisKey <> '') then
    CapturePanelDataState;

  { Capture the outgoing frame's current plot styling before we switch away.
    Its series are still on the plot, so this snapshots any edits the user made
    since its last re-plot. On return the incoming frame's PlotEndRebuild will
    restore whichever styling it last saved. FSuppressPlotSnapshot then makes
    the incoming frame's first PlotBeginRebuild skip its snapshot, so it does
    not capture these leftover series under its own key. }
  if (ATarget <> FActiveFrame) and (ActiveAnalysisKey <> '') then
    Plot.SaveSettings(ActiveAnalysisKey);
  if ATarget <> FActiveFrame then
    FSuppressPlotSnapshot := True;

  FFrameTimeCourse.Visible    := False;
  FFrameSteadyState.Visible   := False;
  FFrameParameterScan.Visible := False;
  FFrameMetadata.Visible      := False;

  { Sliders persist across frame switches. The shared slider container is a
    single instance, and slider moves already write into the live model
    (OnSliderChanged -> Session.SetParameterValue), so the user's tuned
    values carry over to whichever analysis they switch to. We deliberately
    do NOT ClearSliders here — that is reserved for genuine model changes
    (SessionModelReloaded with a changed parameter set, or the model going
    unloaded in SessionStateChanged). }
  FActiveFrame := ATarget;

  { Re-bind shared slider container to the now-active frame. ClearSliders
    no longer touches the handler, so this is the single point where the
    binding tracks the active frame. Covers all paths into the slider UI,
    including "Add all" / listbox clicks that bypass each frame's own
    slider-button handler. }
  if ATarget = FFrameTimeCourse then
    FFrameTimeCourse.AttachToSliders
  else if ATarget = FFrameParameterScan then
    FFrameParameterScan.AttachToSliders
  else if ATarget = FFrameSteadyState then
    FFrameSteadyState.AttachToSliders;

  FSliderFrame.Visible := (ATarget = FFrameTimeCourse) or
                          (ATarget = FFrameParameterScan) or
                          (ATarget = FFrameSteadyState);

  if Assigned(ATarget) then
  begin
    ATarget.Visible := True;
    ATarget.BringToFront;
  end;

  { Pick up editor edits made while another panel was showing, so the scan
    parameter combo and observable lists describe the current model. Must run
    before UpdateScanParameterLock, which locks whatever the combo now holds. }
  if ATarget = FFrameParameterScan then
    FFrameParameterScan.RefreshFromModelIfStale;

  { The report describes the parse as it stands now — the block may have
    been edited since it was last rendered. }
  if ATarget = FFrameMetadata then
    FFrameMetadata.Refresh;

  { The first time the scan panel is shown for this model, seed its observables
    from the current time-course selection, so a scan starts from the variables
    the user was already plotting. Once only — thereafter their scan selection
    is left alone. Runs after RefreshFromModelIfStale so the lists are current. }
  if (ATarget = FFrameParameterScan) and (not FScanObservablesSeeded) then
  begin
    FFrameParameterScan.SetCheckedObservables(FFrameTimeCourse.GetSelectedYAxisNames);
    FScanObservablesSeeded := True;
  end;

  { Blank the simulation display on a mode switch — its results must be
    regenerated by the incoming panel. }
  ClearComputedSeries;

  { Bring in the incoming panel's own loaded data (and dropdown), replacing the
    outgoing panel's, which CapturePanelDataState stored above. }
  if Switching then
    RestorePanelDataState;

  { Restore this panel's chart/axis/legend styling now, not only on the next
    simulation rerun. Axis styling (log X/Y, manual limits, titles, legend
    position) lives on a single shared plot object, so without this the plot
    keeps whatever the previous panel left — e.g. a log axis set here reverts
    after visiting a panel that ran with linear axes. Data-series styling is
    excluded from these snapshots (see CaptureStylingJson), so restoring never
    reformats the loaded data.

    A panel that has never been visited has no saved styling, and would
    otherwise inherit the shared plot's current state (again, the previous
    panel's log axis). Restore the pristine default instead, so every panel's
    first appearance looks the same regardless of what was used before it. }
  if (ActiveAnalysisKey <> '') and Plot.HasSettings(ActiveAnalysisKey) then
    Plot.RestoreSettings(ActiveAnalysisKey)
  else if Plot.HasSettings(DEFAULT_STYLE_KEY) then
    Plot.RestoreSettings(DEFAULT_STYLE_KEY);

  Plot.Redraw;

  if ATarget = FFrameParameterScan then
    FFrameParameterScan.UpdateScanParameterLock
  else
    FSliderFrame.SetLockedParam('');

  { Whose results are showing has changed, so what can be written has too. }
  OutputStateChanged;
end;


procedure TfrmMain.spFontSizeChange(Sender: TObject);
begin
  moAntimony.FontSize := spFontSize.Value;
end;

procedure TfrmMain.Splitter2MouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Single);
begin
  moAntimony.Align := TAlignLayout.None;
  moAntimony.Visible := False;
  moAntimony.BeginUpdate;
  //HMS FSavedViewport := moAntimony.ViewportPosition;
end;

procedure TfrmMain.Splitter2Moved(Sender: TObject);
begin
  // Defer until after the layout pass finishes
  TThread.ForceQueue(nil,
    procedure
    begin
      //HMS moAntimony.ViewportPosition := FSavedViewport;
      moAntimony.Align := TAlignLayout.Client;
      moAntimony.EndUpdate;
      moAntimony.Visible := True;
    end);
end;

procedure TfrmMain.TabControl1Change(Sender: TObject);
begin
  if TabControl1.ActiveTab = tbTextView then
     btnShowDataClick(Sender);

  { Returning to Help resumes where the reader was. Analysis actions
    switch away to the plot on purpose — help is for writing a model, not
    for watching it run — so coming back must not start again at the top. }
  if TabControl1.ActiveTab = tbHelp then
  begin
    if FHelpDocId = '' then
      ShowHelpDoc(HELP_DOCS[Low(HELP_DOCS)].Id)    { antimony: what a reader opening Help first needs }
    else
      HelpViewer.SetScrollPos(FHelpScrollY);
  end;
end;

procedure TfrmMain.btnSaveClick(Sender: TObject);
begin
  mnuSaveClick(Sender);
end;

// The Save As dialog's PDF twin. It defaults to the document's own name with a
// .pdf extension, so exporting an open file needs no typing.
function TfrmMain.SelectPdfFileForSaving : string;
var
  SaveDialog: TSaveDialog;
begin
  SaveDialog := TSaveDialog.Create(nil);
  try
    SaveDialog.Title := 'Export as PDF';
    SaveDialog.Filter := 'PDF Files (*.pdf)|*.pdf|All Files (*.*)|*.*';
    SaveDialog.FilterIndex := 1;
    SaveDialog.DefaultExt := 'pdf';
    if FCurrentFileName <> '' then
    begin
      SaveDialog.InitialDir := ExtractFilePath(FCurrentFileName);
      SaveDialog.FileName := ChangeFileExt(ExtractFileName(FCurrentFileName), '.pdf');
    end
    else
      SaveDialog.InitialDir := GetCurrentDir;
    SaveDialog.Options := [TOpenOption.ofOverwritePrompt];

    Result := '';
    if SaveDialog.Execute then
      Result := SaveDialog.FileName;
  finally
    SaveDialog.Free;
  end;
end;

procedure TfrmMain.btnSaveReportToPDFClick(Sender: TObject);
var
  FileName: string;
  Pages: Integer;
begin
  FileName := SelectPdfFileForSaving;
  if FileName = '' then
    Exit;
  if ExtractFileExt(FileName) = '' then
    FileName := FileName + '.pdf';
  Pages := ReportViewer.SaveToPdf(FileName);
  //if Pages = 1 then
  //  ShowMessage(Format('Exported 1 page to'#13#10'%s', [FileName]))
  //else
  //  ShowMessage(Format('Exported %d pages to'#13#10'%s', [Pages, FileName]));
end;

procedure TfrmMain.btnScanClick(Sender: TObject);
begin
  ShowAnalysisFrame(FFrameParameterScan);
end;

{ The two toolbar buttons are the deterministic/stochastic switch — the panel
  itself has no control for it. So this one does not merely show the panel, it
  puts it back into deterministic mode; otherwise a user who had gone
  stochastic could reach the time-course panel with no way back. }
procedure TfrmMain.btnTimeCourse1Click(Sender: TObject);
begin
  ShowAnalysisFrame(FFrameTimeCourse);
  FFrameTimeCourse.SetStochastic(False);
end;

procedure TfrmMain.btnAntimonyHelpClick(Sender: TObject);
begin
  ShowHelpDoc('antimony');
end;

procedure TfrmMain.btnClearDataClick(Sender: TObject);
begin
  { The user's explicit control over the loaded data: remove all of it from the
    panel they are looking at. Data loaded on the other panels is theirs to
    clear from there. (A model change clears every panel's, via
    ClearPlotAndLoadedData.) }
  Plot.ClearSeriesKind(skData);
  ClearLoadedDataFiles;
  Plot.Redraw;
end;

procedure TfrmMain.btnCopyReportClick(Sender: TObject);
begin
  { The viewer's own copy, so what reaches the clipboard is the markdown the
    report was written as -- headings, table and all -- rather than the
    rendered glyphs. It pastes into a document or an email still readable, and
    anything that understands markdown can render it again.

    Cleared afterwards: SelectAll leaves the whole report highlighted, and a
    page that stays inverted after a button press looks like something went
    wrong. }
  if FRateLawReport = '' then Exit;
  CopyAsciiToClipboard(FRateLawReport);
end;

procedure TfrmMain.btnCopyToClipBoardClick(Sender: TObject);
begin
  { This button sits inside tbTextView and so is only ever visible with the
    memo. The report panel has its own -- btnCopyReport. }
  CopyAsciiToClipboard(moTextView.Text);
end;


procedure TfrmMain.btnEditGraphClick(Sender: TObject);
begin
  if not Assigned (frmPlotEditor) then
     frmPlotEditor := TFrmPlotEditor.Create (nil);
  try
    frmPlotEditor.CopyPropertiesToEditor(Plot);
    frmPlotEditor.Show;
  finally
    //frmPlotEditor.Free;
  end;
end;



{ ---------------------------------------------------------------------------
  Rate law checking.

  Reads the editor's Antimony directly rather than going through the session:
  a model whose rate law is malformed is exactly the model this is for, and
  such a model frequently will not load into RoadRunner at all. Requiring a
  successful simulation first would make the checker unavailable at the moment
  it is most useful.

  The report itself is built in the library (RateLaw.Report), not here, so the
  console harness and any future batch tool describe a model the same way.
  --------------------------------------------------------------------------- }

function TfrmMain.RateLawUserDir: string;
begin
  { Beside the preferences, which is where a per-user setting belongs. Not
    created here: a directory that appears merely because the program ran is
    clutter. The options dialog creates it when the user asks to see it. }
  Result := TPath.Combine(TPath.GetHomePath, 'Iridium');
  Result := TPath.Combine(Result, 'RateLaws');
end;

function TfrmMain.RateLawProjectDir: string;
begin
  { A law set travelling with the model, so a project can carry its own.
    Empty until the model has been saved somewhere. }
  Result := '';
  if FCurrentFilePath = '' then Exit;
  Result := TPath.Combine(ExtractFilePath(FCurrentFilePath), 'ratelaws');
end;

function TfrmMain.BuildRateLawRegistry: TRateLawRegistry;
var
  Id: string;
begin
  Result := TRateLawRegistry.Create;
  Result.LoadDefaults(TPath.Combine(TPath.GetHomePath, 'Iridium\RateLaws'),
                      RateLawProjectDir);
  { Applied after loading, because a law the user switched off must still be
    listed in the options dialog -- switching one off is not deleting it. }
  for Id in FRateLawOptions.DisabledIds do
    Result.Disable(Id);
end;

procedure TfrmMain.btnModelCheckerClick(Sender: TObject);
var
  Source:   TAntimonyModelSource;
  Src:      IModelSource;
  Registry: TRateLawRegistry;
  Res:      TCheckResult;
  Opts:     TReportOptions;
begin
  Source := TAntimonyModelSource.Create(GetAntimonyText);
  { Held as the interface from here on, so the reference count owns it. }
  Src := Source;

  Registry := BuildRateLawRegistry;
  try
    if not Source.Ok then
    begin
      FRateLawReport := '# Rate law check' + sLineBreak + sLineBreak
        + 'The model could not be read.' + sLineBreak + sLineBreak
        + '```' + sLineBreak + Source.LastError + sLineBreak + '```';
      ShowRateLawReport;
      Exit;
    end;

    { The behavioural half is orders of magnitude more work, so it is opt-in
      and the report says which was run -- otherwise 'no problems found'
      overstates what was actually looked at. }
    Res := CheckModel(Registry, Src, FRateLawOptions.Dynamic);
    try
      Opts := TReportOptions.Default;
      Opts.IncludeNotes  := FRateLawOptions.ShowNotes;
      Opts.DynamicWasRun := FRateLawOptions.Dynamic;
      FRateLawReport := RateLaw.Report.AsMarkdown(Res, Registry,
                                                  Src.ReactionCount, Opts);
      ShowRateLawReport;
    finally
      Res.Free;
    end;
  finally
    Registry.Free;
  end;
end;

procedure TfrmMain.RateLawOptionsClick(Sender: TObject);
var
  Registry: TRateLawRegistry;
begin
  { Loaded fresh, so the dialog shows what is on disk now -- a law the user
    has just edited, or a project directory that arrived with the model they
    opened since. }
  Registry := BuildRateLawRegistry;
  try
    if EditRateLawOptions(Self, Registry, RateLawUserDir, RateLawProjectDir,
                          FRateLawOptions) then
      SaveRateLawOptions;
  finally
    Registry.Free;
  end;
end;

{ Shows the pinned report. The tab is switched FIRST and the memo filled
  afterwards, because switching raises OnChange, which refills the memo from
  BuildTextView -- so filling it first and switching second writes the text
  and then immediately throws it away. }
procedure TfrmMain.ShowRateLawReport;
begin
  ReportViewer.MarkdownText := FRateLawReport;
  { ApplyTheme resets every colour surface, so a document set after the theme
    was switched has to have it re-applied -- the same rule as ShowHelpDoc. }
  if FHelpDark then
    ReportViewer.ApplyTheme(rtDark)
  else
    ReportViewer.ApplyTheme(rtLight);
  TabControl1.ActiveTab := tbMarkdownOutput;
end;

procedure TfrmMain.SaveRateLawOptions;
begin
  if FPrefs = nil then Exit;
  FPrefs.CheckDynamic      := FRateLawOptions.Dynamic;
  FPrefs.CheckShowNotes    := FRateLawOptions.ShowNotes;
  FPrefs.CheckDisabledLaws := FRateLawOptions.DisabledIds;
  FPrefs.Save;
end;

procedure TfrmMain.CreateRateLawMenu;
var
  Top, Item: TMenuItem;
begin
  { In code, for the same reason the Metadata menu is: the .fmx is
    multi-megabyte and does not need editing for two menu items. }
  Top := TMenuItem.Create(Self);
  MainMenu1.InsertObject(3, Top);
  Top.Text := 'Check';

  Item := TMenuItem.Create(Self);
  Item.Parent  := Top;
  Item.Text    := 'Check Rate Laws';
  Item.OnClick := btnModelCheckerClick;

  Item := TMenuItem.Create(Self);
  Item.Parent := Top;
  Item.Text   := '-';

  Item := TMenuItem.Create(Self);
  Item.Parent  := Top;
  Item.Text    := 'Rate Laws and Options...';
  Item.OnClick := RateLawOptionsClick;
end;

{ What the Text tab shows, for the panel showing now.

  A panel whose results are grids rather than curves renders its own text;
  everything else is a set of plot series and exports as CSV. Every path
  that fills the memo must come through here — writing the plot export
  directly is what emptied the memo whenever the steady-state panel was
  active, since it has no simulation series to export. }
function TfrmMain.BuildTextView: string;
var
  Provider: ITextViewProvider;
begin
  if Supports(FActiveFrame, ITextViewProvider, Provider) then
    Result := Provider.GetTextView(trunc(nubDecimalPlaces.Value))
  else
    Result := Plot.ExportCSVSeriesAsString(trunc(nubDecimalPlaces.Value), 14);
end;

procedure TfrmMain.RefreshTextView;
begin
  { Only when it is on screen: rebuilding text nobody is looking at costs
    a full re-render of the active panel's results. }
  if TabControl1.ActiveTab = tbTextView then
    moTextView.Text := BuildTextView;
end;

procedure TfrmMain.btnShowDataClick(Sender: TObject);
begin
  moTextView.Text := BuildTextView;
  TabControl1.ActiveTab := tbTextView;
end;

procedure TfrmMain.btnSimulationHelpClick(Sender: TObject);
begin
  ShowHelpDoc('metadata');
end;

procedure TfrmMain.btnRateLawHelpClick(Sender: TObject);
begin
  ShowHelpDoc('ratelaws');
end;

procedure TfrmMain.btnReportLighDarkClick(Sender: TObject);
begin
  { One button toggling between the two themes. ApplyTheme resets every
    colour surface, so a document loaded later has to have the current
    theme re-applied — see ShowHelpDoc. }
  FHelpDark := not FHelpDark;
  if FHelpDark then
    ReportViewer.ApplyTheme(rtDark)
  else
    ReportViewer.ApplyTheme(rtLight);
end;

{ The plot component writes its CSV in the platform default encoding, and it
  is shared with other applications, so it is not changed here: export to a
  temporary file, read it back in the same encoding, and write it as ASCII. }
procedure ExportPlotCSVAscii(APlot: TSkPlotPaintBox; const APath: string);
var
  Tmp: string;
begin
  Tmp := TPath.GetTempFileName;
  try
    APlot.ExportCSV(Tmp);
    WriteAsciiFile(APath, TFile.ReadAllText(Tmp, TEncoding.Default));
  finally
    if TFile.Exists(Tmp) then
      TFile.Delete(Tmp);
  end;
end;

procedure TfrmMain.btnExportCSVClick(Sender: TObject);
begin
  if SaveCSVDialog.Execute then
    ExportPlotCSVAscii(Plot, SaveCSVDialog.FileName);
end;

procedure TfrmMain.btnGeneratePythonClick(Sender: TObject);
var
  Exporter: IPythonScriptExporter;
  Script:   string;
begin
 if Supports(FActiveFrame, IPythonScriptExporter, Exporter) then
  begin
    Script := Exporter.GetPythonScript(moAntimony.GetText);
    CopyTextToTextWindow (AsciiOnly(Script));
    { copy to clipboard / open save dialog / show in a memo / whatever }
  end
  else
  begin
    ShowMessage('This view doesn''t support Python export.');
  end;
end;


{ ── Generating a metadata block from the panel on screen ─────────────────── }

function TfrmMain.BuildMetaPlotCommand(const ASourceLabel: string;
  const AYNames: TArray<string>): TPlotCommand;
var
  I:      Integer;
  Ser:    TPlotSeries;
  Canon:  string;
  Style:  TSeriesStyle;
  Wanted: TStringList;
begin
  Result := TPlotCommand.Create;
  Result.Name   := 'plot';
  Result.Source := [ASourceLabel];
  Result.Y      := AYNames;
  MarkWritten(Result, 'source');
  MarkWritten(Result, 'y', True);

  { 'x' is deliberately not written. Its default is time, which is right
    for a time course, and a scan derives its own x from the measure —
    the scanned parameter for a scalar measure, time for an overlay — so
    naming one here could only contradict the panel. 'xlabel' below still
    records what the axis actually says. }

  { Both, as PlotGetSimulationSeriesInfo tests: the series list is a
    separate object and is not guaranteed to exist just because the plot
    does. Testing only 'Plot = nil' left Plot.Series.Count below able to
    fault. }
  if (Plot = nil) or (Plot.Series = nil) then Exit;

  if Plot.ChartTitle.Visible then
    Result.Title := Plot.ChartTitle.Text;
  Result.XLabel := Plot.XAxisTitle.Text;
  Result.YLabel := Plot.YAxisTitle.Text;
  Result.LogX   := Plot.AxisStyle.LogX;
  Result.LogY   := Plot.AxisStyle.LogY;
  Result.GridX  := Plot.GridStyle.XMajorVisible;
  Result.GridY  := Plot.GridStyle.YMajorVisible;

  { Font sizes, but only where they say something the designed plot does
    not already. Writing the component's own defaults into every generated
    block would be noise in a file whose whole job is to be read. }
  if Plot.ChartTitle.FontSize <> DEFAULT_TITLE_FONT_SIZE then
    Result.TitleFontSize := Plot.ChartTitle.FontSize;

  { One key covers four properties, so it can only be written back when
    all four agree. Where the user has sized titles and ticks differently
    in the plot editor, the format cannot describe that state — and a
    single number that silently flattened them would make the file
    disagree with the figure it claims to describe. Omitted instead. }
  if (Plot.XAxisTitle.FontSize = Plot.YAxisTitle.FontSize) and
     (Plot.XAxisFontSize       = Plot.YAxisFontSize) and
     (Plot.XAxisTitle.FontSize = Plot.XAxisFontSize) and
     (Plot.XAxisTitle.FontSize <> DEFAULT_AXES_FONT_SIZE) then
    Result.AxesFontSize := Plot.XAxisTitle.FontSize;

  { Placement is only meaningful with a legend to place. }
  if Plot.LegendStyle.Visible then
    case Plot.LegendStyle.Location of
      llTopLeft:     Result.LegendPosition := lpTopLeft;
      llTopRight:    Result.LegendPosition := lpTopRight;
      llBottomLeft:  Result.LegendPosition := lpBottomLeft;
      llBottomRight: Result.LegendPosition := lpBottomRight;
    end;

  { Series colours, so the block describes the figure on screen and not
    merely the run behind it — the point of having a writer at all.

    Only series whose name IS one of the requested observables. A data
    overlay must never be described (it is the user's measurements, not
    an output of the model), and a scan overlay names its traces
    '[S1]  X0=0.5' — one per scan point — which is no observable's name
    and would emit a 'series:' key nothing could ever match. }
  Wanted := TStringList.Create;
  try
    Wanted.CaseSensitive := True;
    Wanted.AddStrings(AYNames);

    for I := 0 to Plot.Series.Count - 1 do
    begin
      Ser := Plot.Series[I];
      if Ser.SeriesKind <> skSimulation then Continue;
      Canon := CanonicalModelName(Ser.Name);
      if Wanted.IndexOf(Canon) < 0 then Continue;

      Style := Result.AddStyle(Canon);
      Style.HasColor := True;
      Style.Color    := Cardinal(Ser.LineColor);
    end;
  finally
    Wanted.Free;
  end;
end;

procedure TfrmMain.btnGenerateMetaScriptClick(Sender: TObject);
var
  Provider:  IMetaScriptProvider;
  Cmds:      TArray<TMetaCommandBase>;
  YNames:    TArray<string>;
  Cmd:       TMetaCommandBase;
  Prefix:    string;
  PanelName: string;
  TaskLabel: string;
  Block:     string;
begin
  { A panel that cannot describe itself says so by not implementing the
    interface — the Metadata panel reports on a block rather than setting
    up a run, so it has nothing of its own to write. }
  if not Supports(FActiveFrame, IMetaScriptProvider, Provider) then
  begin
    ShowMessage('This panel has no run settings for the metadata format ' +
                'to describe. Switch to Time Course, Steady State or ' +
                'Parameter Scan and try again.');
    Exit;
  end;

  if ActiveAnalysisKey = 'TimeCourse' then
  begin
    Prefix := 'sim';      PanelName := 'Time Course';
  end
  else if ActiveAnalysisKey = 'ParameterScan' then
  begin
    Prefix := 'scan';     PanelName := 'Parameter Scan';
  end
  else if ActiveAnalysisKey = 'SteadyState' then
  begin
    Prefix := 'ss';       PanelName := 'Steady State';
  end
  else
    { Only reachable if a panel starts implementing IMetaScriptProvider
      without ActiveAnalysisKey learning its name. Falling through to the
      steady-state labels would have written a block describing the wrong
      panel, which is worse than declining. }
    Exit;

  { Reserved together with the '_run' the scan panel derives from it, so a
    second Generate cannot land a task on a label the first one used.
    FMeta describes the editor as it was last parsed; the Metadata menu
    re-parses on open, and so does every reload, so it is current here. }
  TaskLabel := UniqueMetaLabel(FMeta, Prefix, ['_run']);

  Cmds := Provider.GetMetaCommands(TaskLabel, YNames);
  if Length(Cmds) = 0 then
  begin
    ShowMessage('There is nothing to describe yet — no observable is ' +
                'selected on this panel.');
    Exit;
  end;

  try
    { The task the figure belongs to is the LAST command the panel
      returned: a scan hands back the '@simulate' it repeats followed by
      the '@scan' itself, and it is the scan the plot draws. }
    if Length(YNames) > 0 then
      Cmds := Cmds + [BuildMetaPlotCommand(Cmds[High(Cmds)].CmdLabel, YNames)];

    Block := MetaBlockText(Cmds, PanelName, 'Iridium ' + VERSION);
  finally
    for Cmd in Cmds do
      Cmd.Free;
  end;

  if Trim(Block) = '' then Exit;

  { Appended as a new block rather than merged into one already there. A
    file may hold any number of command regions, in any number of
    comments, processed in file order as if concatenated (spec 3.1) — so
    this is always well-formed, and it never rewrites text the user wrote
    by hand. }
  moAntimony.SetText(moAntimony.GetText.TrimRight + sLineBreak + sLineBreak +
                     Block);

  { Marked by hand because the editor deliberately does not raise OnChange
    for SetText — loading a document is not an edit, which is right for
    File ▸ Open and wrong here: this IS an edit, just one Iridium made.
    Without both, the block can be generated and the app closed without
    ever offering to save it. }
  FIsModifiedSinceLastSave := True;
  FSession.MarkDirty;

  { Read it straight back, so the block the user just generated is in the
    experiment selectors before they look for it. Not applied: applying
    would overwrite the very settings it was generated from, and the panel
    is already holding them. }
  ParseMetadata(False);
end;

procedure TfrmMain.btnLighDarkClick(Sender: TObject);
begin
  { One button toggling between the two themes. ApplyTheme resets every
    colour surface, so a document loaded later has to have the current
    theme re-applied — see ShowHelpDoc. }
  FHelpDark := not FHelpDark;
  if FHelpDark then
    HelpViewer.ApplyTheme(rtDark)
  else
    HelpViewer.ApplyTheme(rtLight);
end;

procedure TfrmMain.btnLoadAntimonyClick(Sender: TObject);
begin
  mnuLoadFileClick(Sender);
end;

procedure TfrmMain.btnLoadCSVClick(Sender: TObject);
var i : Integer;
    Series : TStringList;
    Index : Integer;
    LoadedDataFile : TLoadDataFile;
    FileName : String;
    ClearSeries, ClearDataKind : Boolean;
    Panel : TPanelDataFiles;
begin
  if OpenDialog1.Execute then
     begin
     ClearSeries := False;
     if chkOverlayData.IsChecked then
        ClearDataKind := False
     else
        ClearDataKind := True;

     { The data lands on the panel the user is looking at, and belongs to it. }
     Panel := CurrentPanelData;

     FileName := ExtractFileName(OpenDialog1.FileName);
     { A given file is loaded once per panel — the same measurements can
       legitimately be loaded again on another panel. }
     for i := 0 to Panel.Files.Count - 1 do
         if FileName = Panel.Files[i].FileName then
            begin
            showmessage ('This data file has already been loaded');
            exit;
            end;

     FireEvent := False;
     try
       Index := cboLoadedFilename.Items.Add(FileName);
       cboLoadedFilename.ItemIndex := Index;
     finally
       FireEvent := True;
     end;

     // Note TStringList Series don't own the Series, so its ok to free the stringlist.
     Series := Plot.LoadData(OpenDialog1.FileName, False, True, ClearSeries, ClearDataKind);
     for i := 0 to Series.Count - 1 do
         begin
         TPlotSeries (Series.Objects[i]).SeriesKind := skData;
         TPlotSeries (Series.Objects[i]).SeriesId := FileName + '_' + inttostr (i);
         TPlotSeries (Series.Objects[i]).LineVisible := False;
         TPlotSeries (Series.Objects[i]).MarkerStrokeWidth := 1.5;
         { Markers are always solid, fill matching border. LoadData only paints
           both when the column name matches a simulation series; otherwise the
           fill keeps the component default (white), which reads as a hollow
           marker. The stroke already carries the next palette color in either
           case, so copying it across covers both. }
         TPlotSeries (Series.Objects[i]).MarkerFillColor := TPlotSeries (Series.Objects[i]).MarkerStrokeColor;
         TPlotSeries (Series.Objects[i]).MarkerSize := 4;
         end;

     lblParameterName.Text := TPlotSeries (Series.Objects[0]).XLabel;

     LoadedDataFile := TLoadDataFile.Create;
     LoadedDataFile.FileName := FileName;
     LoadedDataFile.ParameterName := lblParameterName.Text;
     for i := 0 to Series.Count - 1 do
         LoadedDataFile.Series.Add(TPlotSeries (Series.Objects[i]).Clone);
     Panel.Files.Add(LoadedDataFile);

     Series.Free;

     { Record what is now on screen (this dataset alone, or added to the ones
       already there when overlaying) so leaving and returning to this panel
       comes back to the same picture. }
     CapturePanelDataState;

     Plot.Redraw;
     end;
end;


procedure TfrmMain.cboLoadedFilenameChange(Sender: TObject);
var i : integer;
    Index : Integer;
    Found : Boolean;
    Panel : TPanelDataFiles;
begin
  if not FireEvent then Exit;

  { Clearing the combo (new model / clear data) fires OnChange with no
    selection — nothing to show, and indexing Items would raise. }
  if cboLoadedFilename.ItemIndex < 0 then Exit;

  { Preserve any styling the user edited on the dataset currently shown before
    we replace it, so re-selecting it later re-shows those edits. }
  SyncOverlayStyleToStorage;

  Panel := CurrentPanelData;

  Found := False;
  Index := -1;  // only read when Found, which also assigns it; this silences W1036
  for i := 0 to Panel.Files.Count - 1 do
      if cboLoadedFilename.items[cboLoadedFilename.ItemIndex] = Panel.Files[i].FileName then
         begin
         lblParameterName.Text := Panel.Files[i].ParameterName;
         Found := True;
         Index:= i;
         break;
         end;
  if Found then
     begin
     { Show only the selected dataset: current data goes, selected comes in. }
     Plot.ClearSeriesKind(skData);
     for i := 0 to Panel.Files[Index].Series.Count - 1 do
         Plot.AddSeries(Panel.Files[Index].Series[i].Clone);

     { This panel now shows that one dataset — remember it for the next return. }
     Panel.DisplayedIds.Clear;
     for i := 0 to Panel.Files[Index].Series.Count - 1 do
         Panel.DisplayedIds.Add(Panel.Files[Index].Series[i].SeriesId);
     Panel.SelectedIndex := cboLoadedFilename.ItemIndex;
     end;
  Plot.Redraw;
end;


procedure TfrmMain.btnCopyToStorageClick(Sender: TObject);
var i : integer;
    Index : Integer;
    StoredSeries : TPlotSeries;
    Found : Boolean;
    Files : TList<TLoadDataFile>;
begin
  if cboLoadedFilename.ItemIndex < 0 then Exit;

  Files := CurrentPanelData.Files;

  Found := False;
  Index := -1;
  for i := 0 to Files.Count - 1 do
      if cboLoadedFilename.items[cboLoadedFilename.ItemIndex] = Files[i].FileName then
         begin
         lblParameterName.Text := Files[i].ParameterName;
         Found := True;
         Index:= i;
         break;
         end;
  if not Found then Exit;

  for i := 0 to Plot.Series.Count -1 do
      if Plot.Series[i].SeriesKind = skData then
         begin
         if Plot.Series[i].SeriesId = Files[Index].Series[i].SeriesId then
            begin
            Files[Index].Series[i].MarkerSize := Plot.Series[i].MarkerSize;
            Files[Index].Series[i].MarkerFillColor := Plot.Series[i].MarkerFillColor;
            Files[Index].Series[i].MarkerStrokeColor := Plot.Series[i].MarkerStrokeColor;
            end;
         end;
end;



procedure TfrmMain.btnSteadyStateClick(Sender: TObject);
begin
  ShowAnalysisFrame(FFrameSteadyState);
end;

{ Stochastic simulation is a MODE of the time-course panel, not a panel of
  its own — the metadata format models it as '@simulate solver: gillespie',
  the same task kind, and everything except the run itself is shared. So this
  button is a shortcut to that panel with the mode set, not a fourth
  destination. See specification_stochastic_simulation.md. }
procedure TfrmMain.btnStochasticClick(Sender: TObject);
begin
  ShowAnalysisFrame(FFrameTimeCourse);
  FFrameTimeCourse.SetStochastic(True);
end;

procedure TfrmMain.cboExampleModelsChange(Sender: TObject);
var Model : TBuiltInModel;
begin
  if not FireEvent then exit;

  if not ConfirmDiscardChanges('loading an example model') then
  begin
    { The combo has already moved to what was picked. Put it back, with the
      event suppressed so the restore does not re-enter here — otherwise the
      box would go on naming a model that was never loaded. }
    FireEvent := False;
    try
      cboExampleModels.ItemIndex := FLastExampleIndex;
    finally
      FireEvent := True;
    end;
    Exit;
  end;
  FLastExampleIndex := cboExampleModels.ItemIndex;

  Model := (cboExampleModels.Items.Objects[cboExampleModels.ItemIndex]) as TBuiltInModel;
  FSession.Unload;
  ClearPlotAndLoadedData;
  moAntimony.SetText (Model.ModelStr);
  FCurrentFileName := 'untitled.ant';
  FCurrentFilePath := '';
  Caption := 'Iridium II: ' + FCurrentFileName;
  FSession.ClearDirty;
  FIsModifiedSinceLastSave := False;
  FFrameTimeCourse.SetSimulationParameters(Model.timeEnd, Model.NumberOfPoints);
  { After the built-in model's own defaults, so a metadata block in the
    example wins over them. }
  ParseMetadata(True);
end;


procedure TfrmMain.chkAutoscaleXChange(Sender: TObject);
begin
  if not FireEvent then exit;

  if chkAutoscaleX.IsChecked then
     begin
     Plot.AutoXScaling := True;
     edtXMin.Enabled := False; edtXmax.Enabled := False;
     lblXMin.Enabled := False; lblXMax.Enabled := False;
     end
  else
     begin
     Plot.AutoXScaling := False;
     edtXMin.Enabled := True; edtXmax.Enabled := True;
     lblXMin.Enabled := True; lblXMax.Enabled := True;
     Plot.AxisLimits.MinX := StrToFloat(edtXMin.Text, TFormatSettings.Invariant);
     Plot.AxisLimits.MaxX := StrToFloat(edtXMax.Text, TFormatSettings.Invariant);
     end;

  Plot.Redraw;
end;

procedure TfrmMain.chkAutoScaleYChange(Sender: TObject);
begin
  if not FireEvent then exit;

  if chkAutoscaleY.IsChecked then
     begin
     Plot.AutoYScaling := True;
     edtYMin.Enabled := False; edtYmax.Enabled := False;
     lblYMin.Enabled := False; lblYMax.Enabled := False;
     end
  else
     begin
     Plot.AutoYScaling := False;
     edtYMin.Enabled := True;  edtYmax.Enabled := True;
     lblYMin.Enabled := True; lblYMax.Enabled := True;
     Plot.AxisLimits.MinY := StrToFloat(edtYMin.Text, TFormatSettings.Invariant);
     Plot.AxisLimits.MaxY := StrToFloat(edtYMax.Text, TFormatSettings.Invariant);
     end;

  Plot.Redraw;
end;

procedure TfrmMain.chkShowLegendChange(Sender: TObject);
begin
  if not FireEvent then exit;

  if chkShowLegend.IsChecked then
     begin
     Plot.LegendStyle.Visible := True;
     end
  else
     begin
     Plot.LegendStyle.Visible := False;
     end;
  Plot.Redraw;
end;

procedure TfrmMain.chkShowLineNumbersChange(Sender: TObject);
begin
 moAntimony.GutterVisible := chkShowLineNumbers.IsChecked;
 //TRichEditStyled(moAntimony.Presentation).ShowGutter := chkShowLineNumbers.IsChecked;
end;

{ ── IAnalysisContext ─────────────────────────────────────────────────────── }

function TfrmMain.GetSession: TModelSession;
begin
  Result := FSession;
end;

function TfrmMain.GetSliderContainer: TFrameSliderContainer;
begin
  Result := FSliderFrame;
end;

function TfrmMain.GetSteadyStateHost: TScrollBox;
begin
  Result := sbSteadyState;
end;

procedure TfrmMain.ShowSteadyStateTab;
begin
  TabControl1.ActiveTab := tbSteadyState;
end;

function TfrmMain.ActiveAnalysisKey: string;
begin
  if FActiveFrame = FFrameTimeCourse then
    Result := 'TimeCourse'
  else if FActiveFrame = FFrameParameterScan then
    Result := 'ParameterScan'
  else if FActiveFrame = FFrameSteadyState then
    Result := 'SteadyState'
  else
    Result := '';
end;

procedure TfrmMain.PlotBeginRebuild;
begin
  { Snapshot the plot's current styling under the active frame's key, unless a
    frame switch just occurred (in which case the plot still shows the previous
    frame's series and capturing them here would corrupt this frame's key). }
  if not FSuppressPlotSnapshot then
    if ActiveAnalysisKey <> '' then
      Plot.SaveSettings(ActiveAnalysisKey);
  FSuppressPlotSnapshot := False;
  { What the X title would be if nobody had renamed it — the yardstick
    PlotEndRebuild measures the restored title against. }
  FSnapshotAutoXTitle := FAutoXTitle;
end;

procedure TfrmMain.PlotEndRebuild;
begin
  { Re-apply the active frame's saved styling to the just-rebuilt series
    (matched by series name) and redraw. No-op the first time a frame plots,
    before it has anything stored. }
  if (ActiveAnalysisKey <> '') and Plot.HasSettings(ActiveAnalysisKey) then
    Plot.RestoreSettings(ActiveAnalysisKey);

  { The restore just reinstated the snapshot's X title. Where that title was
    the previous X column's name rather than something the user chose, the
    column PlotData has just plotted against is the right label. }
  if (FAutoXTitle <> '')
     and (Plot.XAxisTitle.Text = FSnapshotAutoXTitle)
     and (Plot.XAxisTitle.Text <> FAutoXTitle) then
    Plot.XAxisTitle.Text := FAutoXTitle;

  Plot.Redraw;
end;

procedure TfrmMain.PlotData(const AData: T2DMatrix;
  const AXAxisName: string;
  const AYAxisNames: TArray<string>);
var
  I, NumRows: Integer;
  XColIdx, YColIdx: Integer;
  Series:  TPlotSeries;
  XLabel:  string;

  { Exact match first. SBML ids are case-sensitive, so a model with both
    'a' and 'A' has columns '[a]' and '[A]': matching case-insensitively
    resolved both Y names to whichever came first, and the plot got two
    series carrying the same name. The case-insensitive sweep is kept as a
    fallback only, so a caller whose spelling differs only in case from the
    one column that could match still finds it. }
  function FindCol(const AName: string): Integer;
  var
    K: Integer;
  begin
    Result := -1;
    if AName = '' then Exit;
    for K := 0 to AData.c - 1 do
      if AData.columnHeader[K] = AName then
        Exit(K);
    for K := 0 to AData.c - 1 do
      if SameText(AData.columnHeader[K], AName) then
        Exit(K);
  end;

  procedure AddSeriesForColumn(AColIdx: Integer);
  var
    J    : Integer;
    Name : string;
    C    : TAlphaColor;
  begin
    Name := AData.columnHeader[AColIdx];

    { Colour is keyed to the observable name, not its slot in the selection.
      First time we see a name it takes the next palette colour and keeps it;
      thereafter it is reused, so toggling other observables never recolours
      this one. }
    C := PlotColorForName(Name);

    Series := TPlotSeries.Create(Name, claBlue);
    Series.YLabel        := Name;
    Series.LineColor     := C;
    Series.LineWidth     := 2.5;
    Series.MarkerVisible := False;
    for J := 0 to NumRows - 1 do
      Series.AddXY(AData[J, XColIdx], AData[J, AColIdx]);
    Plot.AddSeries(Series);
  end;

begin
  { Remove any previous simulation series. }
  ClearComputedSeries;

  NumRows := AData.r;

  { Resolve the X column. Empty / unrecognised name falls back to column 0. }
  XColIdx := FindCol(AXAxisName);
  if XColIdx < 0 then XColIdx := 0;
  XLabel := AData.columnHeader[XColIdx];

  { Plot only the requested Y columns. An empty array yields an empty
    plot - this is intentional, and is what the live-update path needs
    when the user has unchecked every species. }
  for I := 0 to High(AYAxisNames) do
  begin
    YColIdx := FindCol(AYAxisNames[I]);
    if YColIdx < 0 then Continue;
    AddSeriesForColumn(YColIdx);
  end;

  Plot.XAxisTitle.Text := XLabel;
  FAutoXTitle := XLabel;
  Plot.Redraw;
  TabControl1.ActiveTab := tbPlot;
end;

procedure TfrmMain.PlotSetXAxisTitle(const ATitle: string);
begin
  Plot.XAxisTitle.Text := ATitle;
end;

function TfrmMain.PlotColorForName(const AName: string): TAlphaColor;
begin
  if not FSimColorByName.TryGetValue(AName, Result) then
  begin
    Result := TColorManager.NextColor;
    FSimColorByName.Add(AName, Result);
  end;
end;

procedure TfrmMain.PlotStyleEnsembleGroups(AAlpha: Byte; AWidth: Single);
var
  I:      Integer;
  S:      TPlotSeries;
  Listed: TStringList;
begin
  Listed := TStringList.Create;
  try
    { Case-sensitive: '[a]' and '[A]' are two different species, so folding
      case would give one of them no legend entry at all. }
    Listed.CaseSensitive := True;
    Listed.Sorted        := True;
    Listed.Duplicates    := dupIgnore;

    for I := 0 to Plot.Series.Count - 1 do
    begin
      S := Plot.Series[I];
      if S.SeriesKind <> skEnsemble then Continue;

      { Only the alpha channel — the hue is whatever the restored styling
        says, which is how a colour the user picked in the plot editor
        survives a re-run. }
      S.LineColor := TAlphaColor((S.LineColor and $00FFFFFF) or
                                 (Cardinal(AAlpha) shl 24));
      S.LineWidth := AWidth;

      { One legend row per observable. Every trajectory of a species carries
        the same name — they are repeated samples of one thing, not a hundred
        different things — so listing them all produces a hundred identical
        rows and pushes everything else off the legend. The curves are still
        drawn; they are just not named individually. }
      S.ShowInLegend := Listed.IndexOf(S.Name) < 0;
      if S.ShowInLegend then
        Listed.Add(S.Name);
    end;
  finally
    Listed.Free;
  end;
  Plot.Redraw;
end;

procedure TfrmMain.ClearComputedSeries;
begin
  Plot.ClearSeriesKind(skSimulation);
  Plot.ClearSeriesKind(skEnsemble);
end;

procedure TfrmMain.PlotClearSimulationSeries;
begin
  ClearComputedSeries;
end;

procedure TfrmMain.PlotAddSeries(ASeries: TObject);
begin
  if ASeries is TPlotSeries then
    Plot.AddSeries(TPlotSeries(ASeries));
end;

procedure TfrmMain.PlotRedraw;
begin
  Plot.Redraw;
end;

procedure TfrmMain.PlotRecolorSimulationSeries(const ANextColor: TFunc<TAlphaColor>);
var
  I: Integer;
  NewColor: TAlphaColor;
begin
  if not Assigned(ANextColor) then Exit;
  for I := 0 to Plot.Series.Count - 1 do
    if Plot.Series[I].SeriesKind = skSimulation then
    begin
      NewColor := ANextColor();
      Plot.Series[I].LineColor         := NewColor;
      Plot.Series[I].MarkerStrokeColor := NewColor;
    end;
  Plot.Redraw;
end;

procedure TfrmMain.PlotApplyMetaStyle(ACmd: TPlotCommand);
var
  I:     Integer;
  Style: TSeriesStyle;
  S:     TPlotSeries;
begin
  if (ACmd = nil) or (Plot = nil) then Exit;

  { Chart-level appearance. Only keys the user actually wrote are applied:
    an absent 'title' must leave whatever the plot already shows rather
    than blanking it, so absence and empty-string stay distinguishable. }
  if ACmd.WasWritten('title') then
  begin
    Plot.ChartTitle.Text    := ACmd.Title;
    Plot.ChartTitle.Visible := ACmd.Title <> '';
  end;
  if ACmd.WasWritten('xlabel') then
    Plot.XAxisTitle.Text := ACmd.XLabel;
  if ACmd.WasWritten('ylabel') then
    Plot.YAxisTitle.Text := ACmd.YLabel;

  { grid: true sets both gridx and gridy, which the validator has already
    folded in, so only the two specific fields are read here. }
  if ACmd.WasWritten('grid') or ACmd.WasWritten('gridx') then
    Plot.GridStyle.XMajorVisible := ACmd.GridX;
  if ACmd.WasWritten('grid') or ACmd.WasWritten('gridy') then
    Plot.GridStyle.YMajorVisible := ACmd.GridY;

  if ACmd.WasWritten('logx') then Plot.AxisStyle.LogX := ACmd.LogX;
  if ACmd.WasWritten('logy') then Plot.AxisStyle.LogY := ACmd.LogY;

  { Font sizes, in points, both > 0 where written — the validator has
    already rejected anything else, so a positive value here is the only
    signal needed and an absent key leaves Iridium's own size alone
    (spec 11.6 sets no numeric default deliberately). }
  if ACmd.TitleFontSize > 0 then
    Plot.ChartTitle.FontSize := ACmd.TitleFontSize;

  if ACmd.AxesFontSize > 0 then
  begin
    { All four. 'axesfontsize' sizes the axis labels AND the tick labels —
      a user asking for larger axis text means the numbers as well as the
      words (spec 11.6) — and this plot keeps those as separate
      properties: the titles on TTextProperty, the ticks on the chart. }
    Plot.XAxisTitle.FontSize := ACmd.AxesFontSize;
    Plot.YAxisTitle.FontSize := ACmd.AxesFontSize;
    Plot.XAxisFontSize       := ACmd.AxesFontSize;
    Plot.YAxisFontSize       := ACmd.AxesFontSize;
  end;

  { Legend placement. lpDefault means the key was absent, which leaves
    placement to Iridium — the format has no value naming that behaviour
    and none turning the legend off, because visibility follows from the
    plot rather than from where the legend sits (spec 11.7). The corners
    are spelled top/bottom in the format and TopRight/… here; the mapping
    is the whole of the difference. }
  case ACmd.LegendPosition of
    lpTopLeft:     Plot.LegendStyle.Location := llTopLeft;
    lpTopRight:    Plot.LegendStyle.Location := llTopRight;
    lpBottomLeft:  Plot.LegendStyle.Location := llBottomLeft;
    lpBottomRight: Plot.LegendStyle.Location := llBottomRight;
    lpDefault:     ;
  end;

  { Per-series styling, matched by name against the series actually drawn.
    Only simulation series: a data overlay may share a name with its
    simulated counterpart, and restyling the overlay from a @plot would
    misrepresent the user's own data. }
  if (ACmd.Series.Count > 0) or ACmd.WasWritten('type') then
    for I := 0 to Plot.Series.Count - 1 do
    begin
      S := Plot.Series[I];
      if S.SeriesKind <> skSimulation then Continue;

      { The plot-wide 'type' first, so a per-series 'type' below can
        override it. }
      if ACmd.WasWritten('type') then
        case ACmd.PlotType of
          ptLine:       begin S.LineVisible := True;  S.MarkerVisible := False; end;
          ptScatter:    begin S.LineVisible := False; S.MarkerVisible := True;  end;
          ptLineMarker: begin S.LineVisible := True;  S.MarkerVisible := True;  end;
          ptBar:        ;
        end;

      { Series are named after result column headers, which use the
        model's own ids ('[A]'), while a series: block is keyed on the
        name the user wrote ('A'). Try both. }
      Style := ACmd.StyleOf(S.Name);
      if Style = nil then
        Style := ACmd.StyleOf(CanonicalModelName(S.Name));
      if Style = nil then Continue;

      { Colours arrive as a Cardinal in ARGB order — the library stores
        them that way so it need not pull in FMX for one field, and
        TAlphaColor is the same layout. HasColor rather than a sentinel:
        TAlphaColors.Null is itself a legal colour. }
      if Style.HasColor then
      begin
        S.LineColor         := TAlphaColor(Style.Color);
        S.MarkerStrokeColor := TAlphaColor(Style.Color);
        S.MarkerFillColor   := TAlphaColor(Style.Color);
        { Keep the palette in step, so a later re-plot of this observable
          reuses the colour the model asked for instead of reverting. }
        FSimColorByName.AddOrSetValue(S.Name, TAlphaColor(Style.Color));
      end;

      if Style.HasLineWidth then
        S.LineWidth := Style.LineWidth;

      if Style.HasLineStyle then
        case Style.LineStyle of
          Sim.Meta.Model.lsSolid:  S.LineStyle := ltSolid;
          Sim.Meta.Model.lsDashed: S.LineStyle := ltDashDash;
          Sim.Meta.Model.lsDotted: S.LineStyle := ltDotDot;
          { The plot has no dash-dot pattern. Dashed is the closest thing
            that still reads as "not a solid line". }
          Sim.Meta.Model.lsDashDot: S.LineStyle := ltDashDash;
        end;

      if Style.HasMarkerStyle then
      begin
        S.MarkerVisible := Style.MarkerStyle <> msNone;
        case Style.MarkerStyle of
          msCircle:   S.MarkerShape := symCircle;
          msSquare:   S.MarkerShape := symSquare;
          msTriangle: S.MarkerShape := symTriangle;
          msDiamond:  S.MarkerShape := symDiamond;
          msCross:    S.MarkerShape := symCross;
          msNone:     ;
        end;
      end;

      if Style.HasMarkerSize then
        S.MarkerSize := Style.MarkerSize;

      { An explicit per-series 'type' overrides the plot's. }
      if Style.HasType then
        case Style.PlotType of
          ptLine:       begin S.LineVisible := True;  S.MarkerVisible := False; end;
          ptScatter:    begin S.LineVisible := False; S.MarkerVisible := True;  end;
          ptLineMarker: begin S.LineVisible := True;  S.MarkerVisible := True;  end;
          ptBar:        ;   { no bar renderer here; reported by the caller }
        end;
    end;

  Plot.Redraw;
end;

function TfrmMain.UserStyleKey: string;
begin
  { Suffixed so it can never collide with the panel's own styling key,
    which PlotBeginRebuild / PlotEndRebuild own. }
  Result := ActiveAnalysisKey;
  if Result <> '' then
    Result := Result + '::user';
end;

procedure TfrmMain.PlotCaptureUserStyle;
var
  Key: string;
begin
  Key := UserStyleKey;
  if Key <> '' then
    Plot.SaveSettings(Key);
end;

procedure TfrmMain.PlotRestoreUserStyle;
var
  Key: string;
begin
  Key := UserStyleKey;
  if (Key <> '') and Plot.HasSettings(Key) then
    Plot.RestoreSettings(Key)
  { Nothing captured — the user never had settings of their own on this
    panel, so the honest answer is the pristine default rather than
    whatever the last preset happened to leave behind. }
  else if Plot.HasSettings(DEFAULT_STYLE_KEY) then
    Plot.RestoreSettings(DEFAULT_STYLE_KEY);
  Plot.Redraw;
end;

procedure TfrmMain.CopyTextToTextWindow (AString : String);
begin
  TabControl1.ActiveTab := tbTextView;
  moTextView.text := AString;
end;

procedure TfrmMain.AppendToAntimonySource(const ABlock: string;
  AReplace: Boolean);
const
  BLOCK_TAG = '// [SliderValues]';
var
  Src:    string;
  TagPos: Integer;
begin
  Src := moAntimony.GetText;
  { Replace mode: drop everything from the first tagged block onward, so only
    the new block remains. Append mode (default): leave existing blocks in
    place and add the new one at the end. }
  if AReplace then
  begin
    TagPos := Pos(BLOCK_TAG, Src);
    if TagPos > 0 then
      Src := Copy(Src, 1, TagPos - 1).TrimRight;
  end;
  moAntimony.SetText (Src + sLinebreak + ABlock);
end;


function TfrmMain.PlotGetSimulationSeriesInfo: TArray<TPlotSeriesColorInfo>;
var
  I:   Integer;
  Src: TPlotSeries;
begin
  if (Plot = nil) or (Plot.Series = nil) then Exit(nil);

  SetLength(Result, Plot.Series.Count);
  for I := 0 to Plot.Series.Count - 1 do
  begin
    Src := Plot.Series[I];
    Result[I].Name      := Src.Name;
    Result[I].LineColor := Src.LineColor;
  end;
end;


function TfrmMain.PlotGetPlotInfo: TPlotInfo;
begin
  Result.LegendVisible := Plot.LegendStyle.Visible;
end;

end.
