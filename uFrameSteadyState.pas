unit uFrameSteadyState;

{ Steady-state analysis frame -- CONTROL PANEL ONLY.

  Output (the six grids) is rendered into the host scrollbox on the
  right-hand TabControl1 / tbSteadyState tab, reached via the analysis
  context (IAnalysisContext.SteadyStateHost). The frame holds the
  control surface: Compute button, Scaling combo, and Sliders button.

  Six output sections are stacked vertically in the host scrollbox:
    - Concentrations of floating species
    - Jacobian
    - Eigenvalues of the Jacobian
    - Scaled or unscaled elasticities
    - Flux control coefficients (scaled or unscaled)
    - Concentration control coefficifsectionents (scaled or unscaled)

  The Scaling combo refetches the three scaling-dependent matrices
  without recomputing the steady state. Slider integration uses
  OnSliderReleased (recompute only on thumb release) -- steady-state
  solves are less robust than time-course integrations.

  Note: getUnscaledConcentrationControlCoefficientMatrix must be added
  as a public wrapper in uRoadRunner.pas. }

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  System.Math, System.Rtti,
  FMX.Types, FMX.Graphics, FMX.Controls, FMX.Forms, FMX.Dialogs, FMX.StdCtrls,
  FMX.Controls.Presentation, FMX.Grid, FMX.Grid.Style,
  FMX.ScrollBox, FMX.Layouts, FMX.ListBox, FMX.Edit, FMX.TabControl,
  uAnalysisTypes, uMetaExperiments, uMetaSelector, uMetaScriptGen, Sim.Meta.Model,
  uFrameSliderContainer, uRR2DSimpleMatrix, FMX.EditBox,
  FMX.Text,
  System.Generics.Collections,
  ufBar3DWindow,
  FMX.Platform,
  FMX.SpinBox,
  FMX.Objects,
  uRoadRunner, System.Skia, FMX.Skia;

const
  ZERO_FLUX_THRESHOLD = 1E-8;

type
  TSteadyStateSection = record
    Layout: TLayout;
    HeaderHost: TLayout;
    Header: TLabel;
    Btn3D:      TSpeedButton;
    Grid:   TStringGrid;
  end;

  TFrameSteadyState = class(TFrame, ITextViewProvider, IPythonScriptExporter,
                            IMetaScriptProvider)
    Layout1: TLayout;
    Label1: TLabel;
    LayoutToolbar: TLayout;
    btnCompute: TButton;
    cbScaling: TComboBox;
    btnSave: TButton;
    spnDecimals: TSpinBox;
    Line1: TLine;
    Label2: TLabel;
    btnCopytoClipboard: TButton;
    btnTimeCourseSliders: TSpeedButton;
    Image1: TImage;
    btnConfigSteadyStateSolver: TSpeedButton;
    SkSvgConfig: TSkSvg;
    { The observables selector's containers live in the .fmx so they can be
      moved and resized in the designer. The tabs and their listboxes are
      built in code (CreateObservableSelector) because they depend on the
      loaded model. }
    grpObservables: TGroupBox;
    tcObservables: TTabControl;
    btnObsSelectAll: TButton;
    btnObsUnselectAll: TButton;
    Label3: TLabel;
    procedure btnObsSelectAllClick(Sender: TObject);
    procedure btnObsUnselectAllClick(Sender: TObject);
    procedure btnComputeClick(Sender: TObject);
    procedure cbScalingChange(Sender: TObject);
    procedure btnSlidersClick(Sender: TObject);
    procedure btnSaveClick(Sender: TObject);
    procedure spnDecimalsChange(Sender: TObject);
    procedure btnCopytoClipboardClick(Sender: TObject);
    procedure btnConfigSteadyStateSolverClick(Sender: TObject);
  private
    FContext: IAnalysisContext;
    FHasData: Boolean;

    { Scrolling. The designer puts this panel's controls straight on the
      frame, so they clip rather than scroll on a short form. Construction
      re-parents them all into FContent inside a TVertScrollBox — the
      parameter-scan frame has the equivalent box in its .fmx, and the
      time-course frame builds one the same way. }
    FScroll:  TVertScrollBox;
    FContent: TLayout;

    { ── Observables to report ──────────────────────────────────────────
      Which scalar quantities the Observables grid shows, and what is put
      into RoadRunner's steady-state selection list at Compute. Built in
      code rather than in the .fmx, like the metadata strip above it.

      Categories deliberately limited to the three whose values a steady
      state actually reports: parameters do not change during the solve,
      rates of change are ~0 by definition, and eigenvalues have their own
      grid. The lists mirror the parameter-scan panel's, down to the
      per-tab Select All / Unselect All. }
    FLstSpecies:  TListBox;
    FLstBoundary: TListBox;
    FLstFluxes:   TListBox;

    { The user's own selection, so the '—' row can give it back. Captured
      before the first preset writes over it, and again whenever the user
      leaves '—' — while it is selected the panel IS their settings. }
    FUserObs:     TStringList;
    FHasUserObs:  Boolean;
    FObsFirstFill: Boolean;   { seed all species on the first population }

    FSectionsBuilt: Boolean;
    FSecObservables: TSteadyStateSection;
    FSecJacobian:       TSteadyStateSection;
    FSecEigenvalues:    TSteadyStateSection;
    FSecElasticities:   TSteadyStateSection;
    FSecFluxCC:         TSteadyStateSection;
    FSecConcCC:         TSteadyStateSection;

    FGradientPos: TGradient;
    FGradientNeg: TGradient;

    FDecimalPlaces: Integer;

   { Map from matrix kind to its currently-open 3D window, if any. A
      missing key means no window is open for that matrix. The dictionary
      does NOT own the forms -- forms own themselves (caFree on close)
      and notify us via OnFormClosed so we can drop the stale entry. }
    F3DWindows: TDictionary<TBar3DMatrixKind, TfrmBar3D>;

    { ── metadata presets ───────────────────────────────────────────────
      A @steadystate command carries solver, tolerance, maxiter,
      presimulate, initial and observables. None of those is a control on
      this panel — they are engine settings, held in libRoadRunner and
      edited through the solver-configuration dialog — so unlike the
      time-course and scan panels there is nothing here for a preset to
      fill in.

      The preset is therefore applied to the ENGINE, at the moment Compute
      is pressed, and the panel shows a summary of what that will do. An
      experiment whose effect is invisible until it runs would be worse
      than no experiment at all: the user has to be able to see what they
      have selected. }
    FSelector:          TMetaExperimentSelector;
    FExperimentSummary: TLabel;

    { The engine's solver settings as the user had them, captured before
      the first preset writes over them, so that '—' can put them back.
      Restoring defaults would not do: the user may have configured the
      solver themselves through the dialog. }
    FBaselineSolver: string;
    FBaselineParams: TStringList;   { name=value, value as display text }
    FHasBaseline:    Boolean;
    { The strip holding the three controls above, hidden when the model
      defines no steady-state experiments. }
    FExperimentHostRef: TLayout;

    { Experiment whose unapplied settings have already been reported, so
      the note appears once rather than on every Compute. }
    FReportedFor:    string;

    function  Scaled: Boolean;
    function  SpeciesIds:  TArray<string>;
    function  ReactionIds: TArray<string>;

    procedure SessionStateChanged(Sender: TObject);
    procedure SessionModelReloaded(Sender: TObject;
                                   AParameterSetChanged: Boolean);

    function  EnsureSteadyState: Boolean;
    procedure RecomputeAll;
    procedure RefetchScalingDependent;
    procedure ClearAllGrids;

    function AnyFluxesZero (ZeroFluxThreshold : Double; out FluxId : String) : Boolean;

    function CSVEscape(const S: string): string;
    procedure WriteCSV(AWriter: TTextWriter);
    procedure SaveToCSV(const APath: string);
    function GetCSVText: string;
    procedure WriteSectionToCSV(AWriter: TTextWriter;
                                    const ATitle: string;
                                    const Sec: TSteadyStateSection);

    { One grid as column-aligned text under its heading. '' when the
      section has nothing in it, so an unpopulated grid contributes no
      empty heading. }
    function  SectionAsText(const ATitle: string;
                            const Sec: TSteadyStateSection): string;

    procedure RepopulateAllFromCurrentState;

    procedure BuildOutputSectionsIfNeeded;
    procedure CreateSection(var Sec: TSteadyStateSection;
                            const ATitle: string;
                            AHost: TScrollBox);

    procedure PopulateObservables;
    procedure PopulateJacobian;
    procedure PopulateEigenvalues;
    procedure PopulateElasticities;
    procedure PopulateFluxCC;
    procedure PopulateConcentrationCC;

    procedure ApplyColoring(const Sec: TSteadyStateSection; M: T2DMatrix);
    procedure FitSectionToContent(const Sec: TSteadyStateSection);
    procedure DoColoredCellDraw(Sender: TObject;
                                const Canvas: TCanvas;
                                const Column: TColumn;
                                const Bounds: TRectF;
                                const Row: Integer;
                                const Value: TValue;
                                const State: TGridDrawStates);

    procedure OnSliderReleased(Sender: TObject;
                               const ASliderString: string;
                               const AValue: Single);
    procedure OnSlidersBatchChanged(Sender: TObject;
                                    const ANames:  TArray<string>;
                                    const AValues: TArray<Double>);

    procedure AttachBar3DButton(var Sec: TSteadyStateSection;
                                AKind: TBar3DMatrixKind);
    procedure btn3DClick(Sender: TObject);
    function  GetOrCreate3DWindow(AKind: TBar3DMatrixKind): TfrmBar3D;
    procedure On3DWindowClosed(Sender: TObject);

   { Build the matrix + labels + Z-label for a given kind. Returns False
      if the model isn't ready. Caller owns the returned matrix. }
    function  BuildMatrixFor(AKind: TBar3DMatrixKind;
                             out M: T2DMatrix;
                             out ARowLabels, AColLabels: TArray<string>;
                             out AZLabel: string): Boolean;
    procedure Refresh3DWindow(AKind: TBar3DMatrixKind);
    procedure RefreshAllOpen3DWindows;
    procedure CloseAll3DWindows;

    procedure BuildExperimentSelector;
    procedure ApplyExperiment(AExp: TMetaExperiment; AWasUnset: Boolean);
    procedure RestoreUserSolverSettings(Sender: TObject);
    function  GetMetaExperiments: TMetaExperimentSet;
    procedure UpdateExperimentSummary;
    function  SelectedSteadyState: TSteadyStateCommand;

    procedure CaptureSolverBaseline;
    procedure RestoreSolverBaseline;
    { Set the first solver parameter whose name matches one of
      ACandidates. False if this solver has no such parameter. }
    function  SetSolverParam(const ACandidates: array of string;
                             AValue: Double; AAsInteger: Boolean): Boolean;
    { Resolve a name as the model file spells it to the id RoadRunner
      uses ('A' -> '[A]' for a species). '' if unknown. }
    function  ResolveModelId(const AName: string): string;
    { Write the selected experiment's settings into the engine. Called
      from EnsureSteadyState, immediately before solving. }
    procedure ApplyMetadataToEngine;

    { Observables selector }
    procedure CreateObservableSelector;
    procedure PopulateObservableLists;
    procedure ClearObservableLists;
    function  ActiveObservableList: TListBox;
    procedure SetAllChecked(AList: TListBox; AChecked: Boolean);
    function  SelectedObservables: TArray<string>;
    procedure SetSelectedObservables(const ANames: TArray<string>);
    procedure DoObsCheckChanged(Sender: TObject);
    procedure SnapshotUserObservables;

    procedure InstallScrollBox;
    procedure UpdateContentHeight;
    procedure DoScrollResize(Sender: TObject);

  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure SetContext(const AContext: IAnalysisContext);
    procedure AttachToSliders;

    { The shell re-parsed the model's metadata block. AApply = True only
      when a model was OPENED. See uFrameTimeCourse.MetadataChanged. }
    procedure MetadataChanged(AApply: Boolean);

    { Apply the named experiment to this panel and compute it — what
      Metadata ▸ Run Experiment dispatches here. }
    procedure RunExperiment(const ALabel: string);

    { ITextViewProvider: every grid as text, for the shell's Text tab. }
    function  GetTextView(ADecimals: Integer): string;
    procedure SetDisplayDecimals(ADecimals: Integer);

    { IPythonScriptExporter: a Tellurium script that solves the steady
      state and prints the same quantities this panel shows. }
    function  GetPythonScript(const AntimonyText: string): string;

    { IMetaScriptProvider — this panel as one '@steadystate'. }
    function  GetMetaCommands(const ATaskLabel: string;
                              out APlotY: TArray<string>
                             ): TArray<TMetaCommandBase>;
  end;

implementation

{$R *.fmx}

uses
  ufConfigureSteadyState,
  uMetaSymbolProvider;   { CanonicalModelName: '[A]' <-> 'A' }

const
  SECTION_HEIGHT     = 200;
  SECTION_HEIGHT_MIN = 140;
  SECTION_HEIGHT_MAX = 600;
  SECTION_HEADER_H   = 24;
  SECTION_PADDING    = 8;


procedure TFrameSteadyState.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  { Self-cleaning dict: if a tracked 3D window dies by ANY path
    (user close, Application-owner shutdown, explicit Free), drop
    its entry here before the pointer can go stale. This is the
    safety net OnFormClosed can't provide -- OnFormClosed only
    fires on the Close path, not on direct destruction. }
  if (Operation = opRemove) and
     (F3DWindows <> nil) and
     (AComponent is TfrmBar3D) then
    F3DWindows.Remove(TfrmBar3D(AComponent).Kind);
end;

{ -- grid helpers ---------------------------------------------------------

  We avoid disposing TStringColumn instances individually -- this AVs in
  some FMX/Delphi combinations, possibly because the grid's internal
  column list and the TFmxObject Children list don't stay in sync during
  teardown, leaving dangling pointers visible to a subsequent render.

  Instead, when a grid's column shape needs to change (different model,
  different species count), we replace the entire grid: create a fresh
  one in the section's layout, then defer destruction of the old grid
  via TThread.ForceQueue so the current layout/event cycle finishes
  first. The grid's destructor takes care of its own columns in a single
  internally-coherent operation. }

procedure RecreateSectionGrid(var Sec: TSteadyStateSection);
var
  OldGrid: TStringGrid;
begin
  OldGrid := Sec.Grid;

  Sec.Grid := TStringGrid.Create(Sec.Layout);
  Sec.Grid.Parent := Sec.Layout;
  Sec.Grid.Align  := TAlignLayout.Client;
  Sec.Grid.RowCount := 0;


  if OldGrid <> nil then
  begin
    OldGrid.Parent := nil;
    TThread.ForceQueue(nil,
      procedure
      begin
        OldGrid.DisposeOf;
      end);
  end;
end;


function FormatNumber(V: Double; ADecimals: Integer): string;
const
  UPPER_FIXED = 1.0e15;
var
  AbsV, LowerFixed: Double;
  FmtFixed: string;
begin
  if IsNan(V) then Exit('NaN');
  if IsInfinite(V) then
    if V > 0 then Exit('Inf') else Exit('-Inf');

  if ADecimals = 0 then
    FmtFixed := '0'
  else
    FmtFixed := '0.' + StringOfChar('0', ADecimals);

  AbsV := Abs(V);
  if AbsV = 0 then
    Exit(FormatFloat(FmtFixed, 0));

  LowerFixed := IntPower(10.0, -ADecimals);

  if (AbsV < LowerFixed) or (AbsV >= UPPER_FIXED) then
    { Mantissa with ADecimals digits after the point, 2-digit exponent }
    Result := FloatToStrF(V, ffExponent, ADecimals + 1, 2)
  else
    Result := FormatFloat(FmtFixed, V);
end;


function FormatCell(V: Double; ADecimals: Integer): string;
begin
  Result := FormatNumber(V, ADecimals);
end;


function StringListToArray(L: TStringList): TArray<string>;
var
  I: Integer;
begin
  SetLength(Result, L.Count);
  for I := 0 to L.Count - 1 do
    Result[I] := L[I];
end;

procedure SetupMatrixGrid(var Sec: TSteadyStateSection;
                          const RowIds, ColIds: array of string);
var
  I:        Integer;
  Col:      TStringColumn;
  WantCols: Integer;
  G:        TStringGrid;
begin
  WantCols := Length(ColIds) + 1;

  if (Sec.Grid <> nil) and
     (Sec.Grid.ColumnCount > 0) and
     (Sec.Grid.ColumnCount <> WantCols) then
    RecreateSectionGrid(Sec);

  G := Sec.Grid;
  G.BeginUpdate;
  try
    if G.ColumnCount = 0 then
    begin
      Col := TStringColumn.Create(G);
      Col.Header := '';
      Col.Width  := 90;
      G.AddObject(Col);

      for I := 0 to High(ColIds) do
      begin
        Col := TStringColumn.Create(G);
        Col.Header := ColIds[I];
        Col.Width  := 90;
        G.AddObject(Col);
      end;
    end
    else
    begin
      { Same shape as before -- refresh headers in case the ids reordered. }
      TStringColumn(G.Columns[0]).Header := '';
      for I := 0 to High(ColIds) do
        TStringColumn(G.Columns[I + 1]).Header := ColIds[I];
    end;

    G.RowCount := Length(RowIds);
    for I := 0 to High(RowIds) do
      G.Cells[0, I] := RowIds[I];
  finally
    G.EndUpdate;
  end;
end;

procedure SetupKeyValueGrid(var Sec: TSteadyStateSection;
                            const KeyHeader, ValueHeader: string;
                            ARowCount: Integer);
var
  Col: TStringColumn;
  G:   TStringGrid;
begin
  if (Sec.Grid <> nil) and
     (Sec.Grid.ColumnCount > 0) and
     (Sec.Grid.ColumnCount <> 2) then
    RecreateSectionGrid(Sec);

  G := Sec.Grid;
  G.BeginUpdate;
  try
    if G.ColumnCount = 0 then
    begin
      Col := TStringColumn.Create(G);
      Col.Header := KeyHeader;
      Col.Width  := 120;
      G.AddObject(Col);

      Col := TStringColumn.Create(G);
      Col.Header := ValueHeader;
      Col.Width  := 160;
      G.AddObject(Col);
    end
    else
    begin
      TStringColumn(G.Columns[0]).Header := KeyHeader;
      TStringColumn(G.Columns[1]).Header := ValueHeader;
    end;

    G.RowCount := ARowCount;
  finally
    G.EndUpdate;
  end;
end;

procedure SetupEigenvalueGrid(var Sec: TSteadyStateSection;
                              AHasImag: Boolean;
                              ARowCount: Integer);
var
  Col:      TStringColumn;
  WantCols: Integer;
  G:        TStringGrid;
begin
  if AHasImag then WantCols := 3 else WantCols := 2;

  if (Sec.Grid <> nil) and
     (Sec.Grid.ColumnCount > 0) and
     (Sec.Grid.ColumnCount <> WantCols) then
    RecreateSectionGrid(Sec);

  G := Sec.Grid;
  G.BeginUpdate;
  try
    if G.ColumnCount = 0 then
    begin
      Col := TStringColumn.Create(G);
      Col.Header := 'Index';
      Col.Width  := 60;
      G.AddObject(Col);

      Col := TStringColumn.Create(G);
      Col.Header := 'Real';
      Col.Width  := 140;
      G.AddObject(Col);

      if AHasImag then
      begin
        Col := TStringColumn.Create(G);
        Col.Header := 'Imaginary';
        Col.Width  := 140;
        G.AddObject(Col);
      end;
    end;

    G.RowCount := ARowCount;
  finally
    G.EndUpdate;
  end;
end;

procedure FillMatrixCells(AGrid: TStringGrid; M: T2DMatrix; ADecimals: Integer);
var
  R, C: Integer;
begin
  if M = nil then Exit;
  AGrid.BeginUpdate;
  try
    for R := 0 to M.r - 1 do
      for C := 0 to M.c - 1 do
        AGrid.Cells[C + 1, R] := FormatNumber(M[R, C], ADecimals);
  finally
    AGrid.EndUpdate;
  end;
end;

{ -- lifecycle / context -------------------------------------------------- }

destructor TFrameSteadyState.Destroy;
begin
  { Do NOT call CloseAll3DWindows here. At main-form-close time the
    3D windows are owned by Application and will be freed by it; calling
    Close on them mid-shutdown either AVs (if they're already gone) or
    triggers FMX Close machinery in a half-dead environment.
    FreeNotification keeps F3DWindows from holding stale pointers. }
  F3DWindows.Free;
  FGradientPos.Free;
  FGradientNeg.Free;
  FUserObs.Free;
  FSelector.Free;
  FBaselineParams.Free;
  inherited;
end;

procedure TFrameSteadyState.SetContext(const AContext: IAnalysisContext);
begin
  FContext := AContext;
  if FContext <> nil then
  begin
    FContext.Session.AddStateListener(SessionStateChanged);
    FContext.Session.AddReloadedListener(SessionModelReloaded);
  end;

  if cbScaling.Count = 0 then
  begin
    cbScaling.Items.Add('Scaled');
    cbScaling.Items.Add('Unscaled');
    cbScaling.ItemIndex := 0;
  end;

  if FGradientPos = nil then
  begin
    FGradientPos := TGradient.Create;
    FGradientPos.Style  := TGradientStyle.Linear;
    FGradientPos.Color  := TAlphaColorRec.White;
    FGradientPos.Color1 := TAlphaColorRec.Yellowgreen;
  end;
  if FGradientNeg = nil then
  begin
    FGradientNeg := TGradient.Create;
    FGradientNeg.Style  := TGradientStyle.Linear;
    FGradientNeg.Color  := TAlphaColorRec.White;
    FGradientNeg.Color1 := TAlphaColorRec.Tomato;
  end;

   FDecimalPlaces := 4;
  spnDecimals.Min       := 0;
  spnDecimals.Max       := 12;
  spnDecimals.ValueType := TNumValueType.Integer;
  spnDecimals.Value     := FDecimalPlaces;
end;

function TFrameSteadyState.Scaled: Boolean;
begin
  Result := cbScaling.ItemIndex <= 0;
end;

function TFrameSteadyState.SpeciesIds: TArray<string>;
var
  L: TStringList;
begin
  L := FContext.Session.RoadRunner.getFloatingSpeciesIds;
  try
    Result := StringListToArray(L);
  finally
    L.Free;
  end;
end;

procedure TFrameSteadyState.spnDecimalsChange(Sender: TObject);
begin
 FDecimalPlaces := Round(spnDecimals.Value);
  if FHasData then
  begin
    RepopulateAllFromCurrentState;
    { The Text tab is read out of these grids, so it is stale the moment
      they are re-rendered. No-op unless it is the tab showing. }
    if FContext <> nil then
      FContext.RefreshTextView;
  end;
end;

function TFrameSteadyState.ReactionIds: TArray<string>;
var
  L: TStringList;
begin
  L := FContext.Session.RoadRunner.getReactionIds;
  try
    Result := StringListToArray(L);
  finally
    L.Free;
  end;
end;

{ -- output section construction ----------------------------------------- }

procedure TFrameSteadyState.CreateSection(var Sec: TSteadyStateSection;
                                          const ATitle: string;
                                          AHost: TScrollBox);
begin
  Sec.Layout := TLayout.Create(AHost);
  Sec.Layout.Parent := AHost;
  Sec.Layout.Align := TAlignLayout.Top;
  Sec.Layout.Height := SECTION_HEIGHT;
  Sec.Layout.Margins.Left := 8;
  Sec.Layout.Margins.Right := 8;
  Sec.Layout.Margins.Top := 4;
  Sec.Layout.Margins.Bottom := 10;

   { Header host -- holds the title label (Align:Client) plus any
      per-section toolbar buttons (Align:Right). Splitting this off
      keeps the section construction symmetric whether or not a 3D
      button is later attached. }
  Sec.HeaderHost := TLayout.Create(Sec.Layout);
  Sec.HeaderHost.Parent := Sec.Layout;
  Sec.HeaderHost.Align := TAlignLayout.Top;
  Sec.HeaderHost.Height := SECTION_HEADER_H;

  Sec.Header := TLabel.Create(Sec.Layout);
  Sec.Header.Parent := Sec.Layout;
  Sec.Header.Align := TAlignLayout.Top;
  Sec.Header.Height := 24;
  Sec.Header.Text := ATitle;
  Sec.Header.StyledSettings :=
    Sec.Header.StyledSettings - [TStyledSetting.Size, TStyledSetting.Style];
  Sec.Header.TextSettings.Font.Size := 14;
  Sec.Header.TextSettings.Font.Style := [TFontStyle.fsBold];

  Sec.Grid := TStringGrid.Create(Sec.Layout);
  Sec.Grid.Parent := Sec.Layout;
  Sec.Grid.Align := TAlignLayout.Client;
  Sec.Grid.RowCount := 0;
end;


procedure TFrameSteadyState.BuildOutputSectionsIfNeeded;
  var
    Host: TScrollBox;
  begin
    if FSectionsBuilt then Exit;
    if FContext = nil then Exit;

    Host := FContext.SteadyStateHost;
    if Host = nil then Exit;

    CreateSection(FSecObservables, 'Observables',                       Host);
    CreateSection(FSecJacobian,       'Jacobian',                          Host);
    CreateSection(FSecEigenvalues,    'Eigenvalues',                       Host);
    CreateSection(FSecElasticities,   'Elasticities',                      Host);
    CreateSection(FSecFluxCC,         'Flux Control Coefficients',         Host);
    CreateSection(FSecConcCC,         'Concentration Control Coefficients', Host);

    { 3D view is offered only for the three signed coefficient matrices.
      Concentrations (1D), Jacobian (rarely interpreted entry-wise), and
      Eigenvalues (complex) intentionally get no button. }
    AttachBar3DButton(FSecElasticities, mkElasticities);
    AttachBar3DButton(FSecFluxCC,       mkFluxCC);
    AttachBar3DButton(FSecConcCC,       mkConcCC);

    FSectionsBuilt := True;
  end;

{ -- session callbacks ---------------------------------------------------- }

procedure TFrameSteadyState.SessionStateChanged(Sender: TObject);
begin
  if (FContext = nil) then Exit;
  if FContext.Session.IsDirty or (not FContext.Session.IsLoaded) then
  begin
    FHasData := False;
    ClearAllGrids;
  end;

  { Model gone (File ▸ New, a failed parse, a model swap) — the observables
    name quantities that no longer exist, so they go with it. Only on
    unload: a dirty source is still the same model, and clearing a
    selection the user is part-way through editing would be its own bug. }
  if not FContext.Session.IsLoaded then
  begin
    FSelector.Suppressed := True;
    try
      ClearObservableLists;
    finally
      FSelector.Suppressed := False;
    end;
    { So the next model gets this panel's default of all floating species
      rather than inheriting an empty selection. }
    FObsFirstFill := True;
  end;
end;

procedure TFrameSteadyState.SessionModelReloaded(Sender: TObject;
                                                  AParameterSetChanged: Boolean);
begin
  FHasData := False;
  ClearAllGrids;
  CloseAll3DWindows;     { NEW: species/reaction counts may have changed }

  { First moment the model's names exist, and the moment they may have
    changed. Rebuilt preserving what was checked, by name. }
  PopulateObservableLists;
end;

{ -- metadata presets ------------------------------------------------------ }

const
  { libRoadRunner's solver-parameter type codes. Declared here rather than
    imported because the two configuration dialogs each declare their own
    copy in their implementation sections; a shared declaration belongs in
    uRoadRunner, which is out of scope for this change. }
  PARAM_TYPE_BOOL   = 2;
  PARAM_TYPE_INT32  = 3;
  PARAM_TYPE_INT64  = 5;
  PARAM_TYPE_FLOAT  = 7;
  PARAM_TYPE_DOUBLE = 8;

  { Solver parameter names differ between RoadRunner's steady-state
    solvers, and the format speaks in plain terms. Try each in turn and
    report honestly when a solver has none of them, rather than silently
    doing nothing. }
  TOLERANCE_PARAMS: array[0..2] of string =
    ('relative_tolerance', 'tolerance', 'abs_tolerance');
  MAXITER_PARAMS: array[0..2] of string =
    ('maximum_iterations', 'max_iterations', 'maxiter');
  PRESIM_ALLOW_PARAMS: array[0..0] of string = ('allow_presimulation');
  PRESIM_TIME_PARAMS: array[0..1] of string =
    ('presimulation_time', 'presimulation_maximum_steps');

constructor TFrameSteadyState.Create(AOwner: TComponent);
begin
  inherited;
  FBaselineParams := TStringList.Create;

  FUserObs := TStringList.Create;
  FUserObs.CaseSensitive := True;
  FUserObs.Sorted        := True;
  FUserObs.Duplicates    := dupIgnore;
  FObsFirstFill := True;

  { Before the selector is built, so its strip lands inside the scroll box. }
  InstallScrollBox;
  BuildExperimentSelector;
  CreateObservableSelector;
  UpdateContentHeight;
end;

{ ── observables selector ─────────────────────────────────────────────────── }

{ Only the tabs and their listboxes: the group box, the tab control and the
  two buttons are designed in the .fmx so they can be laid out in the IDE.
  The tabs stay in code because what goes in them comes from the model. }
procedure TFrameSteadyState.CreateObservableSelector;

  procedure MakeTab(const ACaption: string; out AList: TListBox);
  var
    Tab: TTabItem;
  begin
    Tab := TTabItem.Create(Self);
    Tab.Parent := tcObservables;
    Tab.Text   := ACaption;

    AList := TListBox.Create(Self);
    AList.Parent         := Tab;
    AList.Align          := TAlignLayout.Client;
    AList.ShowCheckboxes := True;
    AList.OnChangeCheck  := DoObsCheckChanged;
  end;

begin
  if tcObservables = nil then Exit;

  MakeTab('Species',  FLstSpecies);
  MakeTab('Boundary', FLstBoundary);
  MakeTab('Fluxes',   FLstFluxes);

  if tcObservables.TabCount > 0 then
    tcObservables.ActiveTab := tcObservables.Tabs[0];
end;

function TFrameSteadyState.ActiveObservableList: TListBox;
begin
  Result := nil;
  if tcObservables = nil then Exit;
  if      tcObservables.TabIndex = 0 then Result := FLstSpecies
  else if tcObservables.TabIndex = 1 then Result := FLstBoundary
  else if tcObservables.TabIndex = 2 then Result := FLstFluxes;
end;

procedure TFrameSteadyState.btnObsSelectAllClick(Sender: TObject);
begin
  SetAllChecked(ActiveObservableList, True);
end;

procedure TFrameSteadyState.btnObsUnselectAllClick(Sender: TObject);
begin
  SetAllChecked(ActiveObservableList, False);
end;

procedure TFrameSteadyState.SetAllChecked(AList: TListBox; AChecked: Boolean);
var
  I: Integer;
begin
  if AList = nil then Exit;
  AList.BeginUpdate;
  try
    for I := 0 to AList.Count - 1 do
      AList.ListItems[I].IsChecked := AChecked;
  finally
    AList.EndUpdate;
  end;
  DoObsCheckChanged(AList);
end;

{ Changing what is reported means the panel no longer describes the named
  experiment — the same divergence editing a time box causes elsewhere. }
procedure TFrameSteadyState.DoObsCheckChanged(Sender: TObject);
begin
  if FSelector = nil then Exit;
  if FSelector.Suppressed then Exit;

  FSelector.MarkDiverged;
  UpdateExperimentSummary;

  { Results on screen were computed for a different set. }
  FHasData := False;
end;

{ ── @steadystate generation ──────────────────────────────────────────────── }

function TFrameSteadyState.GetMetaCommands(const ATaskLabel: string;
  out APlotY: TArray<string>): TArray<TMetaCommandBase>;
var
  SS:   TSteadyStateCommand;
  Obs:  TArray<string>;
  N:    string;
begin
  Result := nil;

  { A steady state is a name/value table, not a curve, so there is nothing
    for a '@plot' to draw from it (spec 8) — the format reports it with
    '@output' instead. An empty APlotY is how the panel says so. }
  APlotY := nil;

  Obs := SelectedObservables;
  if Length(Obs) = 0 then Exit;

  SS := TSteadyStateCommand.Create;
  SS.Name     := 'steadystate';
  SS.CmdLabel := ATaskLabel;

  { 'solver', 'tolerance', 'maxiter' and 'presimulate' are engine settings
    with no controls on this panel — they arrive from a block and are
    applied to RoadRunner at Compute. There is therefore nothing on screen
    to read them back from, and inventing values would put settings in the
    file the user never chose. Only the Observables checklist, which IS a
    panel control, is written. }
  for N in Obs do
    SS.Observables := SS.Observables + [CanonicalModelName(N)];
  MarkWritten(SS, 'observables', True);

  Result := [SS];
end;

function TFrameSteadyState.SelectedObservables: TArray<string>;
var
  Res: TStringList;

  procedure Collect(AList: TListBox);
  var
    I: Integer;
  begin
    if AList = nil then Exit;
    for I := 0 to AList.Count - 1 do
      if AList.ListItems[I].IsChecked then
        Res.Add(AList.ListItems[I].Text);
  end;

begin
  Res := TStringList.Create;
  try
    { Model order within a category, categories in tab order — the order
      the grid will show them in. }
    Collect(FLstSpecies);
    Collect(FLstBoundary);
    Collect(FLstFluxes);
    Result := Res.ToStringArray;
  finally
    Res.Free;
  end;
end;

procedure TFrameSteadyState.SetSelectedObservables(const ANames: TArray<string>);
var
  Wanted: TStringList;

  procedure Apply(AList: TListBox);
  var
    I: Integer;
  begin
    if AList = nil then Exit;
    AList.BeginUpdate;
    try
      for I := 0 to AList.Count - 1 do
        AList.ListItems[I].IsChecked :=
          Wanted.IndexOf(AList.ListItems[I].Text) >= 0;
    finally
      AList.EndUpdate;
    end;
  end;

var
  N: string;
  Id: string;
begin
  Wanted := TStringList.Create;
  try
    Wanted.Sorted        := True;
    Wanted.CaseSensitive := True;
    Wanted.Duplicates    := dupIgnore;

    { Both spellings: the file says 'S1', the lists hold whatever
      RoadRunner calls it. }
    for N in ANames do
    begin
      Wanted.Add(N);
      Id := ResolveModelId(N);
      if (Id <> '') and (Id <> N) then
        Wanted.Add(Id);
    end;

    Apply(FLstSpecies);
    Apply(FLstBoundary);
    Apply(FLstFluxes);
  finally
    Wanted.Free;
  end;
end;

procedure TFrameSteadyState.SnapshotUserObservables;
begin
  if FHasUserObs then Exit;
  FUserObs.Clear;
  FUserObs.AddStrings(SelectedObservables);
  FHasUserObs := True;
end;

procedure TFrameSteadyState.ClearObservableLists;
begin
  if FLstSpecies  <> nil then FLstSpecies.Clear;
  if FLstBoundary <> nil then FLstBoundary.Clear;
  if FLstFluxes   <> nil then FLstFluxes.Clear;
end;

{ Refilled on every reload, preserving what was checked by name — the model
  may have gained or lost quantities, but the user's choices about the ones
  that remain are still theirs. }
procedure TFrameSteadyState.PopulateObservableLists;
var
  RR:   TRoadRunner;
  Prev: TStringList;

  procedure Fill(AList: TListBox; AIds: TStringList; ACheckAll: Boolean);
  var
    I:    Integer;
    Item: TListBoxItem;
  begin
    AList.BeginUpdate;
    try
      AList.Clear;
      for I := 0 to AIds.Count - 1 do
      begin
        Item        := TListBoxItem.Create(AList);
        Item.Parent := AList;
        Item.Text   := AIds[I];
        Item.IsChecked := ACheckAll or (Prev.IndexOf(AIds[I]) >= 0);
      end;
    finally
      AList.EndUpdate;
    end;
  end;

  procedure FillFrom(AList: TListBox; AIds: TStringList; ACheckAll: Boolean);
  begin
    try
      Fill(AList, AIds, ACheckAll);
    finally
      AIds.Free;
    end;
  end;

begin
  if (FContext = nil) or (not FContext.Session.IsLoaded) then
  begin
    ClearObservableLists;
    Exit;
  end;

  RR   := FContext.Session.RoadRunner;
  Prev := TStringList.Create;
  try
    Prev.Sorted        := True;
    Prev.CaseSensitive := True;
    Prev.Duplicates    := dupIgnore;
    Prev.AddStrings(SelectedObservables);

    FSelector.Suppressed := True;
    try
      { First model of the session: every floating species, which is what
        this panel showed before it had a selector at all. }
      FillFrom(FLstSpecies,  RR.getFloatingSpeciesIds, FObsFirstFill);
      FillFrom(FLstBoundary, RR.getBoundarySpeciesIds, False);
      FillFrom(FLstFluxes,   RR.getReactionIds,        False);
    finally
      FSelector.Suppressed := False;
    end;

    FObsFirstFill := False;

    { A different model may share none of the previous one's names, which
      would leave nothing ticked and an empty Observables grid that looks
      like a failed solve. Fall back to what this panel has always shown. }
    if Length(SelectedObservables) = 0 then
    begin
      FSelector.Suppressed := True;
      try
        SetAllChecked(FLstSpecies, True);
      finally
        FSelector.Suppressed := False;
      end;
    end;
  finally
    Prev.Free;
  end;
end;

{ Move the designed controls into a vertical scroll box so the panel scrolls
  rather than clips when the form is shorter than the content. }
procedure TFrameSteadyState.InstallScrollBox;
var
  Kids: TArray<TControl>;
  I:    Integer;
begin
  SetLength(Kids, ControlsCount);
  for I := 0 to ControlsCount - 1 do
    Kids[I] := Controls[I];

  FScroll := TVertScrollBox.Create(Self);
  FScroll.Parent := Self;
  FScroll.Align  := TAlignLayout.Client;

  FContent := TLayout.Create(Self);
  FContent.Parent := FScroll;
  FContent.Align  := TAlignLayout.Top;

  { In child order, so the Top-aligned stack keeps its designed sequence. }
  for I := 0 to High(Kids) do
    Kids[I].Parent := FContent;

  FScroll.OnResize := DoScrollResize;
end;

{ The content layout must be as tall as its Top-aligned children to give the
  scroll box something to scroll, but never shorter than the viewport. }
procedure TFrameSteadyState.UpdateContentHeight;
var
  I: Integer;
  C: TControl;
  H: Single;
begin
  if (FScroll = nil) or (FContent = nil) then
    Exit;

  H := FContent.Padding.Top + FContent.Padding.Bottom;
  for I := 0 to FContent.ControlsCount - 1 do
  begin
    C := FContent.Controls[I];
    if C.Visible and (C.Align = TAlignLayout.Top) then
      H := H + C.Height + C.Margins.Top + C.Margins.Bottom;
  end;

  if H < FScroll.Height then
    H := FScroll.Height;

  if FContent.Height <> H then
    FContent.Height := H;
end;

procedure TFrameSteadyState.DoScrollResize(Sender: TObject);
begin
  UpdateContentHeight;
end;

procedure TFrameSteadyState.BuildExperimentSelector;
begin
  FSelector := TMetaExperimentSelector.Create(Self, mekSteadyState,
                                              GetMetaExperiments);
  FSelector.OnApply   := ApplyExperiment;
  FSelector.OnRestore := RestoreUserSolverSettings;

  { This panel has no controls a preset could fill, so a third line in
    the strip carries a summary — the only way to see what Compute is
    about to do. }
  FExperimentSummary := TLabel.Create(Self);
  FExperimentSummary.Parent := FSelector.Host;
  FExperimentSummary.Align  := TAlignLayout.Top;
  FExperimentSummary.Height := 22;
  FExperimentSummary.Margins.Rect := RectF(8, 0, 8, 2);
  FExperimentSummary.WordWrap := False;
  FSelector.Host.Height := FSelector.Host.Height + FExperimentSummary.Height;

  { Above the toolbar, so it reads before the Compute button it
    describes. }
  { LayoutToolbar.Parent, not Self: the controls now live inside the scroll
    box's content layout, and the strip must go in there with them. }
  FSelector.Place(LayoutToolbar.Parent, LayoutToolbar);
end;

function TFrameSteadyState.GetMetaExperiments: TMetaExperimentSet;
begin
  if FContext = nil then
    Result := nil
  else
    Result := FContext.MetaExperiments;
end;

procedure TFrameSteadyState.RunExperiment(const ALabel: string);
begin
  if (FContext = nil) or (FSelector = nil) then Exit;

  { Load before applying, so the selection is made against the incoming
    model and the reload cannot land after it. }
  try
    if not FContext.Session.EnsureLoaded then
    begin
      ShowMessage('Cannot load model: ' + FContext.Session.LastError);
      Exit;
    end;
  except
    on E: Exception do
    begin
      ShowMessage('Model load failed: ' + E.Message);
      Exit;
    end;
  end;

  FSelector.ApplyLabel(FContext.MetaExperiments, ALabel);
  { The block's keys are engine settings; ApplyMetadataToEngine writes
    them from inside the compute, so there is nothing to apply here. }
  RecomputeAll;
end;

procedure TFrameSteadyState.MetadataChanged(AApply: Boolean);
begin
  if (FContext = nil) or (FSelector = nil) then Exit;

  FReportedFor := '';
  FSelector.Rebuild(FContext.MetaExperiments);
  UpdateExperimentSummary;
  { Rebuild shows or hides the strip, changing how tall the panel is. }
  UpdateContentHeight;

  if AApply then
    FSelector.ApplyFirstUsable(FContext.MetaExperiments);
end;

function TFrameSteadyState.SelectedSteadyState: TSteadyStateCommand;
var
  ASet: TMetaExperimentSet;
  Exp:  TMetaExperiment;
begin
  Result := nil;
  if (FContext = nil) or (FSelector.ActiveLabel = '') then Exit;
  ASet := FContext.MetaExperiments;
  if ASet = nil then Exit;
  Exp := ASet.FindByLabel(FSelector.ActiveLabel);
  if (Exp = nil) or (not Exp.Usable) then Exit;
  if Exp.Task is TSteadyStateCommand then
    Result := TSteadyStateCommand(Exp.Task);
end;

procedure TFrameSteadyState.UpdateExperimentSummary;
var
  Cmd: TSteadyStateCommand;
begin
  if FExperimentSummary = nil then Exit;

  Cmd := SelectedSteadyState;
  if Cmd = nil then
  begin
    FExperimentSummary.Text :=
      'Compute uses the solver settings from the configuration dialog.';
    Exit;
  end;

  { Generated from the parsed command rather than hand-written, so it
    cannot drift as the command gains keys. }
  if Cmd.SettingsSummary = '' then
    FExperimentSummary.Text := 'Compute applies: (no settings given)'
  else
    FExperimentSummary.Text := 'Compute applies: ' + Cmd.SettingsSummary;
end;

procedure TFrameSteadyState.ApplyExperiment(AExp: TMetaExperiment;
  AWasUnset: Boolean);
begin
  if (AExp = nil) or (not AExp.Usable) then Exit;
  if not (AExp.Task is TSteadyStateCommand) then Exit;

  { Nothing is written to the engine here. Selecting an experiment must
    not change the model's behaviour on its own — the settings go in when
    Compute is pressed, which is the click that asks for a result. }
  FReportedFor := '';

  { The observables ARE a panel control, so they are filled here like any
    other preset. Capture the user's own set first, and again whenever we
    are leaving '—': while it is selected the panel is their work. }
  SnapshotUserObservables;
  if AWasUnset and FHasUserObs then
  begin
    FUserObs.Clear;
    FUserObs.AddStrings(SelectedObservables);
  end;

  FSelector.Suppressed := True;
  try
    { 'observables:' omitted means every floating species (spec 8.4), which
      is also this panel's own default. }
    if Length(TSteadyStateCommand(AExp.Task).Observables) > 0 then
      SetSelectedObservables(TSteadyStateCommand(AExp.Task).Observables)
    else
    begin
      SetAllChecked(FLstSpecies,  True);
      SetAllChecked(FLstBoundary, False);
      SetAllChecked(FLstFluxes,   False);
    end;
  finally
    FSelector.Suppressed := False;
  end;

  UpdateExperimentSummary;

  { Grids on screen were solved with other settings. }
  FHasData := False;
  ClearAllGrids;
end;

procedure TFrameSteadyState.RestoreUserSolverSettings(Sender: TObject);
begin
  { Put the engine back as the user had it, not to solver defaults — they
    may have configured it themselves through the dialog. }
  RestoreSolverBaseline;

  { And the panel back to the observables they had chosen. }
  if FHasUserObs then
  begin
    FSelector.Suppressed := True;
    try
      SetSelectedObservables(FUserObs.ToStringArray);
    finally
      FSelector.Suppressed := False;
    end;
  end;

  UpdateExperimentSummary;
  FHasData := False;
  ClearAllGrids;
end;

{ -- engine application ---------------------------------------------------- }

procedure TFrameSteadyState.CaptureSolverBaseline;
var
  RR:    TRoadRunner;
  Names: TStringList;
  I:     Integer;
  Fmt:   TFormatSettings;
begin
  if FHasBaseline then Exit;
  if (FContext = nil) or (not FContext.Session.IsLoaded) then Exit;

  RR  := FContext.Session.RoadRunner;
  Fmt := TFormatSettings.Invariant;

  FBaselineParams.Clear;
  try
    FBaselineSolver := RR.getCurrentSteadyStateSolverName;
    Names := RR.getListOfSteadyStateSolverParameterNames;
    try
      for I := 0 to Names.Count - 1 do
        case RR.getSteadyStateSolverParameterType(Names[I]) of
          PARAM_TYPE_INT32, PARAM_TYPE_INT64:
            FBaselineParams.Values[Names[I]] :=
              IntToStr(RR.getSteadyStateSolverParameterInt(Names[I]));
          PARAM_TYPE_FLOAT, PARAM_TYPE_DOUBLE:
            FBaselineParams.Values[Names[I]] :=
              FloatToStr(RR.getSteadyStateSolverParameterDouble(Names[I]), Fmt);
          PARAM_TYPE_BOOL:
            FBaselineParams.Values[Names[I]] :=
              BoolToStr(RR.getSteadyStateSolverParameterBoolean(Names[I]), True);
        end;
    finally
      Names.Free;
    end;
    FHasBaseline := True;
  except
    { A solver that will not report its parameters simply has no
      baseline; that is not a reason to fail the analysis. }
    on E: Exception do
      FHasBaseline := False;
  end;
end;

procedure TFrameSteadyState.RestoreSolverBaseline;
var
  RR:   TRoadRunner;
  I:    Integer;
  Name: string;
  Fmt:  TFormatSettings;
begin
  if not FHasBaseline then Exit;
  if (FContext = nil) or (not FContext.Session.IsLoaded) then Exit;

  RR  := FContext.Session.RoadRunner;
  Fmt := TFormatSettings.Invariant;
  try
    if FBaselineSolver <> '' then
      RR.setSteadyStateSolver(FBaselineSolver);

    for I := 0 to FBaselineParams.Count - 1 do
    begin
      Name := FBaselineParams.Names[I];
      if Name = '' then Continue;
      try
        case RR.getSteadyStateSolverParameterType(Name) of
          PARAM_TYPE_INT32, PARAM_TYPE_INT64:
            RR.setSteadyStateSolverParameterInt(Name,
              StrToIntDef(FBaselineParams.Values[Name], 0));
          PARAM_TYPE_FLOAT, PARAM_TYPE_DOUBLE:
            RR.setSteadyStateSolverParameterDouble(Name,
              StrToFloatDef(FBaselineParams.Values[Name], 0, Fmt));
          PARAM_TYPE_BOOL:
            RR.setSteadyStateSolverParameterBoolean(Name,
              SameText(FBaselineParams.Values[Name], 'True'));
        end;
      except
        { One parameter refusing its old value must not abandon the rest. }
      end;
    end;
  except
  end;
end;

function TFrameSteadyState.SetSolverParam(const ACandidates: array of string;
  AValue: Double; AAsInteger: Boolean): Boolean;
var
  RR:    TRoadRunner;
  Names: TStringList;
  Cand:  string;
  I:     Integer;
begin
  Result := False;
  RR := FContext.Session.RoadRunner;

  Names := RR.getListOfSteadyStateSolverParameterNames;
  try
    for Cand in ACandidates do
      for I := 0 to Names.Count - 1 do
        if SameText(Names[I], Cand) then
        begin
          try
            if AAsInteger then
              RR.setSteadyStateSolverParameterInt(Names[I], Trunc(AValue))
            else
              RR.setSteadyStateSolverParameterDouble(Names[I], AValue);
            Exit(True);
          except
            Exit(False);
          end;
        end;
  finally
    Names.Free;
  end;
end;

function TFrameSteadyState.ResolveModelId(const AName: string): string;
var
  RR:  TRoadRunner;
  Ids: TStringList;

  function Search(AList: TStringList): string;
  var
    I: Integer;
  begin
    Result := '';
    for I := 0 to AList.Count - 1 do
      if (AList[I] = AName) or (AList[I] = '[' + AName + ']') then
        Exit(AList[I]);
  end;

begin
  Result := '';
  if (FContext = nil) or (not FContext.Session.IsLoaded) then Exit;
  RR := FContext.Session.RoadRunner;

  Ids := RR.getFloatingSpeciesIds;
  try Result := Search(Ids); finally Ids.Free; end;
  if Result <> '' then Exit;

  Ids := RR.getBoundarySpeciesIds;
  try Result := Search(Ids); finally Ids.Free; end;
  if Result <> '' then Exit;

  Ids := RR.getGlobalParameterIds;
  try Result := Search(Ids); finally Ids.Free; end;
  if Result <> '' then Exit;

  Ids := RR.getReactionIds;
  try Result := Search(Ids); finally Ids.Free; end;
end;

procedure TFrameSteadyState.ApplyMetadataToEngine;
var
  Cmd:      TSteadyStateCommand;
  RR:       TRoadRunner;
  Unmet:    TStringList;
  IV:       TSetValue;
  Id:       string;
begin
  Cmd := SelectedSteadyState;
  if Cmd = nil then Exit;
  if (FContext = nil) or (not FContext.Session.IsLoaded) then Exit;

  RR := FContext.Session.RoadRunner;

  { Remember the user's own engine settings before writing over them, so
    the '—' row can put them back. }
  CaptureSolverBaseline;

  Unmet := TStringList.Create;
  try
    if Cmd.Solver <> '' then
      try
        RR.setSteadyStateSolver(Cmd.Solver);
      except
        Unmet.Add('solver "' + Cmd.Solver + '" is not available here');
      end;

    if Cmd.HasTolerance and
       (not SetSolverParam(TOLERANCE_PARAMS, Cmd.Tolerance, False)) then
      Unmet.Add('tolerance: this solver has no tolerance parameter');

    if Cmd.HasMaxIter and
       (not SetSolverParam(MAXITER_PARAMS, Cmd.MaxIter, True)) then
      Unmet.Add('maxiter: this solver has no iteration-limit parameter');

    { presimulate: integrate for a while and solve from there. RoadRunner's
      own solvers express this directly, which is better than running a
      time course here and throwing the result away — the engine then
      knows it is pre-simulating. A solver without it cannot honour the
      key, and says so rather than quietly solving from the initial
      state, which is a different (and often failing) analysis. }
    if Cmd.HasPreSimulate then
    begin
      SetSolverParam(PRESIM_ALLOW_PARAMS, 1, True);
      if not SetSolverParam(PRESIM_TIME_PARAMS, Cmd.PreSimulate, False) then
        Unmet.Add('presimulate: this solver cannot pre-simulate');
    end;

    { 'set:' assignments, applied before the solve. The key may name
      anything the model can set, so try the initial-value form first —
      right for a species, and what makes the value survive a reset — then
      fall back to setting the quantity itself, which is the only form a
      global parameter or a compartment size has. }
    for IV in Cmd.SetValues do
    begin
      Id := ResolveModelId(IV.Name);
      if Id = '' then
      begin
        Unmet.Add('set ' + IV.Name + ': no such quantity in the model');
        Continue;
      end;
      if not RR.setValue(AnsiString('init(' + Id + ')'), IV.Value) then
        if not RR.setValue(AnsiString('init(' +
                           CanonicalModelName(Id) + ')'), IV.Value) then
          if not RR.setValue(AnsiString(Id), IV.Value) then
            if not RR.setValue(AnsiString(CanonicalModelName(Id)),
                               IV.Value) then
              Unmet.Add('set ' + IV.Name + ': could not be set');
    end;

    { 'observables:' is NOT applied to the engine here. It is a panel
      control now: ApplyExperiment ticks it into the list, and Compute
      builds the selection from the list — so what the user sees checked is
      always what gets reported, whether the file chose it or they did.
      Applying it from the command as well would let the two disagree the
      moment the user touched a checkbox. See PopulateObservables. }

    { Report once per experiment. Anything the block asked for and did not
      get has to reach the user — a steady state solved without the
      requested pre-simulation is a different answer, not a near miss. }
    if (Unmet.Count > 0) and (FReportedFor <> FSelector.ActiveLabel) then
    begin
      FReportedFor := FSelector.ActiveLabel;
      ShowMessage('Experiment ' + FSelector.ActiveLabel +
        ': some settings could not be applied.' + sLineBreak + sLineBreak +
        Unmet.Text);
    end;
  finally
    Unmet.Free;
  end;
end;

{ -- compute / populate --------------------------------------------------- }

function TFrameSteadyState.EnsureSteadyState: Boolean;
begin
  Result := False;
  if FContext = nil then Exit;

  try
    if not FContext.Session.EnsureLoaded then
    begin
      ShowMessage('Cannot load model: ' + FContext.Session.LastError);
      Exit;
    end;
  except
    on E: Exception do
    begin
      ShowMessage('Model load failed: ' + E.Message);
      Exit;
    end;
  end;

  { A selected experiment's settings go into the engine here — on the
    click that asks for a result, not when it was selected. }
  ApplyMetadataToEngine;

  try
    { Reset before solving, or a model with conserved cycles gives a wrong
      answer once a simulation has been run.

      A simulation moves every species in the cycle. The steady-state solve
      then re-initialises only the INDEPENDENT species, taking their values
      from init[], and leaves the dependent ones wherever the simulation left
      them. The conserved total is therefore assembled from a mixture of fresh
      initial values and stale simulated ones, and the mass it is constrained
      to drifts — so the solver returns a steady state of a different system
      from the one on screen. Resetting restores them all together, which keeps
      the total consistent.

      This is a WORKAROUND for a libRoadRunner bug, not how it ought to work —
      the solve should re-initialise the whole cycle itself. When that is fixed
      upstream this line can go. Little is given up meanwhile: the solver
      pre-simulates before solving, and the pre-simulation moves the whole cycle
      consistently, so starting from the initial state costs nothing.

      Safe to do here, and the ordering is deliberate: plain reset restores
      floating species only, so slider-set parameters and boundary species are
      untouched, and a metadata 'set:' on a species survives because
      uMetaSetValues writes it through init() as well as the plain selector —
      which is exactly the case that rule exists for. resetAll would undo all
      of those and must not be used. }
    FContext.Session.RoadRunner.reset;
    FContext.Session.RoadRunner.steadyState;
  except
    on E: Exception do
    begin
      ShowMessage('Steady-state failed: ' + E.Message);
      Exit;
    end;
  end;

  Result := True;
end;

procedure TFrameSteadyState.btnComputeClick(Sender: TObject);
begin
  RecomputeAll;
end;

procedure TFrameSteadyState.btnConfigSteadyStateSolverClick(Sender: TObject);
begin
  frmConfigSteadyState := TfrmConfigSteadyState.Create (nil);
  try
    frmConfigSteadyState.SetContext (FContext);
    frmConfigSteadyState.ShowModal;
  finally
    frmConfigSteadyState.Free;
  end;
end;

procedure TFrameSteadyState.btnCopytoClipboardClick(Sender: TObject);
var
  Svc: IFMXClipboardService;
begin
  if not FHasData then Exit;
  if TPlatformServices.Current.SupportsPlatformService(
       IFMXClipboardService, Svc) then
    Svc.SetClipboard(GetCSVText);
end;

procedure TFrameSteadyState.cbScalingChange(Sender: TObject);
begin
  if FHasData then
    RefetchScalingDependent;
end;

{ Reports the first reaction whose steady-state flux is indistinguishable from
  zero. Advisory only -- see RecomputeAll, which warns but still computes.

  getReactionRates is fetched once rather than per iteration, and the ids go
  through the ReactionIds helper: getReactionIds hands back a TStringList the
  caller owns, and indexing it directly leaked one list per call. }
function TFrameSteadyState.AnyFluxesZero (ZeroFluxThreshold : Double; out FluxId : String) : Boolean;
var i     : Integer;
    Rates : TArray<Double>;
    Ids   : TArray<string>;
begin
  FluxId := '';
  Rates := FContext.Session.RoadRunner.getReactionRates;
  for i := 0 to Length (Rates) - 1 do
      if abs (Rates[i]) < ZeroFluxThreshold then
         begin
         Ids := ReactionIds;
         if i <= High (Ids) then
            FluxId := Ids[i];
         exit (True);
         end;
  Exit (False);
end;


procedure TFrameSteadyState.RecomputeAll;
var FluxId : String;
begin
  if not EnsureSteadyState then
  begin
    FHasData := False;
    Exit;
  end;

  BuildOutputSectionsIfNeeded;

  PopulateObservables;
  PopulateJacobian;
  PopulateEigenvalues;
  PopulateElasticities;
  { A zero flux makes the control coefficients FOR THAT REACTION undefined --
    it does not make the calculation impossible. A model with one dead reaction
    alongside live ones computes perfectly well, and refusing here meant Iridium
    declined work that Tellurium does without complaint.

    So the warning stays -- it is friendlier than the library's own message for
    the closed model that prompted it -- but it no longer replaces the
    calculation. If the attempt genuinely fails, report what the library said
    and carry on, rather than letting the exception abandon the rest of the
    recompute. }
  if AnyFluxesZero (ZERO_FLUX_THRESHOLD, FluxId) then
     showmessage ('Warning: the reaction flux ' + FluxId + ' is zero, so any flux ' +
                  'control coefficient involving it may be undefined.');
  try
    PopulateFluxCC;
  except
    on E: Exception do
      showmessage ('The flux control coefficients could not be computed: ' + E.Message);
  end;
  PopulateConcentrationCC;
  FHasData := True;

  FitSectionToContent(FSecObservables);
  FitSectionToContent(FSecJacobian);
  FitSectionToContent(FSecEigenvalues);
  FitSectionToContent(FSecElasticities);
  FitSectionToContent(FSecFluxCC);
  FitSectionToContent(FSecConcCC);

  if FContext <> nil then
    FContext.ShowSteadyStateTab;

  btnSave.Enabled := True;

  RefreshAllOpen3DWindows;   { NEW: after FHasData := True, before
                                  ShowSteadyStateTab is fine }
end;

procedure TFrameSteadyState.RefetchScalingDependent;
begin
  PopulateElasticities;
  PopulateFluxCC;
  PopulateConcentrationCC;
  RefreshAllOpen3DWindows;   { NEW: scaling change applies to the 3D views }
end;

procedure TFrameSteadyState.ClearAllGrids;

  procedure ClearOne(const Sec: TSteadyStateSection);
  begin
    if Sec.Grid = nil then Exit;
    Sec.Grid.BeginUpdate;
    try
      Sec.Grid.RowCount := 0;
    finally
      Sec.Grid.EndUpdate;
    end;
  end;

begin
  if not FSectionsBuilt then Exit;
  ClearOne(FSecObservables);
  ClearOne(FSecJacobian);
  ClearOne(FSecEigenvalues);
  ClearOne(FSecElasticities);
  ClearOne(FSecFluxCC);
  ClearOne(FSecConcCC);

  FitSectionToContent(FSecObservables);
  FitSectionToContent(FSecJacobian);
  FitSectionToContent(FSecEigenvalues);
  FitSectionToContent(FSecElasticities);
  FitSectionToContent(FSecFluxCC);
  FitSectionToContent(FSecConcCC);

  btnSave.Enabled := False;
end;

{ -- cell coloring ------------------------------------------------------- }

function MaxAbsValue(M: T2DMatrix): Double;
var
  R, C: Integer;
  V:    Double;
begin
  Result := 0.0;
  if M = nil then Exit;
  for R := 0 to M.r - 1 do
    for C := 0 to M.c - 1 do
    begin
      V := Abs(M[R, C]);
      if V > Result then Result := V;
    end;
end;

{ Configure a section's grid for value-coloured cells. The grid's
  TagFloat caches the per-matrix normalization constant (max abs value)
  so the draw event can scale each cell's intensity. Called every time
  a colored matrix is populated -- cheap and idempotent, and necessary
  because RecreateSectionGrid may have replaced Sec.Grid since the last
  populate. }
procedure TFrameSteadyState.ApplyColoring(const Sec: TSteadyStateSection;
                                          M: T2DMatrix);
begin
  if Sec.Grid = nil then Exit;
  Sec.Grid.DefaultDrawing   := False;
  Sec.Grid.OnDrawColumnCell := DoColoredCellDraw;
  Sec.Grid.TagFloat         := MaxAbsValue(M);
end;

procedure TFrameSteadyState.DoColoredCellDraw(Sender: TObject;
  const Canvas: TCanvas; const Column: TColumn; const Bounds: TRectF;
  const Row: Integer; const Value: TValue; const State: TGridDrawStates);
var
  G:          TStringGrid;
  Text:       string;
  V:          Double;
  MaxAbs:     Double;
  Normalized: Single;
  BgBrush:    TBrush;
  FillBounds: TRectF;
begin
  if not (Sender is TStringGrid) then
  begin
    Column.DefaultDrawCell(Canvas, Bounds, Row, Value, State);
    Exit;
  end;
  G      := TStringGrid(Sender);
  MaxAbs := G.TagFloat;
  Text   := Value.ToString;

  { Row-label cells (leftmost column) contain species/reaction names that
    won't parse as floats -- they fall through to default drawing. Same
    when MaxAbs is zero (degenerate matrix). }
  if (MaxAbs <= 0) or (not TryStrToFloat(Text, V)) then
  begin
    Column.DefaultDrawCell(Canvas, Bounds, Row, Value, State);
    Exit;
  end;

  Normalized := EnsureRange(Abs(V) / MaxAbs, 0.0, 1.0);

  if V > 0 then
    BgBrush := TBrush.Create(TBrushKind.Solid,
                             FGradientPos.InterpolateColor(Normalized))
  else
    BgBrush := TBrush.Create(TBrushKind.Solid,
                             FGradientNeg.InterpolateColor(Normalized));
  try
    FillBounds := Bounds;
    FillBounds.Inflate(3, 3);   { or 3, 3 if you want more bleed }

    Canvas.FillRect(FillBounds, 0, 0, [], 1, BgBrush);

    { Render the cell text in black ourselves. The column's default text
      color (used by DefaultDrawCell) comes from the active FMX style
      and may be light/white -- unreadable on our colored background. }
    Canvas.Fill.Color := TAlphaColorRec.Black;
    Canvas.FillText(Bounds, Text, False, 1.0, [],
                    TTextAlign.Center, TTextAlign.Center);
  finally
    BgBrush.Free;
  end;
end;

{ Resize a section's layout so the grid shows all of its data without
  internal scrolling, up to SECTION_HEIGHT_MAX. Below SECTION_HEIGHT_MIN
  we clamp to the minimum so a 2-row grid doesn't look squashed. The
  grid's column header band takes one row's worth of height, so we add
  one extra row to the count when sizing. }
procedure TFrameSteadyState.FitSectionToContent(const Sec: TSteadyStateSection);
var
  RowH:  Single;
  GridH: Single;
  Total: Single;
begin
  if (Sec.Grid = nil) or (Sec.Layout = nil) then Exit;

  RowH := Sec.Grid.RowHeight;
  if RowH <= 0 then RowH := 24;     { defensive default }

  GridH := (Sec.Grid.RowCount + 1) * RowH + SECTION_PADDING;
  Total := SECTION_HEADER_H + GridH;

  if Total < SECTION_HEIGHT_MIN then Total := SECTION_HEIGHT_MIN;
  if Total > SECTION_HEIGHT_MAX then Total := SECTION_HEIGHT_MAX;

  Sec.Layout.Height := Total;
end;

{ -- populate individual grids ------------------------------------------- }


{ The values of whatever the user ticked, in the order the selector lists
  them. Read one at a time with getValue, so the name and the number are
  paired by construction rather than by two lists lining up.

  This deliberately does NOT go through computeSteadyStateValues. That call
  runs the solver -- libComputeSteadyStateValues solves internally -- so
  reading the grid used to re-solve the model, and a second solve trips a
  libRoadRunner bug that corrupts conserved moiety totals (it rebuilds them
  from the current dependent species plus the init[] values of the rest).
  On Hynne 2001 glycolysis that moved GlcX off a true 6.803649 and walked it
  further on every repopulate.

  EnsureSteadyState has already reset and solved by the time we get here,
  and getValue only reads, so that one solve is now the only one and every
  panel below reads the same state. Keep it that way: a per-quantity getter
  here is the point, not an incidental choice. }
procedure TFrameSteadyState.PopulateObservables;
var
  Names:  TArray<string>;
  G:      TStringGrid;
  I:      Integer;
begin
  Names := SelectedObservables;

  SetupKeyValueGrid(FSecObservables, 'Observable', 'Value', Length(Names));
  if Length(Names) = 0 then Exit;

  G := FSecObservables.Grid;
  G.BeginUpdate;
  try
    for I := 0 to High(Names) do
    begin
      G.Cells[0, I] := Names[I];
      { getValue answers 0 for an id it cannot resolve rather than raising,
        so an unrecognised selection shows as 0 rather than blank as it did
        when RoadRunner returned a short answer. }
      G.Cells[1, I] := FormatCell(
        FContext.Session.RoadRunner.getValue(AnsiString(Names[I])), FDecimalPlaces);
    end;
  finally
    G.EndUpdate;
  end;
end;

procedure TFrameSteadyState.PopulateJacobian;
var
  Species: TArray<string>;
  DSpecies: TArray<string>;
  M:       T2DMatrix;
begin
  Species := SpeciesIds;
  M := FContext.Session.RoadRunner.getFullJacobian;
  try
    Setlength (DSpecies, length (Species));
    for var i := 0 to length (Species) - 1 do
        DSpecies[i] := 'D_' + Species[i];

    SetupMatrixGrid(FSecJacobian, Species, DSpecies);
    FillMatrixCells(FSecJacobian.Grid, M, FDecimalPlaces);
    ApplyColoring(FSecJacobian, M);
  finally
    M.Free;
  end;
end;

procedure TFrameSteadyState.PopulateEigenvalues;
var
  M:       T2DMatrix;
  HasImag: Boolean;
  G:       TStringGrid;
  I:       Integer;
begin
  M := FContext.Session.RoadRunner.getEigenvalues;
  try
    HasImag := M.c >= 2;
    SetupEigenvalueGrid(FSecEigenvalues, HasImag, M.r);
    G := FSecEigenvalues.Grid;
    G.BeginUpdate;
    try
      for I := 0 to M.r - 1 do
      begin
        G.Cells[0, I] := IntToStr(I + 1);
        G.Cells[1, I] := FormatCell(M[I, 0], FDecimalPlaces);
        if HasImag then
          G.Cells[2, I] := FormatCell(M[I, 1], FDecimalPlaces);
      end;
    finally
      G.EndUpdate;
    end;
  finally
    M.Free;
  end;
end;

procedure TFrameSteadyState.PopulateElasticities;
var
  Species:   TArray<string>;
  Reactions: TArray<string>;
  M:         T2DMatrix;
begin
  Species   := SpeciesIds;
  Reactions := ReactionIds;

  if Scaled then
    M := FContext.Session.RoadRunner.getScaledElasticityMatrix
  else
    M := FContext.Session.RoadRunner.getUnScaledElasticityMatrix;
  try
    SetupMatrixGrid(FSecElasticities, Reactions, Species);
    FillMatrixCells(FSecElasticities.Grid, M, FDecimalPlaces);
    ApplyColoring(FSecElasticities, M);
  finally
    M.Free;
  end;
end;

procedure TFrameSteadyState.PopulateFluxCC;
var
  Reactions: TArray<string>;
  EReactions: TArray<string>;
  M:         T2DMatrix;
begin
  Reactions := ReactionIds;

  if Scaled then
    M := FContext.Session.RoadRunner.getScaledFluxControlCoefficientMatrix
  else
    M := FContext.Session.RoadRunner.getUnscaledFluxControlCoefficientMatrix;
  try
    Setlength (EReactions, length (Reactions));
    for var i := 0 to length (Reactions) - 1 do
        EReactions[i] := 'E_' + Reactions[i];

    SetupMatrixGrid(FSecFluxCC, Reactions, EReactions);
    FillMatrixCells(FSecFluxCC.Grid, M, FDecimalPlaces);
    ApplyColoring(FSecFluxCC, M);
  finally
    M.Free;
  end;
end;

procedure TFrameSteadyState.PopulateConcentrationCC;
var
  Species:   TArray<string>;
  Reactions: TArray<string>;
  M:         T2DMatrix;
begin
  Species   := SpeciesIds;
  Reactions := ReactionIds;

  if Scaled then
    M := FContext.Session.RoadRunner
            .getScaledConcentrationControlCoefficientMatrix
  else
    M := FContext.Session.RoadRunner
            .getUnscaledConcentrationControlCoefficientMatrix;
  try
    for var i := 0 to length (Reactions) - 1 do
        Reactions[i] := 'E_' + Reactions[i];

    SetupMatrixGrid(FSecConcCC, Species, Reactions);
    FillMatrixCells(FSecConcCC.Grid, M, FDecimalPlaces);
    ApplyColoring(FSecConcCC, M);
  finally
    M.Free;
  end;
end;

{ -- slider integration -------------------------------------------------- }

procedure TFrameSteadyState.btnSlidersClick(Sender: TObject);
var
  Names:  TArray<string>;
  Values: TArray<Double>;
begin
  if FContext = nil then Exit;

  if not EnsureSteadyState then Exit;

  if not FContext.SliderContainer.ParamPanelVisible then
  begin
    Names  := FContext.Session.GetTunableNames;
    Values := FContext.Session.GetTunableValues;
    FContext.SliderContainer.LoadParams(Names, Values);
  end;

  FContext.SliderContainer.ToggleParamPanel;
end;

procedure TFrameSteadyState.OnSliderReleased(Sender: TObject;
  const ASliderString: string; const AValue: Single);
begin
  if FContext = nil then Exit;

  FContext.Session.SetParameterValue(ASliderString, AValue);
  RecomputeAll;
end;

{ "Reset all": apply every value, then solve once. Solving per slider walks
  the model through parameter sets it was never in -- the ones that fail
  when the sliders have been pushed out of the solvable region. See
  TFrameSliderContainer.DoBtnResetClick. }
procedure TFrameSteadyState.OnSlidersBatchChanged(Sender: TObject;
  const ANames: TArray<string>; const AValues: TArray<Double>);
var
  I: Integer;
begin
  if FContext = nil then Exit;

  for I := 0 to High(ANames) do
    if I < Length(AValues) then
      FContext.Session.SetParameterValue(ANames[I], AValues[I]);

  RecomputeAll;
end;


function TFrameSteadyState.CSVEscape(const S: string): string;
begin
  { RFC 4180: quote a field if it contains comma, quote, CR, or LF;
    double any embedded quotes. Numbers and plain identifiers pass
    through unchanged, which is what we want for downstream parsers. }
  if (Pos(',',  S) > 0) or
     (Pos('"',  S) > 0) or
     (Pos(#13,  S) > 0) or
     (Pos(#10,  S) > 0) then
    Result := '"' + StringReplace(S, '"', '""', [rfReplaceAll]) + '"'
  else
    Result := S;
end;

procedure TFrameSteadyState.WriteSectionToCSV(AWriter: TTextWriter;
                                              const ATitle: string;
                                              const Sec: TSteadyStateSection);
var
  G:     TStringGrid;
  R, C:  Integer;
  Line:  string;
  Hdr:   string;
begin
  if (Sec.Grid = nil) or (Sec.Grid.ColumnCount = 0) then Exit;

  G := Sec.Grid;

  AWriter.WriteLine('# ' + ATitle);

  { Header row: walk the columns and emit each header. The leftmost
    column of matrix grids has an empty header by convention -- that
    just produces a leading comma, which is what we want (so the
    column-label row aligns with the data columns underneath). }
  Line := '';
  for C := 0 to G.ColumnCount - 1 do
  begin
    if G.Columns[C] is TStringColumn then
      Hdr := TStringColumn(G.Columns[C]).Header
    else
      Hdr := '';
    if C > 0 then Line := Line + ',';
    Line := Line + CSVEscape(Hdr);
  end;
  AWriter.WriteLine(Line);

  { Data rows -- read Cells directly so what we save matches what the
    user sees on screen (including FormatCell's number formatting). }
  for R := 0 to G.RowCount - 1 do
  begin
    Line := '';
    for C := 0 to G.ColumnCount - 1 do
    begin
      if C > 0 then Line := Line + ',';
      Line := Line + CSVEscape(G.Cells[C, R]);
    end;
    AWriter.WriteLine(Line);
  end;

  AWriter.WriteLine('');   { blank line separates sections }
end;

{ ── Python export ────────────────────────────────────────────────────────
  A Tellurium script that reproduces what this panel does: solve, then print
  the observables the user chose and each matrix the panel shows. Written
  from the panel's current state — the observables checklist, the
  Scaled/Unscaled combo, the decimals spin — so the script prints what is on
  screen rather than some canonical default.

  Matrices are printed through the model's own labels rather than as bare
  arrays, since a control-coefficient matrix with no row and column names is
  nearly unreadable. }

function TFrameSteadyState.GetPythonScript(const AntimonyText: string): string;
var
  SB:      TStringBuilder;
  Fmt:     TFormatSettings;
  Obs:     TArray<string>;
  Cmd:     TSteadyStateCommand;
  IV:      TSetValue;
  I:       Integer;
  ScaleS:  string;
  Solver:  string;

  function PyStr(const S: string): string;
  begin
    { Double quotes: a rate-of-change id ends with an apostrophe. }
    Result := '"' + S + '"';
  end;

  { A labelled matrix print, using RoadRunner's own accessor. }
  procedure EmitMatrix(const ATitle, ACall: string);
  begin
    SB.AppendLine('print("' + ATitle + '")');
    SB.AppendLine('m = ' + ACall);
    SB.AppendLine('print(pd.DataFrame(m, index=m.rownames, ' +
                  'columns=m.colnames).round(DECIMALS))');
    SB.AppendLine('print()');
  end;

begin
  Fmt := TFormatSettings.Invariant;

  if FContext = nil then
    Exit('# Iridium: no analysis context.');
  if not FContext.Session.IsLoaded then
    Exit('# Iridium: no model loaded.');

  Obs := SelectedObservables;
  if Scaled then ScaleS := 'Scaled' else ScaleS := 'Unscaled';

  SB := TStringBuilder.Create;
  try
    SB.AppendLine('# Python script generated by Iridium steady state.');
    SB.AppendLine('# Solves the steady state and prints the same values the');
    SB.AppendLine('# Steady State panel shows.');
    SB.AppendLine;
    SB.AppendLine('import tellurium as te');
    SB.AppendLine('import pandas as pd');
    SB.AppendLine;
    SB.AppendLine('DECIMALS = ' + IntToStr(FDecimalPlaces));
    SB.AppendLine;

    { ── Model ────────────────────────────────────────────────────────── }
    SB.AppendLine('# ── Model ─────────────────────────────────────────────');
    SB.AppendLine('r = te.loada(r"""');
    SB.AppendLine(AntimonyText.TrimRight);
    SB.AppendLine('""")');
    SB.AppendLine;

    { ── The experiment's own settings ────────────────────────────────── }
    Cmd := SelectedSteadyState;
    if Cmd <> nil then
    begin
      SB.AppendLine('# ── From the metadata experiment ' +
                    FSelector.ActiveLabel + ' ──');
      for IV in Cmd.SetValues do
        SB.AppendLine(Format('r[%s] = %s',
          [PyStr(IV.Name), FloatToStr(IV.Value, Fmt)]));
      if Cmd.HasPreSimulate then
        SB.AppendLine(Format('r.simulate(0, %s)   # presimulate',
          [FloatToStr(Cmd.PreSimulate, Fmt)]));
      SB.AppendLine;
    end;

    { The solver actually in effect, whether it came from the block or the
      configuration dialog. }
    Solver := '';
    try
      Solver := FContext.Session.RoadRunner.getCurrentSteadyStateSolverName;
    except
      { A solver that will not name itself simply goes unmentioned. }
    end;
    if Solver <> '' then
    begin
      SB.AppendLine('r.setSteadyStateSolver(' + PyStr(Solver) + ')');
      SB.AppendLine;
    end;

    { ── Solve ────────────────────────────────────────────────────────── }
    SB.AppendLine('# ── Steady state ──────────────────────────────────────');
    if Length(Obs) > 0 then
    begin
      SB.Append('r.steadyStateSelections = [');
      for I := 0 to High(Obs) do
      begin
        if I > 0 then SB.Append(', ');
        SB.Append(PyStr(Obs[I]));
      end;
      SB.AppendLine(']');
    end;
    { Same reset the panel does before solving — see EnsureSteadyState. In a
      model with conserved cycles, solving after a simulation re-initialises
      only the independent species and leaves the dependent ones where the run
      left them, so the conserved total drifts. Without this line the script
      would not reproduce what the panel showed. }
    SB.AppendLine('r.reset()');
    SB.AppendLine('r.steadyState()');
    SB.AppendLine;

    SB.AppendLine('print("Observables")');
    SB.AppendLine('for name, value in zip(r.steadyStateSelections, ' +
                  'r.getSteadyStateValues()):');
    SB.AppendLine('    print(f"{name:<20} {value:.{DECIMALS}g}")');
    SB.AppendLine('print()');
    SB.AppendLine;

    { ── The matrices, in panel order ─────────────────────────────────── }
    SB.AppendLine('# ── ' + ScaleS + ' matrices, as shown on the panel ────');
    EmitMatrix('Jacobian', 'r.getFullJacobian()');

    { Not rounded and not put in a DataFrame: eigenvalues are complex, and
      rounding a complex column is not something pandas will do. }
    SB.AppendLine('print("Eigenvalues")');
    SB.AppendLine('for ev in r.getFullEigenValues():');
    SB.AppendLine('    print(f"  {ev:.{DECIMALS}g}")');
    SB.AppendLine('print()');

    if Scaled then
    begin
      EmitMatrix('Elasticities (scaled)',
                 'r.getScaledElasticityMatrix()');
      EmitMatrix('Flux Control Coefficients (scaled)',
                 'r.getScaledFluxControlCoefficientMatrix()');
      EmitMatrix('Concentration Control Coefficients (scaled)',
                 'r.getScaledConcentrationControlCoefficientMatrix()');
    end
    else
    begin
      EmitMatrix('Elasticities (unscaled)',
                 'r.getUnscaledElasticityMatrix()');
      EmitMatrix('Flux Control Coefficients (unscaled)',
                 'r.getUnscaledFluxControlCoefficientMatrix()');
      EmitMatrix('Concentration Control Coefficients (unscaled)',
                 'r.getUnscaledConcentrationControlCoefficientMatrix()');
    end;

    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

{ ── the Text tab ─────────────────────────────────────────────────────────
  The same six grids the output panel shows, as text. Column-aligned rather
  than comma-separated: this is for reading on screen, and the CSV that Save
  Results writes is the machine-readable form. Read out of the grids, so
  what is shown is exactly what was computed and formatted for display —
  including the decimals setting. }

function TFrameSteadyState.SectionAsText(const ATitle: string;
  const Sec: TSteadyStateSection): string;
var
  G:      TStringGrid;
  R, C:   Integer;
  Widths: TArray<Integer>;
  SB:     TStringBuilder;
  Line:   string;
  Txt:    string;

  function HeaderOf(ACol: Integer): string;
  begin
    if G.Columns[ACol] is TStringColumn then
      Result := TStringColumn(G.Columns[ACol]).Header
    else
      Result := '';
  end;

begin
  Result := '';
  if (Sec.Grid = nil) or (Sec.Grid.ColumnCount = 0) or
     (Sec.Grid.RowCount = 0) then Exit;

  G := Sec.Grid;

  { Widest cell per column, headers included, so the columns line up. }
  SetLength(Widths, G.ColumnCount);
  for C := 0 to G.ColumnCount - 1 do
  begin
    Widths[C] := Length(HeaderOf(C));
    for R := 0 to G.RowCount - 1 do
      if Length(G.Cells[C, R]) > Widths[C] then
        Widths[C] := Length(G.Cells[C, R]);
  end;

  SB := TStringBuilder.Create;
  try
    SB.AppendLine(ATitle);
    SB.AppendLine(StringOfChar('-', Length(ATitle)));

    Line := '';
    for C := 0 to G.ColumnCount - 1 do
      Line := Line + HeaderOf(C).PadRight(Widths[C]) + '  ';
    SB.AppendLine(Line.TrimRight);

    for R := 0 to G.RowCount - 1 do
    begin
      Line := '';
      for C := 0 to G.ColumnCount - 1 do
      begin
        Txt := G.Cells[C, R];
        { Numbers right-aligned, names left — a column of figures is far
          easier to compare down the decimal point. Column 0 is the row
          label in every one of these grids. }
        if C = 0 then
          Line := Line + Txt.PadRight(Widths[C]) + '  '
        else
          Line := Line + Txt.PadLeft(Widths[C]) + '  ';
      end;
      SB.AppendLine(Line.TrimRight);
    end;

    SB.AppendLine('');
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

{ Adopt the precision the user chose on the text output panel. Done by
  moving this panel's own spin box, so the two controls agree and the one
  handler does the re-rendering — rather than setting FDecimalPlaces behind
  the spin's back and leaving it showing a number that is no longer true. }
procedure TFrameSteadyState.SetDisplayDecimals(ADecimals: Integer);
begin
  if ADecimals <= 0 then Exit;
  if Round(spnDecimals.Value) = ADecimals then Exit;

  spnDecimals.Value := ADecimals;   { fires spnDecimalsChange }
end;

function TFrameSteadyState.GetTextView(ADecimals: Integer): string;
var
  SB:       TStringBuilder;
  ScalingS: string;
begin
  if not FHasData then
    Exit('No steady-state results yet — press Compute on the ' +
         'Steady State panel.');

  { ADecimals is deliberately ignored. This panel has its own Decimals spin
    box, and that is what formatted the grids these lines are read from;
    honouring the shell's plot-decimals here would mean re-rendering every
    grid, so merely looking at the Text tab would silently change the
    numbers on the panel behind it. }

  if Scaled then ScalingS := 'Scaled' else ScalingS := 'Unscaled';

  SB := TStringBuilder.Create;
  try
    SB.AppendLine('Steady-State Analysis Results');
    SB.AppendLine('Generated: ' +
                  FormatDateTime('yyyy-mm-dd hh:nn:ss', Now));
    SB.AppendLine('Scaling:   ' + ScalingS);
    SB.AppendLine('');

    SB.Append(SectionAsText('Observables',  FSecObservables));
    SB.Append(SectionAsText('Jacobian',     FSecJacobian));
    SB.Append(SectionAsText('Eigenvalues',  FSecEigenvalues));
    SB.Append(SectionAsText('Elasticities (' + ScalingS + ')',
                            FSecElasticities));
    SB.Append(SectionAsText('Flux Control Coefficients (' + ScalingS + ')',
                            FSecFluxCC));
    SB.Append(SectionAsText('Concentration Control Coefficients (' +
                            ScalingS + ')', FSecConcCC));

    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

procedure TFrameSteadyState.WriteCSV(AWriter: TTextWriter);
var
  ScalingS: string;
begin
  if not FHasData then Exit;

  if Scaled then ScalingS := 'Scaled' else ScalingS := 'Unscaled';

  AWriter.WriteLine('# Steady-State Analysis Results');
  AWriter.WriteLine('# Generated: ' +
                    FormatDateTime('yyyy-mm-dd hh:nn:ss', Now));
  AWriter.WriteLine('# Scaling: ' + ScalingS);
  AWriter.WriteLine('');

  WriteSectionToCSV(AWriter, 'Observables',
                    FSecObservables);
  WriteSectionToCSV(AWriter, 'Jacobian',
                    FSecJacobian);
  WriteSectionToCSV(AWriter, 'Eigenvalues',
                    FSecEigenvalues);
  WriteSectionToCSV(AWriter, 'Elasticities (' + ScalingS + ')',
                    FSecElasticities);
  WriteSectionToCSV(AWriter, 'Flux Control Coefficients (' + ScalingS + ')',
                    FSecFluxCC);
  WriteSectionToCSV(AWriter, 'Concentration Control Coefficients (' +
                    ScalingS + ')', FSecConcCC);
end;

procedure TFrameSteadyState.SaveToCSV(const APath: string);
var
  Writer: TStreamWriter;
begin
  Writer := TStreamWriter.Create(APath, False, TEncoding.UTF8);
  try
    WriteCSV(Writer);
  finally
    Writer.Free;
  end;
end;

function TFrameSteadyState.GetCSVText: string;
var
  Writer: TStringWriter;
begin
  Writer := TStringWriter.Create;
  try
    WriteCSV(Writer);
    Result := Writer.ToString;
  finally
    Writer.Free;
  end;
end;

procedure TFrameSteadyState.btnSaveClick(Sender: TObject);
var
  Dlg:         TSaveDialog;
  DefaultName: string;
  ScalingS:    string;
begin
 if not FHasData then Exit;

  if Scaled then ScalingS := 'scaled' else ScalingS := 'unscaled';
  DefaultName := Format('steadystate_%s_%s.csv',
                  [ScalingS,
                   FormatDateTime('yyyymmdd_hhnnss', Now)]);

  Dlg := TSaveDialog.Create(nil);
  try
    Dlg.Filter     := 'CSV files (*.csv)|*.csv|All files (*.*)|*.*';
    Dlg.DefaultExt := 'csv';
    Dlg.FileName   := DefaultName;
    Dlg.Options    := Dlg.Options + [TOpenOption.ofOverwritePrompt];

    if Dlg.Execute then
    begin
      try
        SaveToCSV(Dlg.FileName);
      except
        on E: Exception do
          ShowMessage('Save failed: ' + E.Message);
      end;
    end;
  finally
    Dlg.Free;
  end;
end;

procedure TFrameSteadyState.RepopulateAllFromCurrentState;
begin
  { Steady state is already solved -- the Populate* methods only read
    matrices from RoadRunner, they don't re-trigger steadyState. So
    this is cheap: just re-renders the six grids with the new format
    (and re-applies coloring, which is fine -- MaxAbs is unchanged). }
  PopulateObservables;
  PopulateJacobian;
  PopulateEigenvalues;
  PopulateElasticities;
  PopulateFluxCC;
  PopulateConcentrationCC;
end;

procedure TFrameSteadyState.AttachToSliders;
begin
  if FContext = nil then Exit;
  { Steady-state uses release-only updates: solves are less robust than
    time-course integration and we don't want to hammer them on every
    thumb pixel. Handler is named OnSliderReleased to document that. }
  FContext.SliderContainer.OnSliderChanged := OnSliderReleased;
  FContext.SliderContainer.OnSlidersBatchChanged := OnSlidersBatchChanged;
  FContext.SliderContainer.ReleaseOnlyMode := True;
end;

procedure TFrameSteadyState.AttachBar3DButton(var Sec: TSteadyStateSection;
                                                AKind: TBar3DMatrixKind);
 begin
    Sec.Btn3D := TSpeedButton.Create(Sec.HeaderHost);
    Sec.Btn3D.Parent := Sec.HeaderHost;
    Sec.Btn3D.Align := TAlignLayout.Right;
    Sec.Btn3D.Width := 88;
    Sec.Btn3D.Margins.Right := 4;
    Sec.Btn3D.Margins.Top := 1;
    Sec.Btn3D.Margins.Bottom := 1;
    Sec.Btn3D.Text := '3D View';
    Sec.Btn3D.Hint := 'Open this matrix as a 3D bar chart';
    Sec.Btn3D.ShowHint := True;
    Sec.Btn3D.Tag := Ord(AKind);
    Sec.Btn3D.OnClick := btn3DClick;
 end;


function TFrameSteadyState.BuildMatrixFor(AKind: TBar3DMatrixKind;
                                            out M: T2DMatrix;
                                            out ARowLabels, AColLabels: TArray<string>;
                                            out AZLabel: string): Boolean;
  var
    RR: TRoadRunner;
    EReactions: TArray<string>;
    I: Integer;
  begin
    Result := False;
    M := nil;
    if FContext = nil then Exit;
    if not FContext.Session.IsLoaded then Exit;

    RR := FContext.Session.RoadRunner;

    case AKind of
      mkElasticities:
        begin
          ARowLabels := ReactionIds;     { rows are reactions }
          AColLabels := SpeciesIds;      { cols are species   }
          if Scaled then
            M := RR.getScaledElasticityMatrix
          else
            M := RR.getUnscaledElasticityMatrix;
        end;

      mkFluxCC:
        begin
          ARowLabels := ReactionIds;
          AColLabels := ReactionIds;
          SetLength(EReactions, Length(AColLabels));
          for I := 0 to High(AColLabels) do
            EReactions[I] := 'E_' + AColLabels[I];
          AColLabels := EReactions;
          if Scaled then
            M := RR.getScaledFluxControlCoefficientMatrix
          else
            M := RR.getUnscaledFluxControlCoefficientMatrix;
        end;

      mkConcCC:
        begin
          ARowLabels := SpeciesIds;
          AColLabels := ReactionIds;
          SetLength(EReactions, Length(AColLabels));
          for I := 0 to High(AColLabels) do
            EReactions[I] := 'E_' + AColLabels[I];
          AColLabels := EReactions;
          if Scaled then
            M := RR.getScaledConcentrationControlCoefficientMatrix
          else
            M := RR.getUnscaledConcentrationControlCoefficientMatrix;
        end;
    end;

    AZLabel := Bar3DKindZLabel(AKind, Scaled);
    Result  := M <> nil;
end;


function TFrameSteadyState.GetOrCreate3DWindow(AKind: TBar3DMatrixKind): TfrmBar3D;
  begin
    if F3DWindows = nil then
      F3DWindows := TDictionary<TBar3DMatrixKind, TfrmBar3D>.Create;

    if F3DWindows.TryGetValue(AKind, Result) then Exit;

    Result := TfrmBar3D.Create(Application);
    Result.OnFormClosed := On3DWindowClosed;
    F3DWindows.Add(AKind, Result);
    Result.FreeNotification(Self);
end;


  procedure TFrameSteadyState.On3DWindowClosed(Sender: TObject);
  var
    W: TfrmBar3D;
  begin
    if not (Sender is TfrmBar3D) then Exit;
    W := TfrmBar3D(Sender);
    if F3DWindows <> nil then
      F3DWindows.Remove(W.Kind);
  end;


  procedure TFrameSteadyState.btn3DClick(Sender: TObject);
  var
    Kind: TBar3DMatrixKind;
    M: T2DMatrix;
    RowLabels, ColLabels: TArray<string>;
    ZLabel: string;
    Wnd: TfrmBar3D;
  begin
    if not FHasData then
    begin
      { Be polite: a click before Compute should just trigger one and
        come back, rather than silently doing nothing. }
      RecomputeAll;
      if not FHasData then Exit;
    end;

    Kind := TBar3DMatrixKind((Sender as TSpeedButton).Tag);

    if not BuildMatrixFor(Kind, M, RowLabels, ColLabels, ZLabel) then Exit;
    try
      Wnd := GetOrCreate3DWindow(Kind);
      Wnd.LoadMatrix(Kind, M, RowLabels, ColLabels, ZLabel, Scaled);
      Wnd.Show;
      Wnd.BringToFront;
    finally
      M.Free;
    end;
  end;


  procedure TFrameSteadyState.Refresh3DWindow(AKind: TBar3DMatrixKind);
  var
    Wnd: TfrmBar3D;
    M: T2DMatrix;
    RowLabels, ColLabels: TArray<string>;
    ZLabel: string;
  begin
    if F3DWindows = nil then Exit;
    if not F3DWindows.TryGetValue(AKind, Wnd) then Exit;
    if not FHasData then Exit;

    if not BuildMatrixFor(AKind, M, RowLabels, ColLabels, ZLabel) then Exit;
    try
      Wnd.LoadMatrix(AKind, M, RowLabels, ColLabels, ZLabel, Scaled);
    finally
      M.Free;
    end;
  end;


  procedure TFrameSteadyState.RefreshAllOpen3DWindows;
  begin
    Refresh3DWindow(mkElasticities);
    Refresh3DWindow(mkFluxCC);
    Refresh3DWindow(mkConcCC);
  end;



  procedure TFrameSteadyState.CloseAll3DWindows;
  var
    Wnd: TfrmBar3D;
    Kinds: TArray<TBar3DMatrixKind>;
    K: TBar3DMatrixKind;
  begin
    if F3DWindows = nil then Exit;
    { Snapshot keys -- Close fires OnFormClosed which mutates the dict. }
    Kinds := F3DWindows.Keys.ToArray;
    for K in Kinds do
      if F3DWindows.TryGetValue(K, Wnd) then
        Wnd.Close;
  end;




end.
