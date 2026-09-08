unit uCommonTypes;

interface

Uses System.Classes,
     Generics.Collections,
     uPlotSeries;

type
  { TModelErrorState used to be declared here as well as in the Antimony
    wrapper. Two identical records with the same name are not the same type
    to Delphi, so which one a unit saw depended on its uses order. It now
    lives only in uAntimonyTypes, which is where the functions returning it
    live; take it from there. }

  TLoadDataFile = class
      FileName : string;
      ParameterName : string; // The x column
      Series : TList<TPlotSeries>;
      constructor Create;
      destructor Destroy; override;
  end;

  { The CSV overlays belonging to one analysis panel.

    Loaded data is scoped to the panel it was loaded on: data loaded on the
    time-course plot describes a time course and has no meaning on a parameter
    scan, so each panel keeps its own catalogue, its own dropdown selection and
    its own record of what was on screen when the user switched away.

      Files         - every dataset loaded on this panel; owns its entries.
      DisplayedIds  - SeriesId of each overlay drawn when the panel was left,
                      so returning to it re-draws exactly that set (which may
                      be several datasets, when "overlay data" is on).
      SelectedIndex - the filename dropdown's selection, an index into Files. }
  TPanelDataFiles = class
      Files         : TList<TLoadDataFile>;
      DisplayedIds  : TStringList;
      SelectedIndex : Integer;
      constructor Create;
      destructor Destroy; override;
      procedure ClearFiles;
  end;

{ Case-sensitive lookup in a TStrings.

  SBML identifiers are case-sensitive, so a model may legitimately declare
  both 'a' and 'A' — which reach the result matrix, the axis combos and the
  observable lists as '[a]' and '[A]'. TStrings.IndexOf compares with
  CompareText unless the list happens to be a TStringList with CaseSensitive
  set, so it answers with whichever of the two comes first and the caller
  then operates on the wrong observable. Use this wherever the string being
  looked up is a model identifier and the list is not known to be
  case-sensitive; a miss stays a miss, because a name that differs only in
  case names a different thing. }
function IndexOfExact(AStrings: TStrings; const AName: string): Integer;

implementation

function IndexOfExact(AStrings: TStrings; const AName: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  if AStrings = nil then Exit;
  for I := 0 to AStrings.Count - 1 do
    if AStrings[I] = AName then
      Exit(I);
end;

constructor TLoadDataFile.Create;
begin
  inherited;
  Series := TList<TPlotSeries>.Create;
end;

destructor TLoadDataFile.Destroy;
var
  I: Integer;
begin
  { The clones handed to Series belong to this object — the plot keeps its own
    copies — so free them along with the list. }
  for I := 0 to Series.Count - 1 do
    Series[I].Free;
  Series.Free;
  inherited;
end;

constructor TPanelDataFiles.Create;
begin
  inherited;
  Files         := TList<TLoadDataFile>.Create;
  DisplayedIds  := TStringList.Create;
  { SeriesIds carry the data file's name; compare them exactly. }
  DisplayedIds.CaseSensitive := True;
  SelectedIndex := -1;
end;

destructor TPanelDataFiles.Destroy;
begin
  ClearFiles;
  Files.Free;
  DisplayedIds.Free;
  inherited;
end;

{ Files owns its TLoadDataFile entries (which own their cloned series), so
  emptying the list means freeing them. }
procedure TPanelDataFiles.ClearFiles;
var
  I: Integer;
begin
  for I := 0 to Files.Count - 1 do
    Files[I].Free;
  Files.Clear;
  DisplayedIds.Clear;
  SelectedIndex := -1;
end;

end.

