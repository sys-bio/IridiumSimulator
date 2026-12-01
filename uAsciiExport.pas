unit uAsciiExport;

{ Everything Iridium exports must be plain 7-bit ASCII with no byte-order
  mark: files go into LaTeX (Overleaf) and other tools that choke on
  anything else. Every export path goes through this unit.

  Plain text (Python, CSV, Antimony, reports): typographic characters are
  folded to an ASCII look-alike; anything left over becomes '?'. Antimony
  identifiers are ASCII by definition, so non-ASCII text in a model can only
  be in comments and display names, where '?' is harmless.

  XML (SBML, SED-ML, OMEX entries): every non-ASCII character becomes a
  numeric character reference (&#x3C4;), which any XML reader turns back
  into the original character, so nothing is lost. }

interface

function AsciiOnly(const S: string): string;
function AsciiXml(const S: string): string;

{ Writes S as ASCII bytes, no BOM. S is passed through AsciiOnly first, so
  text already made ASCII by AsciiXml passes through unchanged. }
procedure WriteAsciiFile(const APath, S: string);

{ Rewrites the text entries of a zip (an OMEX archive) as ASCII: XML-like
  entries through AsciiXml, other text through AsciiOnly. Entries with
  other extensions are copied byte for byte. }
procedure AsciiZipTextEntries(const AZipPath: string);

procedure CopyAsciiToClipboard(const S: string);

implementation

uses
  System.SysUtils, System.Classes, System.IOUtils, System.Zip,
  System.Generics.Collections, FMX.Platform;

function FoldChar(C: Char): string;
begin
  case Ord(C) of
    $00A0, $2000..$200A, $202F, $205F: Result := ' ';
    $200B..$200D, $FEFF:               Result := '';
    $2010..$2015, $2212:               Result := '-';
    $2500, $2501, $2504..$250B, $2550: Result := '-';
    $2502, $2503, $2551:               Result := '|';
    $2018, $2019, $201A, $2032:        Result := '''';
    $201C, $201D, $201E, $2033:        Result := '"';
    $2026:                             Result := '...';
    $2022, $00B7, $2219:               Result := '*';
    $2190:                             Result := '<-';
    $2192, $25B8, $25B6, $203A:        Result := '->';
    $2194:                             Result := '<->';
    $21D2:                             Result := '=>';
    $00D7:                             Result := 'x';
    $00B1:                             Result := '+/-';
    $2264:                             Result := '<=';
    $2265:                             Result := '>=';
    $2260:                             Result := '!=';
    $00B0:                             Result := ' deg';
    $00B5, $03BC:                      Result := 'u';
    $2713, $2714:                      Result := 'ok';
    $2717, $2718:                      Result := 'x';
  else
    Result := '?';
  end;
end;

function IsHigh(C: Char): Boolean; inline;
begin
  Result := (Ord(C) >= $D800) and (Ord(C) <= $DBFF);
end;

function IsLow(C: Char): Boolean; inline;
begin
  Result := (Ord(C) >= $DC00) and (Ord(C) <= $DFFF);
end;

function AsciiOnly(const S: string): string;
var
  SB: TStringBuilder;
  I:  Integer;
  C:  Char;
begin
  SB := TStringBuilder.Create(Length(S));
  try
    I := 1;
    while I <= Length(S) do
    begin
      C := S[I];
      if Ord(C) < $80 then
        SB.Append(C)
      else if IsHigh(C) then
      begin
        SB.Append('?');               { one '?' per code point, not per half }
        if (I < Length(S)) and IsLow(S[I + 1]) then
          Inc(I);
      end
      else
        SB.Append(FoldChar(C));
      Inc(I);
    end;
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

function AsciiXml(const S: string): string;
var
  SB:   TStringBuilder;
  I:    Integer;
  C:    Char;
  Code: Integer;
begin
  SB := TStringBuilder.Create(Length(S));
  try
    I := 1;
    while I <= Length(S) do
    begin
      C := S[I];
      if Ord(C) < $80 then
        SB.Append(C)
      else if Ord(C) = $FEFF then
        { a BOM carries no content }
      else
      begin
        Code := Ord(C);
        if IsHigh(C) and (I < Length(S)) and IsLow(S[I + 1]) then
        begin
          Code := $10000 + ((Ord(C) - $D800) shl 10) + (Ord(S[I + 1]) - $DC00);
          Inc(I);
        end;
        SB.Append('&#x' + IntToHex(Code, 1) + ';');
      end;
      Inc(I);
    end;
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

procedure WriteAsciiFile(const APath, S: string);
begin
  TFile.WriteAllBytes(APath, TEncoding.ASCII.GetBytes(AsciiOnly(S)));
end;

function IsXmlEntry(const AName: string): Boolean;
var
  Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(AName));
  Result := (Ext = '.xml') or (Ext = '.sedml') or (Ext = '.sbml') or
            (Ext = '.rdf');
end;

function IsPlainTextEntry(const AName: string): Boolean;
var
  Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(AName));
  Result := (Ext = '.ant') or (Ext = '.txt') or (Ext = '.py') or
            (Ext = '.csv') or (Ext = '.md');
end;

procedure AsciiZipTextEntries(const AZipPath: string);
var
  Zip:   TZipFile;
  Names: TList<string>;
  Data:  TList<TBytes>;
  I:     Integer;
  Bytes: TBytes;
  Text:  string;
begin
  Names := TList<string>.Create;
  Data  := TList<TBytes>.Create;
  try
    { Read everything, in order, before rewriting. }
    Zip := TZipFile.Create;
    try
      Zip.Open(AZipPath, zmRead);
      for I := 0 to Zip.FileCount - 1 do
      begin
        Zip.Read(I, Bytes);
        Names.Add(Zip.FileNames[I]);
        Data.Add(Bytes);
      end;
      Zip.Close;
    finally
      Zip.Free;
    end;

    for I := 0 to Names.Count - 1 do
      if IsXmlEntry(Names[I]) or IsPlainTextEntry(Names[I]) then
      begin
        Text := TEncoding.UTF8.GetString(Data[I]);
        if IsXmlEntry(Names[I]) then
          Text := AsciiXml(Text);
        Data[I] := TEncoding.ASCII.GetBytes(AsciiOnly(Text));
      end;

    TFile.Delete(AZipPath);
    Zip := TZipFile.Create;
    try
      Zip.Open(AZipPath, zmWrite);
      for I := 0 to Names.Count - 1 do
        Zip.Add(Data[I], Names[I], zcDeflate);
      Zip.Close;
    finally
      Zip.Free;
    end;
  finally
    Data.Free;
    Names.Free;
  end;
end;

procedure CopyAsciiToClipboard(const S: string);
var
  Svc: IFMXClipboardService;
begin
  if TPlatformServices.Current.SupportsPlatformService(
       IFMXClipboardService, Svc) then
    Svc.SetClipboard(AsciiOnly(S));
end;

end.
