unit uzvpdfexport_backend;

{$mode objfpc}{$H+}

interface

uses Classes, fppdf, fpttf, uzvpdfexport_common;

function RegisterTTF(Doc: TPDFDocument; Fonts: TStringList; const Path: string): Integer;
function WidthInEm(Font: TFPFontCacheItem; const Content: UTF8String): Double;

procedure SaveLabels(const Items: TPDFLabels; const Path: string; Log: TPDFLog);

implementation

uses SysUtils, Math;

const
  PointsPerMM = 72 / 25.4;
  Margin = 10;
  UsableWidth = 210 - 2 * Margin;

// Храним один ресурс на файл, различая совпадающие PostScript-имена.
function RegisterTTF(Doc: TPDFDocument; Fonts: TStringList; const Path: string): Integer;
var
  Item: TFPFontCacheItem;
  Name: string;
begin
  Result := Fonts.IndexOf(Path);
  if Result >= 0 then Exit;
  if not FileExists(Path) then
    raise Exception.Create('Не найден файл TTF: ' + Path);
  Item := TFPFontCacheItem.Create(Path);
  Result := Fonts.AddObject(Path, Item);
  Name := Item.PostScriptName;
  if Name = '' then Name := 'ZCADFont';
  while Doc.Fonts.FindFont(Name) >= 0 do
    Name := Name + '-' + IntToStr(Result);
  if Doc.AddFont(ExpandFileName(Path), Name) <> Result then
    raise Exception.Create('Ошибка регистрации TTF: ' + Path);
end;

procedure CheckGlyphs(Font: TFPFontCacheItem; const Content: UTF8String; Log: TPDFLog);
var
  Ch: WideChar;
begin
  for Ch in UTF8Decode(Content) do begin
    if Ord(Ch) >= Length(Font.FontData.Chars) then
      raise Exception.CreateFmt('%s: символ U+%.4x вне таблицы TTF',
        [Font.FileName, Ord(Ch)]);
    if Font.FontData.GetGlyphIndex(Ord(Ch)) = 0 then
      Log(Format('%s: отсутствует глиф U+%.4x', [Font.FileName, Ord(Ch)]));
  end;
end;

function WidthInEm(Font: TFPFontCacheItem; const Content: UTF8String): Double;
begin
  Result := Font.TextWidth(Content, 0) / Font.FontData.Head.UnitsPerEm;
end;

procedure Render(Doc: TPDFDocument; Fonts: TStringList; const Items: TPDFLabels;
  Log: TPDFLog);
var
  Page: TPDFPage;
  Font: TFPFontCacheItem;
  IDs: array of Integer;
  I, ID, ControlSize: Integer;
  XMin, XMax, YMin, YMax, Scale, W, RowHeight, Bottom: Double;
begin
  Doc.Options := [poCompressFonts];
  Doc.DefaultPaperType := ptA4;
  Doc.DefaultUnitOfMeasure := uomMillimeters;
  Doc.StartDocument;
  Page := Doc.Pages.AddPage;
  Doc.Sections.AddSection.AddPage(Page);

  SetLength(IDs, Length(Items));
  XMin := Items[0].X;
  XMax := XMin;
  YMin := Items[0].Y;
  YMax := YMin;
  for I := 0 to High(Items) do with Items[I] do begin
    ID := Fonts.IndexOf(FontPath);
    if ID < 0 then begin
      Log(FontName + ' — ' + FontPath);
      ID := RegisterTTF(Doc, Fonts, FontPath);
      Font := TFPFontCacheItem(Fonts.Objects[ID]);
      CheckGlyphs(Font, ControlText, Log);
    end else
      Font := TFPFontCacheItem(Fonts.Objects[ID]);
    IDs[I] := ID;
    CheckGlyphs(Font, Content, Log);
    // Учитываем также длину базовой линии без коэффициента ширины ZCAD.
    W := Height * WidthInEm(Font, Content);
    XMin := Min(XMin, Min(MinX, X + Min(0.0, W * Cos(Angle)) - Height));
    XMax := Max(XMax, Max(MaxX, X + Max(0.0, W * Cos(Angle)) + Height));
    YMin := Min(YMin, Min(MinY, Y + Min(0.0, W * Sin(Angle)) - Height));
    YMax := Max(YMax, Max(MaxY, Y + Max(0.0, W * Sin(Angle)) + Height));
  end;

  // Внизу по одной контрольной строке на каждый файл шрифта.
  RowHeight := Min(7.0, 100.0 / Fonts.Count);
  for ID := 0 to Fonts.Count - 1 do begin
    Font := TFPFontCacheItem(Fonts.Objects[ID]);
    ControlSize := Floor(PointsPerMM * Min(RowHeight * 0.6,
      UsableWidth / Max(1.0, WidthInEm(Font, ControlText))));
    Page.SetFont(ID, Max(1, ControlSize));
    Page.WriteText(Margin, Margin + ID * RowHeight, ControlText);
  end;
  Bottom := Margin + Fonts.Count * RowHeight;
  Scale := Min(UsableWidth / (XMax - XMin), (297 - Margin - Bottom) / (YMax - YMin));
  for I := 0 to High(Items) do with Items[I] do begin
    Page.SetFont(IDs[I], Max(1, Round(Height * Scale * PointsPerMM)));
    Page.WriteText(Margin + (X - XMin) * Scale, Bottom + (Y - YMin) * Scale,
      Content, RadToDeg(Angle));
  end;
end;

procedure SaveLabels(const Items: TPDFLabels; const Path: string; Log: TPDFLog);
var
  Doc: TPDFDocument;
  Fonts: TStringList;
begin
  if Length(Items) = 0 then
    raise Exception.Create('Нет надписей TTF');
  Doc := TPDFDocument.Create(nil);
  try
    Fonts := TStringList.Create;
    try
      Fonts.OwnsObjects := True;
      Fonts.CaseSensitive := True;
      Render(Doc, Fonts, Items, Log);
      Doc.SaveToFile(Path);
    finally
      Fonts.Free;
    end;
  finally
    Doc.Free;
  end;
end;

end.
