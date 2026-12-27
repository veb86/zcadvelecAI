{
*****************************************************************************
*                                                                           *
*  This file is part of the ZCAD                                            *
*                                                                           *
*  See the file COPYING.txt, included in this distribution,                 *
*  for details about the copyright.                                         *
*                                                                           *
*  This program is distributed in the hope that it will be useful,          *
*  but WITHOUT ANY WARRANTY; without even the implied warranty of           *
*  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.                     *
*                                                                           *
*****************************************************************************
}
{
@author(Andrey Zubarev <zamtmn@yandex.ru>) 
}
{$MODE OBJFPC}{$H+}
unit uzeRasterizer;
{$INCLUDE zengineconfig.inc}
interface
uses
  uzegeometrytypes,
  uzedrawingsimple,uzgldrawcontext,uzgldrawergeneral2d,uzgldrawerabstract,
  uzeroot,
  uzegeometry,uzeconsts,
  uzeiopalette,uzepalette,uzcutils,
  uzbLogIntf,Graphics,Classes,Math,SysUtils,
  uzgldrawercanvas,uzeTypes;
type
  TRasterizeColor=(PC_Color,PC_Grayscale,PC_Monochrome);
  PTRasterizeParams=^TRasterizeParams;
  TRasterizeParams=record
    FitToPage:Boolean;
    Center:Boolean;
    Scale:Double;
    Palette:TRasterizeColor;
  end;
procedure rasterize(cdwg:PTSimpleDrawing;pw,ph:integer;point1,point2:TzePoint3d;
  PrintParam:TRasterizeParams;Canvas:TCanvas;PrinterDrawer:TZGLGeneral2DDrawer;
  UnitsPerMM:Double=1);
implementation
procedure rasterize(cdwg:PTSimpleDrawing;pw,ph:integer;point1,point2:TzePoint3d;
  PrintParam:TRasterizeParams;Canvas:TCanvas;PrinterDrawer:TZGLGeneral2DDrawer;
  UnitsPerMM:Double);
 var
  dx,dy,scale:Double;
  tmatrix,_clip:TzeTypedMatrix4d;
  _frustum:TzeFrustum;
  DC:TDrawContext;

  modelMatrix:TzeTypedMatrix4d;
  projMatrix:TzeTypedMatrix4d;
  viewport:TzeVector4i;
  pd1,pd2:TzePoint2d;

  Actlt:TVisActuality;
begin

  dx:=point2.x-point1.x;
  if dx=0 then
              dx:=1;
  dy:=point2.y-point1.y;
  if dy=0 then
              dy:=1;

  // Scale задаёт миллиметры бумаги на единицу модели (0.01 для 1:100).
  if PrintParam.FitToPage then
    scale:=Min(pw/dx,ph/dy)
  else
    scale:=PrintParam.Scale*UnitsPerMM;
  if (scale<=0) or IsNan(scale) or IsInfinite(scale) then
    raise Exception.Create('Invalid print scale');

  modelMatrix:=cOneMatrix;
  projMatrix:=cOneMatrix;
  projMatrix:=Ortho(-dx/2,dx/2,-dy/2,dy/2,-1,1,@projMatrix);
  projMatrix:=MatrixMultiply(projMatrix,CreateTranslationMatrix(
    TzeVector3d.Make(-(point1.x+point2.x)/dx,-(point1.y+point2.y)/dy,0)));
  projMatrix:=MatrixMultiply(projMatrix,CreateScaleMatrix(
    TzeVector3d.Make(dx*scale/pw,dy*scale/ph,1)));

  tmatrix:=cdwg^.GetPCamera^.projMatrix;
  if PrintParam.Palette<>PC_Color then
  case PrintParam.Palette of
    PC_Monochrome:PushAndSetNewPalette(MonochromePalette);
    PC_Grayscale: begin
                    zDebugLn('{WH}Print: Grayscale palette not yet implemented, use monochrome palette');
                    PushAndSetNewPalette(grayscalepalette);
                  end;
    PC_Color:     ;//заглушка
  end;

  try
    cdwg^.GetPCamera^.NextPosition;
    inc(cdwg^.GetPCamera^.DRAWCOUNT);
    cdwg^.GetPCamera^.getfrustum(@cdwg^.GetPCamera^.modelMatrix,@cdwg^.GetPCamera^.projMatrix,cdwg^.GetPCamera^.clip,cdwg^.GetPCamera^.frustum);
    cdwg^.wa.param.firstdraw := TRUE;
    dc:=cdwg^.CreateDrawingRC(true);
    dc.DrawMode:=true;
    dc.MaxDetail:=true;
    dc.drawer:=PrinterDrawer;
    dc.DrawingContext.ForeGroundColorIndex:=uzeconsts.ClBlack;
    viewport.v[0]:=0;
    viewport.v[1]:=0;
    viewport.v[2]:=pw;
    viewport.v[3]:=ph;
    dc.DrawingContext.matrixs.pmodelMatrix:=@modelMatrix;
    dc.DrawingContext.matrixs.pprojMatrix:=@projMatrix;
    dc.DrawingContext.matrixs.pviewport:=@viewport;
    dc.drawer.startrender(TRM_ModelSpace,dc.DrawingContext.matrixs);
    PrinterDrawer.canvas:=Canvas;
    PrinterDrawer.WorkAreaResize(Rect(0,0,pw,ph));
    _clip:=MatrixMultiply(modelMatrix,projMatrix);
    _frustum:=calcfrustum(@_clip);
    Actlt.InfrustumActualy:=cdwg^.GetPCamera^.POSCOUNT;
    Actlt.VisibleActualy:=cdwg^.GetPCamera^.VISCOUNT;
    cdwg^.GetCurrentROOT^.CalcVisibleByTree(_frustum,Actlt,cdwg^.GetCurrentROOT^.ObjArray.ObjTree,cdwg^.GetPCamera^.Counters,@cdwg^.myGluProject2,cdwg^.GetPCamera^.prop.zoom,0);
    DoFormat(cdwg^.GetCurrentROOT^,cdwg^.GetCurrentROOT^.ObjArray,
      cdwg^.GetCurrentROOT^.ObjToConnectedArray,cdwg^,DC,0,[]);
    pd1:=PrinterDrawer.ProjectPoint3DInModelSpace(point1,dc.DrawingContext.matrixs);
    pd2:=PrinterDrawer.ProjectPoint3DInModelSpace(point2,dc.DrawingContext.matrixs);
    PrinterDrawer.SetPrintClip(Rect(Round(pd1.x),Round(pd2.y),Round(pd2.x),Round(pd1.y)));
    cdwg^.wa.treerender(cdwg^.GetCurrentROOT^.ObjArray.ObjTree,0,{0}dc);
    inc(cdwg^.GetPCamera^.DRAWCOUNT);
  finally
    cdwg^.GetPCamera^.projMatrix:=tmatrix;
    if PrintParam.Palette<>PC_Color then
      PopPalette;
  end;
  zcRedrawCurrentDrawing;
end;

begin
end.
