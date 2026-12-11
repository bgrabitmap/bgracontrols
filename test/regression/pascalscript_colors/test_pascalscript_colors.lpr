program test_pascalscript_colors;

{ TBGRAColor ($AARRGGBB) conversions of the BGRAPascalScript functions,
  used by the scripts and by bgra_pascalscript_library. }

{$mode objfpc}{$H+}

uses
  {$ifdef UNIX}cthreads,{$endif}
  SysUtils, BGRABitmapTypes, BGRAPascalScript,
  fpcunit, testregistry, consoletestrunner;

type
  TPascalScriptColorTest = class(TTestCase)
  private
    procedure CheckColor(AColor: TBGRAColor);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestOpaque;
    procedure TestTranslucent;
    procedure TestHighValues;
    procedure TestConversion;
  end;

procedure TPascalScriptColorTest.SetUp;
begin
  bgra_CreateWithSize(0, 4, 4);
end;

procedure TPascalScriptColorTest.TearDown;
begin
  bgra_Destroy(0);
end;

procedure TPascalScriptColorTest.CheckColor(AColor: TBGRAColor);
var
  p: TBGRAPixel;
  s: string;
begin
  s := IntToHex(AColor, 8);
  bgra_SetPixel(0, 1, 2, AColor);
  AssertEquals('SetPixel/GetPixel ' + s, IntToHex(AColor, 8), IntToHex(bgra_GetPixel(0, 1, 2), 8));
  p := BitmapArray[0].GetPixel(1, 2);
  AssertEquals('red of ' + s, getRed(AColor), p.red);
  AssertEquals('green of ' + s, getGreen(AColor), p.green);
  AssertEquals('blue of ' + s, getBlue(AColor), p.blue);
  AssertEquals('alpha of ' + s, getAlpha(AColor), p.alpha);
  bgra_Fill(0, AColor);
  AssertEquals('Fill/GetPixel ' + s, IntToHex(AColor, 8), IntToHex(bgra_GetPixel(0, 3, 3), 8));
end;

procedure TPascalScriptColorTest.TestOpaque;
begin
  CheckColor(rgb($10, $20, $30));
end;

procedure TPascalScriptColorTest.TestTranslucent;
begin
  CheckColor(rgba($10, $20, $30, $7F));
end;

procedure TPascalScriptColorTest.TestHighValues;
begin
  // Above $7FFFFFFF: must not go through TColor (range check error)
  CheckColor(rgba($FF, $00, $80, $FF));
end;

procedure TPascalScriptColorTest.TestConversion;
var
  p: TBGRAPixel;
begin
  p := BGRAColorToBGRAPixel(rgba($10, $20, $30, $40));
  AssertEquals('red', $10, p.red);
  AssertEquals('green', $20, p.green);
  AssertEquals('blue', $30, p.blue);
  AssertEquals('alpha', $40, p.alpha);
end;

begin
  RegisterTest(TPascalScriptColorTest);
  with TTestRunner.Create(nil) do
  try
    Initialize;
    Run;
  finally
    Free;
  end;
end.
