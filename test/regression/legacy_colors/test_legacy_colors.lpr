program test_legacy_colors;

{$mode objfpc}{$H+}

uses
  {$ifdef UNIX}cthreads,{$endif}
  Interfaces, Forms, SysUtils, umain, LegacyColorChecks;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  // Fail the automated run instead of opening a blocking exception dialog.
  Application.CaptureExceptions := False;
  Application.Initialize;
  try
    Application.CreateForm(TForm1, Form1);
    if (ParamCount = 0) or (ParamStr(1) <> '--demo') then
    begin
      try
        RunLegacyColorChecks(Form1);
      finally
        Form1.Free;
      end;
    end
    else
    begin
      Form1.PrepareCompatibilityDemo;
      Application.Run;
    end;
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.Message);
      Halt(1);
    end;
  end;
end.
