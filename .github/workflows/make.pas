//https://castle-engine.io/modern_pascal

program Make;
{$mode objfpc}{$H+}

uses
  Classes,
  SysUtils,
  StrUtils,
  FileUtil,
  Zipper,
  RegExpr,
  LazUTF8,
  eventlog,
  Process;

  function OutLog(const Knd: TEventType; const Msg: string): string;
  begin
    case Knd of
      etError: Result := #27'[91m%s'#27'[0m';
      etInfo:  Result := #27'[32m%s'#27'[0m';
      etDebug: Result := #27'[33m%s'#27'[0m';
    end;
    Writeln(stderr, UTF8ToConsole(Result.Format([Msg])));
  end;

  function AddPackage(const Path: string): string;
  begin
    if RunCommand('lazbuild', ['--add-package-link', Path], Result, [poStderrToOutPut]) then
      OutLog(etDebug, 'Add package:'#9 + Path)
    else
    begin
      ExitCode += 1;
      OutLog(etError, Result);
    end;
  end;

  function SelectString(const Input, Reg: string): string;
  var
    Line: string;
  begin
    Result := EmptyStr;
    with TRegExpr.Create do
    begin
      Expression := Reg;
      for Line in Input.Split(LineEnding) do
        if Exec(Line) then
		begin
		  if Result <> EmptyStr then
		    Result += LineEnding;
          Result += Line;
		end;
      Free;
    end;
  end;

  function RunTest(const Path: String): string;
  begin
    OutLog(etDebug, #9'run:'#9 + Path);
    if RunCommand(Path, ['--all', '--format=plain'], Result, [poStderrToOutPut]) then
      OutLog(etInfo, #9'success!')
    else
    begin
      ExitCode += 1;
      OutLog(etError, Result);
    end;
  end;

  // Regression tests that are not FPCUnit programs print PASS or FAIL and
  // return a nonzero exit code on failure. They use the LCL: on Linux, the
  // build runs under Xvfb. A test that hangs is stopped after a timeout.
  procedure RunRegressionTest(const Path: string);
  const
    TimeoutMs = 300000;
  var
    Test: TProcess;
    Buffer: array[0..4095] of char;
    Count: integer;
    Chunk, TestOutput: string;
    Started: QWord;
    TimedOut: boolean;
  begin
    OutLog(etDebug, #9'run:'#9 + Path);
    TestOutput := EmptyStr;
    Test := TProcess.Create(nil);
    try
      Test.Executable := Path;
      Test.CurrentDirectory := ExtractFileDir(Path);
      // The SVG compatibility test reads a legacy form given as argument
      if FileExists(Test.CurrentDirectory + DirectorySeparator + 'legacy.lfm') then
        Test.Parameters.Add('legacy.lfm');
      Test.Options := [poUsePipes, poStderrToOutPut];
      Test.Execute;
      Started := GetTickCount64;
      repeat
        Count := 0;
        if Test.Output.NumBytesAvailable > 0 then
        begin
          Count := Test.Output.Read(Buffer, SizeOf(Buffer));
          SetString(Chunk, PChar(@Buffer[0]), Count);
          TestOutput += Chunk;
        end;
        TimedOut := Test.Running and (GetTickCount64 - Started > TimeoutMs);
        if Count = 0 then
          Sleep(50);
      until TimedOut or (not Test.Running and (Test.Output.NumBytesAvailable = 0));
      if TimedOut then
      begin
        Test.Terminate(1);
        ExitCode += 1;
        OutLog(etError, TestOutput + LineEnding + 'Timeout after %d s'.Format([TimeoutMs div 1000]));
      end
      else if Test.ExitStatus <> 0 then
      begin
        ExitCode += 1;
        OutLog(etError, TestOutput + LineEnding + 'Exit code %d'.Format([Test.ExitStatus]));
      end
      else
        OutLog(etInfo, #9'success!');
    finally
      Test.Free;
    end;
  end;

  function AddDDL(const Path: String): string;
  const
    LibPath: string = '/usr/lib/';
  var
    List: array of string;
    Last: integer;
  begin
    OutLog(etDebug, #9'add:'#9 + Path);
    // Windows finds a DLL next to its host program: no installation needed
    {$IFDEF UNIX}
    List := Path.Split(DirectorySeparator);
    Last := High(List);
    if not FileExists(LibPath + List[Last]) then
      if RunCommand('sudo', ['bash', '-c', 'cp %s %s; ldconfig --verbose'.Format([Path, LibPath])], Result, [poStderrToOutPut]) then
        OutLog(etInfo, #9'success!')
      else
      begin
        ExitCode += 1;
        OutLog(etError, Result);
      end;
    {$ENDIF}
  end;

  function BuildProject(const Path: string): string;
  var
    Text: string;
  begin
    OutLog(etDebug, 'Build from:'#9 + Path);
    // Without --recursive, packages are compiled once instead of for every project
    if RunCommand('lazbuild',
      ['--build-all', '--no-write-project', Path], Result, [poStderrToOutPut]) then
    begin
      Result := SelectString(Result, 'Linking').Split(' ')[2].Replace(LineEnding, EmptyStr);
      OutLog(etInfo, #9'to:'#9 + Result);
      Text := ReadFileToString(Path.Replace('.lpi', '.lpr'));
      if Text.Contains('program') and Text.Contains('consoletestrunner') then
        RunTest(Result)
      else if Text.Contains('program') and Path.Contains(
        DirectorySeparator + 'regression' + DirectorySeparator) then
        RunRegressionTest(Result)
      else if Text.Contains('library') and Text.Contains('exports') then
        AddDDL(Result)
    end
    else
    begin
      ExitCode += 1;
      // Also show the linker output (ld may be prefixed, e.g. x86_64-linux-gnu-ld.bfd)
      OutLog(etError, SelectString(Result,
        '(Fatal|Error:|(^|[/-])ld(\.[a-z]+)?:|undefined reference|cannot find|collect2)'));
    end;
  end;

  // curl is available on Linux, macOS and Windows 10+, and does not depend on
  // finding OpenSSL libraries compatible with fphttpclient (missing on Windows)
  function DownloadFile(const Uri: string): string;
  var
    CommandOutput: string;
  begin
    Result := GetTempFileName;
    if RunCommand('curl', ['--fail', '--silent', '--show-error', '--location',
      '--output', Result, Uri], CommandOutput, [poStderrToOutPut]) then
      OutLog(etDebug, 'Download from %s to %s'.Format([Uri, Result]))
    else
      raise Exception.Create('Download from %s failed: %s'.Format([Uri, CommandOutput]));
  end;

  procedure UnZip(const ZipFile, ZipPath: string);
  begin
    with TUnZipper.Create do
    begin
      try
        FileName := ZipFile;
        OutputPath := ZipPath;
        Examine;
        UnZipAllFiles;
        OutLog(etDebug, 'Unzip from'#9 + ZipFile + #9'to'#9 + ZipPath);
        DeleteFile(ZipFile);
      finally
        Free;
      end;
    end;
  end;

  function InstallOPM(const Path: string): string;
  begin
    Result :=
      {$IFDEF MSWINDOWS}
      GetEnvironmentVariable('APPDATA') + '\.lazarus\onlinepackagemanager\packages\'
      {$ELSE}
      GetEnvironmentVariable('HOME') + '/.lazarus/onlinepackagemanager/packages/'
      {$ENDIF}
      + Path;
    if not DirectoryExists(Result) then
    begin
      if ForceDirectories(Result) then
        UnZip(DownloadFile('https://packages.lazarus-ide.org/%s.zip'.Format([Path])), Result);
    end;
  end;
  
  procedure RetrieveSubmodules;
  var CommandOutput: string;
  begin
    if FileExists('.gitmodules') then
    if RunCommand('git', ['submodule', 'update', '--init',
      '--force', '--remote'], CommandOutput, [poStderrToOutPut]) then
      OutLog(etInfo, CommandOutput)
    else
    begin
      ExitCode += 1;
      OutLog(etError, CommandOutput);
    end;
  end;

  function BuildAll(const Target: string; const Dependencies: array of string): string;
  var
    List: TStringList;
    DT: TDateTime;
  begin
    DT := Time;
	// GitHub already retrieves submodules
    List := FindAllFiles(GetCurrentDir, '*.lpk');
    try
      for Result in Dependencies do
        List.AddStrings(FindAllFiles(InstallOPM(Result), '*.lpk'));
      for Result in List do
        AddPackage(Result);
      List := FindAllFiles(Target, '*.lpi');
      List.Sort;
      for Result in List do
        if not Result.Contains('backup') and
          not Result.Contains(DirectorySeparator + 'use' + DirectorySeparator) then
          BuildProject(Result);
    finally
      List.Free;
    end;
    if not RunCommand('delp', ['-r', GetCurrentDir], Result, [poStderrToOutPut]) then
      OutLog(etError, Result);
    OutLog(etDebug, 'Duration:'#9 + FormatDateTime('hh:nn:ss', Time - DT));
  end;

begin
  try
    // OPM package names are case sensitive
    BuildAll('.', ['uEControls']);
	OutLog(etDebug,     '------------');
    case ExitCode of
      0: OutLog(etInfo, 'No Errors 😊');
      else
        OutLog(etError, 'Errors:'#9 + ExitCode.ToString);
    end;
	OutLog(etDebug,     '------------');
  except
    on E: Exception do
    begin
      // Make the CI job fail instead of reporting success
      ExitCode := 1;
      OutLog(etError, E.ClassName + #9 + E.Message);
    end;
  end;
end.
