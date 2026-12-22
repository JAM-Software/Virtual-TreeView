program Tests;

{$IFNDEF TESTINSIGHT}
{$APPTYPE CONSOLE}
{$ENDIF}{$STRONGLINKTYPES ON}
uses
  System.SysUtils,
  {$IFDEF TESTINSIGHT}
  TestInsight.DUnitX,
  {$ENDIF }
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  DUnitX.TestFramework,
  VirtualTreeTests in 'VirtualTreeTests.pas',
  VirtualStringTreeTests in 'VirtualStringTreeTests.pas',
  VTWorkerThreadIssue1001Tests in 'VTWorkerThreadIssue1001Tests.pas',
  VTOnEditCancelledTests in 'VTOnEditCancelledTests.pas',
  VTOnDrawTextTests in 'VTOnDrawTextTests.pas',
  VTFocusChangedIssue1379Tests in 'VTFocusChangedIssue1379Tests.pas',
  VTHeaderHintIssue728Tests in 'VTHeaderHintIssue728Tests.pas',
  VTFocusRectIssue765Tests in 'VTFocusRectIssue765Tests.pas',
  VTPaintTreeIssue1074Tests in 'VTPaintTreeIssue1074Tests.pas',
  VTBandsIssue1091Tests in 'VTBandsIssue1091Tests.pas',
  VTFixedColumnDragIssue1377Tests in 'VTFixedColumnDragIssue1377Tests.pas',
  VTScaleNodeHeightsIssue1408Tests in 'VTScaleNodeHeightsIssue1408Tests.pas',
  VTScrollRangeIssue983Tests in 'VTScrollRangeIssue983Tests.pas',
  VTHeaderBackgroundTests in 'VTHeaderBackgroundTests.pas',
  VTCellSelectionTests in 'VTCellSelectionTests.pas',
  VTCellSelectionIssue1400Tests in 'VTCellSelectionIssue1400Tests.pas',
  VTSelectedCountIssue1197Tests in 'VTSelectedCountIssue1197Tests.pas',
  VTPaintToIssue632Tests in 'VTPaintToIssue632Tests.pas',
  VTToggleNodeIssue1415Tests in 'VTToggleNodeIssue1415Tests.pas',
  VTClipboardInUseTests in 'VTClipboardInUseTests.pas',
  VTDefaultNodeHeightIssue1375Tests in 'VTDefaultNodeHeightIssue1375Tests.pas',
  VTButtonImagesIssue1082Tests in 'VTButtonImagesIssue1082Tests.pas',
  VTCheckImagesIssue1082Tests in 'VTCheckImagesIssue1082Tests.pas',
  VTSortGlyphAboveCaptionIssue1242Tests in 'VTSortGlyphAboveCaptionIssue1242Tests.pas',
  VTTestForm in 'VTTestForm.pas',
  VirtualTrees.MouseUtils in 'VirtualTrees.MouseUtils.pas',
  VTCellSelectionTests.VisibilityForm in 'VTCellSelectionTests.VisibilityForm.pas' {VisibilityForm},
  VTCellSelectionTests.VTSelectionTestForm in 'VTCellSelectionTests.VTSelectionTestForm.pas' {SelectionTestForm};

var
  runner : ITestRunner;
  results : IRunResults;
  logger : ITestLogger;
  nunitLogger : ITestLogger;
begin
{$IFDEF TESTINSIGHT}
  TestInsight.DUnitX.RunRegisteredTests;
  exit;
{$ENDIF}
  try
    TDUnitX.Options.ExitBehavior := TDUnitXExitBehavior.Pause;
    //Check command line options, will exit if invalid
    TDUnitX.CheckCommandLine;
    //Create the test runner
    runner := TDUnitX.CreateRunner;
    //Tell the runner to use RTTI to find Fixtures
    runner.UseRTTI := True;
    //tell the runner how we will log things
    //Log to the console window
    logger := TDUnitXConsoleLogger.Create(true);
    runner.AddLogger(logger);
    //Generate an NUnit compatible XML File
    nunitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
    runner.AddLogger(nunitLogger);
    runner.FailsOnNoAsserts := False; //When true, Assertions must be made during tests;

    //Run tests
    results := runner.Execute;
    if not results.AllPassed then
      System.ExitCode := EXIT_ERRORS;

    {$IFNDEF CI}
    //We don't want this happening when running under CI.
    if TDUnitX.Options.ExitBehavior = TDUnitXExitBehavior.Pause then
    begin
      System.Write('Done.. press <Enter> key to quit.');
      System.Readln;
    end;
    {$ENDIF}
  except
    on E: Exception do
      System.Writeln(E.ClassName, ': ', E.Message);
  end;
end.
