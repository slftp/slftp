unit statsunitTests;

interface

uses
  {$IFDEF FPC}
    fpcunit, testregistry;
  {$ELSE}
    DUnitX.TestFramework, DUnitX.DUnitCompatibility;
  {$ENDIF}

type
  TTestStatsRaceHistory = class(TTestCase)
  private
    fDbFile: String;
    { Fills a fresh stats database with a release raced into two sections }
    procedure CreateFixture;
    procedure DeleteDbFiles;
    { polls the race statistics of the source site until the writer thread stored aWanted }
    function WaitForRaceStats(const aWanted: String): String;
    { polls today's slow kick statistics until the writer thread stored aWanted }
    function WaitForSlowKickStats(const aWanted: String): String;
    { closes the stats database, runs aSql on it and opens it again }
    procedure ExecuteOnClosedDb(const aSql: String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure ReleaseListsEverySectionOfItsTransfers;
    procedure SectionFilterOnlyListsSelectedSections;
    procedure RecentTransfersAreOrderedByTransferRecord;
    procedure ReleaseListIsLimitedByPeriodButCountsTheWholeRelease;
    procedure ProcessedTransferKeepsItsSpeed;
    procedure FxpResultsAreCountedPerRoute;
    procedure DatabaseWithoutSpeedColumnIsUpgraded;
    procedure ReleaseTransfersCanBePagedBeyondFivePages;
    procedure SlowKickDayViewStartsAtLocalMidnight;
    procedure RemovingASiteRemovesItsFailedTransfers;
  end;

implementation

uses
  SysUtils, DateUtils, mormot.core.base, mormot.core.unicode, mormot.db.raw.sqlite3, mormot.orm.core, mormot.rest.sqlite3,
  configunit, dbhandler, globals, statsunit;

const
  CONFIG_SECTION = 'stats';
  DB_NAME = 'statsunitTests.db';
  RELEASE_MULTI = 'Example.Multi.Section-GRP';
  RELEASE_OTHER = 'Other.Release-GRP';

{ returns the string value of the first occurrence of aKey in a flat JSON text, empty if there is none }
function JsonString(const aJson, aKey: String): String;
var
  fPos, fEnd: Integer;
begin
  Result := '';
  fPos := Pos('"' + aKey + '":"', aJson);
  if fPos = 0 then
    Exit;
  fPos := fPos + Length(aKey) + 4;
  fEnd := fPos;
  while (fEnd <= Length(aJson)) and (aJson[fEnd] <> '"') do
    Inc(fEnd);
  Result := Copy(aJson, fPos, fEnd - fPos);
end;

function AddFile(const aDb: TSQLRestClientDB; const aRelease, aFileName: RawUTF8; const aSize: Int64;
  const aTime: TDateTime): Int64;
var
  fFile: TSQLFileInfoRecord;
begin
  fFile := TSQLFileInfoRecord.Create;
  try
    fFile.ReleaseName := aRelease;
    fFile.FileName := aFileName;
    fFile.FileSize := aSize;
    fFile.TimeStamp := aTime;
    Result := aDb.Add(fFile, True);
  finally
    fFile.Free;
  end;
  if Result <= 0 then
    raise Exception.Create('could not add file info');
end;

procedure AddTransfer(const aDb: TSQLRestClientDB; const aFileId: Int64; const aDstSite, aSection: Integer);
var
  fStats: TSQLStatsRecord;
begin
  fStats := TSQLStatsRecord.Create;
  try
    fStats.SrcSiteRec := TSQLSitesRecord(1);
    fStats.DstSiteRec := TSQLSitesRecord(PtrInt(aDstSite));
    fStats.SectionRec := TSQLSectionRecord(PtrInt(aSection));
    fStats.FileInfoRec := TSQLFileInfoRecord(PtrInt(aFileId));
    if aDb.Add(fStats, True) <= 0 then
      raise Exception.Create('could not add transfer');
  finally
    fStats.Free;
  end;
end;

{ TTestStatsRaceHistory }

procedure TTestStatsRaceHistory.DeleteDbFiles;
var
  fBase: String;
begin
  fBase := ExtractFilePath(ParamStr(0)) + DATABASEFOLDERNAME + PathDelim + DB_NAME;
  DeleteFile(fBase);
  DeleteFile(fBase + '-wal');
  DeleteFile(fBase + '-shm');
end;

procedure TTestStatsRaceHistory.CreateFixture;
var
  fModel: TSQLModel;
  fDb: TSQLRestClientDB;
  fOld, fNew, fRecent: Int64;
begin
  fModel := TSQLModel.Create([TSQLStatsRecord, TSQLSitesRecord, TSQLSectionRecord, TSQLFileInfoRecord]);
  try
    fDb := CreateORMSQLite3DB(fModel, DB_NAME, '');
    try
      fDb.DB.Execute('INSERT INTO SitesRecord (ID,Name) VALUES (1,''SRC''),(2,''DSTA''),(3,''DSTB'')');
      fDb.DB.Execute('INSERT INTO SectionRecord (ID,Section) VALUES (1,''TV''),(2,''MOVIES'')');

      // the release was first seen in the past and raced into TV (DSTA) and MOVIES (DSTB)
      fOld := AddFile(fDb, RELEASE_MULTI, 'one.rar', 1000, UnixToDateTime(1700000000, False));
      AddTransfer(fDb, fOld, 2, 1);
      AddTransfer(fDb, fOld, 3, 2);
      fNew := AddFile(fDb, RELEASE_MULTI, 'two.rar', 50, UnixToDateTime(1700000200, False));
      AddTransfer(fDb, fNew, 2, 1);
      fRecent := AddFile(fDb, RELEASE_OTHER, 'misc.rar', 7, UnixToDateTime(1700000300, False));
      AddTransfer(fDb, fRecent, 2, 1);
      // the newest transfer record belongs to the oldest file
      AddTransfer(fDb, fOld, 2, 2);
    finally
      fDb.Free;
    end;
  finally
    fModel.Free;
  end;
end;

procedure TTestStatsRaceHistory.SetUp;
begin
  fDbFile := DB_NAME;
  DeleteDbFiles;
  CreateFixture;
  config.WriteString(CONFIG_SECTION, 'database', fDbFile);
  statsInit;
  CheckTrue(IsStatsDatabaseActive, 'stats database must be active');
end;

procedure TTestStatsRaceHistory.TearDown;
begin
  statsUninit;
  config.DeleteKey(CONFIG_SECTION, 'database');
  DeleteDbFiles;
end;

procedure TTestStatsRaceHistory.ReleaseListsEverySectionOfItsTransfers;
var
  fJson, fSections: String;
begin
  fJson := String(StatsGetRaceReleasesJson(1, 1, 0, RELEASE_MULTI, ''));

  CheckEquals(RELEASE_MULTI, JsonString(fJson, 'Release'));
  fSections := JsonString(fJson, 'Section');
  CheckTrue(Pos('TV', fSections) > 0, 'TV missing in "' + fSections + '"');
  CheckTrue(Pos('MOVIES', fSections) > 0, 'MOVIES missing in "' + fSections + '"');
  CheckTrue(Pos('"TransferCount":4', fJson) > 0, 'all four transfers must be counted: ' + fJson);
end;

procedure TTestStatsRaceHistory.SectionFilterOnlyListsSelectedSections;
var
  fJson: String;
begin
  fJson := String(StatsGetRaceReleasesJson(1, 1, 0, RELEASE_MULTI, 'MOVIES'));

  CheckEquals('MOVIES', JsonString(fJson, 'Section'));
  CheckTrue(Pos('"TransferCount":2', fJson) > 0, 'only the MOVIES transfers must be counted: ' + fJson);
end;

procedure TTestStatsRaceHistory.RecentTransfersAreOrderedByTransferRecord;
var
  fJson: String;
begin
  fJson := String(StatsGetRecentRacesJson(1, 1, 0));

  // ordering by the file's first capture time would return misc.rar here
  CheckEquals('one.rar', JsonString(fJson, 'FileName'));
  CheckEquals(RELEASE_MULTI, JsonString(fJson, 'Release'));
end;

function TTestStatsRaceHistory.WaitForRaceStats(const aWanted: String): String;
var
  i: Integer;
begin
  Result := '';
  // the writer thread stores queued entries once a second
  for i := 1 to 100 do
  begin
    Result := String(StatsGetRaceStatsJson('SRC', 'DAY', True));
    if Pos(aWanted, Result) > 0 then
      Exit;
    Sleep(100);
  end;
end;

function TTestStatsRaceHistory.WaitForSlowKickStats(const aWanted: String): String;
var
  i: Integer;
begin
  Result := '';
  for i := 1 to 100 do
  begin
    Result := String(StatsGetSlowKickStatsJson('*', 'DAY'));
    if Pos(aWanted, Result) > 0 then
      Exit;
    Sleep(100);
  end;
end;

procedure TTestStatsRaceHistory.ExecuteOnClosedDb(const aSql: String);
var
  fDb: TSqlDataBase;
begin
  statsUninit;
  fDb := TSqlDataBase.Create(ExtractFilePath(ParamStr(0)) + DATABASEFOLDERNAME + PathDelim + DB_NAME);
  try
    fDb.Execute(StringToUTF8(aSql));
  finally
    fDb.Free;
  end;
  statsInit;
end;

procedure TTestStatsRaceHistory.ReleaseListIsLimitedByPeriodButCountsTheWholeRelease;
var
  fJson: String;
begin
  // only one file of the release is newer than the start of the period
  fJson := String(StatsGetRaceReleasesJson(1, 10, 1700000100, RELEASE_MULTI, ''));
  CheckTrue(Pos('"TransferCount":4', fJson) > 0, 'the whole release must be counted: ' + fJson);

  fJson := String(StatsGetRaceReleasesJson(1, 10, 1700000250, '', ''));
  CheckEquals(0, Pos(RELEASE_MULTI, fJson), 'release without a file in the period: ' + fJson);
  CheckTrue(Pos(RELEASE_OTHER, fJson) > 0, 'release with a file in the period: ' + fJson);
end;

procedure TTestStatsRaceHistory.ProcessedTransferKeepsItsSpeed;
var
  fJson: String;
begin
  statsProcessRace('SRC', 'DSTA', 'TV', 'Fresh.Release-GRP', 'fresh.rar', 5000000, 2048);

  fJson := WaitForRaceStats('"outAvgSpeedKBs":2048');
  CheckTrue(Pos('"outAvgSpeedKBs":2048', fJson) > 0, 'average speed missing: ' + fJson);
  CheckTrue(Pos('"outPeakKBs":2048', fJson) > 0, 'peak speed missing: ' + fJson);

  fJson := String(StatsGetRaceReleasesJson(1, 1, 0, 'Fresh.Release-GRP', ''));
  CheckTrue(Pos('"AvgSpeedKBs":2048', fJson) > 0, 'release speed missing: ' + fJson);
end;

procedure TTestStatsRaceHistory.FxpResultsAreCountedPerRoute;
var
  i: Integer;
  fJson: String;
begin
  statsRecordFxpOutcome('SRC', 'DSTA', foSuccess);
  statsRecordFxpOutcome('SRC', 'DSTA', foSlowKick);
  statsRecordFxpOutcome('SRC', 'DSTA', foFailed);

  fJson := '';
  for i := 1 to 100 do
  begin
    fJson := String(StatsGetSlowKickStatsJson('*', 'DAY'));
    if Pos('"attempts":3', fJson) > 0 then
      Break;
    Sleep(100);
  end;

  CheckTrue(Pos('"attempts":3', fJson) > 0, 'three attempts expected: ' + fJson);
  CheckTrue(Pos('"successful":1', fJson) > 0, 'one success expected: ' + fJson);
  CheckTrue(Pos('"otherFailures":1', fJson) > 0, 'one other failure expected: ' + fJson);
  CheckTrue(Pos('"count":1', fJson) > 0, 'one slow kick expected: ' + fJson);
end;

procedure TTestStatsRaceHistory.DatabaseWithoutSpeedColumnIsUpgraded;
var
  fDb: TSqlDataBase;
  fJson: String;
begin
  statsUninit;
  fDb := TSqlDataBase.Create(ExtractFilePath(ParamStr(0)) + DATABASEFOLDERNAME + PathDelim + DB_NAME);
  try
    fDb.Execute('ALTER TABLE StatsRecord DROP COLUMN SpeedKBs');
  finally
    fDb.Free;
  end;
  statsInit;

  // the old transfers have no speed, new ones are stored with it
  fJson := String(StatsGetRaceReleaseDetailsJson(RELEASE_MULTI, 1, 10, '', '', ''));
  CheckTrue(Pos('"SpeedKBs":0', fJson) > 0, 'old transfers must be readable: ' + fJson);
  statsProcessRace('SRC', 'DSTA', 'TV', 'Fresh.Release-GRP', 'fresh.rar', 5000000, 1024);
  fJson := WaitForRaceStats('"outAvgSpeedKBs":1024');
  CheckTrue(Pos('"outAvgSpeedKBs":1024', fJson) > 0, 'speed missing after the upgrade: ' + fJson);
end;

procedure TTestStatsRaceHistory.ReleaseTransfersCanBePagedBeyondFivePages;
begin
  // the fixture has four transfers of the release, three more make seven
  ExecuteOnClosedDb('INSERT INTO StatsRecord (SrcSiteRec, DstSiteRec, SectionRec, FileInfoRec, SpeedKBs)' +
    ' SELECT SrcSiteRec, DstSiteRec, SectionRec, FileInfoRec, SpeedKBs FROM StatsRecord WHERE ID IN (1, 2, 3)');

  CheckTrue(Pos('"FileName"', String(StatsGetReleaseRacesJson(RELEASE_MULTI, 7, 1, 0))) > 0, 'seventh transfer missing');
  CheckEquals(0, Pos('"FileName"', String(StatsGetReleaseRacesJson(RELEASE_MULTI, 8, 1, 0))), 'there is no eighth transfer');
end;

procedure TTestStatsRaceHistory.SlowKickDayViewStartsAtLocalMidnight;
var
  fJson: String;

  function Insert(const aTarget: String; const aTime: TDateTime): String;
  begin
    Result := 'INSERT INTO SlowKickRecord (SourceSite, TargetSite, TimeStamp, Outcome) VALUES (''SRC'', ''' +
      aTarget + ''', ''' + FormatDateTime('yyyy-mm-dd"T"hh:nn:ss', aTime) + ''', 2)';
  end;

begin
  ExecuteOnClosedDb(Insert('YESTERDAY', Date - 1 + EncodeTime(23, 59, 0, 0)));
  ExecuteOnClosedDb(Insert('TODAY', Date + EncodeTime(0, 0, 1, 0)));

  fJson := String(StatsGetSlowKickStatsJson('*', 'DAY'));
  CheckTrue(Pos('TODAY', fJson) > 0, 'kick of today missing: ' + fJson);
  CheckEquals(0, Pos('YESTERDAY', fJson), 'kick of yesterday must not be listed: ' + fJson);
end;

procedure TTestStatsRaceHistory.RemovingASiteRemovesItsFailedTransfers;
var
  fJson: String;
begin
  // GHOST never had a successful transfer, so it has no row in the site table
  statsRecordFxpOutcome('SRC', 'GHOST', foSlowKick);
  CheckTrue(Pos('GHOST', WaitForSlowKickStats('GHOST')) > 0, 'the kick was not stored');

  RemoveStats('ghost');

  fJson := String(StatsGetSlowKickStatsJson('*', 'DAY'));
  CheckEquals(0, Pos('GHOST', fJson), 'removed site is still listed: ' + fJson);
end;

initialization
  {$IFDEF FPC}
    RegisterTest('statsunit', TTestStatsRaceHistory.Suite);
  {$ELSE}
    TDUnitX.RegisterTestFixture(TTestStatsRaceHistory);
  {$ENDIF}

end.
