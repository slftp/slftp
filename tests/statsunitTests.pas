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
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure ReleaseListsEverySectionOfItsTransfers;
    procedure SectionFilterOnlyListsSelectedSections;
    procedure RecentTransfersAreOrderedByTransferRecord;
  end;

implementation

uses
  SysUtils, DateUtils, mormot.core.base, mormot.db.raw.sqlite3, mormot.orm.core, mormot.rest.sqlite3,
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

initialization
  {$IFDEF FPC}
    RegisterTest('statsunit', TTestStatsRaceHistory.Suite);
  {$ELSE}
    TDUnitX.RegisterTestFixture(TTestStatsRaceHistory);
  {$ENDIF}

end.
