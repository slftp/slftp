unit statsunit;

interface

uses
  Classes, mormot.orm.core, mormot.core.base, mormot.orm.base;

type
  TSQLSitesRecord = class(TOrmNoCase)
  private
    FName: RawUTF8; //< sitename
  published
    property Name: RawUTF8 read FName write FName stored AS_UNIQUE;
  end;

  TSQLSectionRecord = class(TOrmNoCase)
  private
    FSection: RawUTF8; //< sectionname
  published
    property Section: RawUTF8 read FSection write FSection stored AS_UNIQUE;
  end;

  TSQLFileInfoRecord = class(TOrmNoCase)
  private
    FReleaseName: RawUTF8; //< releasename
    FFileName: RawUTF8; //< filename
    FFileSize: Int64; //< filesize
    FTimeStamp: TDateTime; //< creation time of the entry
  published
    property ReleaseName: RawUTF8 read FReleaseName write FReleaseName;
    property FileName: RawUTF8 read FFileName write FFileName;
    property FileSize: Int64 read FFileSize write FFileSize;
    property TimeStamp: TDateTime read FTimeStamp write FTimeStamp;
  end;

  TSQLStatsRecord = class(TOrm)
  private
    FSrcSite: TSQLSitesRecord; //< reference to source sitename
    FDstSite: TSQLSitesRecord; //< reference to destination sitename
    FSection: TSQLSectionRecord; //< reference to sectionname
    FFileInfo: TSQLFileInfoRecord; //< reference to file infos
    FSpeedKBs: Int64; //< transfer speed in KB/s (0 = unknown, e.g. rows written by older versions)
  published
    property SrcSiteRec: TSQLSitesRecord read FSrcSite write FSrcSite;
    property DstSiteRec: TSQLSitesRecord read FDstSite write FDstSite;
    property SectionRec: TSQLSectionRecord read FSection write FSection;
    property FileInfoRec: TSQLFileInfoRecord read FFileInfo write FFileInfo;
    property SpeedKBs: Int64 read FSpeedKBs write FSpeedKBs;
  end;

  { Used to store race stat info of a transfer for later saving into the DB }
  TStatRaceRecord = record
     FSrcSite, FDstSite, FSection, FRls, FFilename: String;
     FFilesize: Int64;
     FSpeedKBs: Int64; //< transfer speed in KB/s (0 = unknown)
   end;

  { Result of one FXP attempt, used for the slow kick statistics }
  TFxpOutcome = (foLegacyKick, foSuccess, foSlowKick, foFailed);

  { Consumes the race stats queue and writes the stats into the DB }
  TWriteStatsToDBThread = class(TThread)
  public
    constructor Create;
    procedure Execute; override;
    destructor Destroy; override;
  end;

{ Just a helper function to initialize @link(ORMStatsDB) }
procedure statsInit;

{ Just a helper function to free @link(ORMStatsDB) }
procedure statsUninit;

{ Checks if stats database client/server is active
  @returns(@true if @link(ORMStatsDB) is not nil, @false otherwise.) }
function IsStatsDatabaseActive: Boolean;

{ Queue the raced file and appropriate infos to be added into database
  @param(aSrcSite source sitename)
  @param(aDstSite destination sitename)
  @param(aSection sectionname)
  @param(aRls releasename)
  @param(aFilename name of transfered file)
  @param(aFilesize filesize of transfered file) }
procedure statsProcessRace(const aSrcSite, aDstSite, aSection, aRls, aFilename: String; const aFilesize: Int64;
  const aSpeedKBs: Int64 = 0);

{ @abstract(Queues the result of one FXP attempt for the slow kick statistics)
  @param(aSourceSite sending site)
  @param(aTargetSite receiving site, the one a slow kicker acts on)
  @param(aOutcome how the attempt ended) }
procedure statsRecordFxpOutcome(const aSourceSite, aTargetSite: String; const aOutcome: TFxpOutcome);

{ @abstract(Returns slow kick counts per target and source site as JSON for the Web API)
  @param(aTargetSite receiving site or '*' for all)
  @param(aPeriod period: YEAR, MONTH, DAY; anything else defaults to DAY)
  @returns(JSON object with pairs and routes; or an error) }
function StatsGetSlowKickStatsJson(const aTargetSite, aPeriod: String): RawJSON;

{ Removes site from database, resets all site fields to 0, fileinfo are deleted if src and dst site were removed and
  if the fileinfo is not used for any other site which is not deleted.
  @param(aSitename sitename)
  @returns(@true if deletion was successful, @false if some problem occured) }
function RemoveStats(const aSitename: String): Boolean; overload;

{ Shows (detailed) race infos for sites and total race amount of the day, month or year
  @param(aNetname irc netname)
  @param(aChannel irc channel)
  @param(aSitename sitename)
  @param(aPeriod SQL start of period: YEAR, MONTH, DAY)
  @param(aDetailed if @true it shows detailed traffic info, if @false it shows only total in/out) }
procedure StatRaces(const aNetname, aChannel, aSitename, aPeriod: String; const aDetailed: Boolean);

{ @abstract(Returns race statistics as JSON for the Web API)
  @param(aSitename sitename or '*' for all)
  @param(aPeriod period: YEAR, MONTH, DAY; anything else defaults to DAY)
  @param(aDetailed if @true it includes per-site breakdown)
  @returns(JSON object with sites and totals; or an error if stats are disabled) }
function StatsGetRaceStatsJson(const aSitename, aPeriod: String; const aDetailed: Boolean): RawJSON;

{ @abstract(Returns recent raced file entries as JSON for the Web API)
  @param(aPage page number (1..5))
  @param(aPageSize items per page (max 500))
  @param(aSinceUnix only return entries with timestamp >= since (unix seconds); 0 disables filter)
  @returns(JSON object with enabled/error/items) }
function StatsGetRecentRacesJson(const aPage: integer; const aPageSize: integer; const aSinceUnix: Int64): RawJSON;

{ @abstract(Returns recent raced file entries for a given release as JSON for the Web API)
  @param(aRelease release name)
  @param(aPage page number (1..5))
  @param(aPageSize items per page (max 500))
  @param(aSinceUnix only return entries with timestamp >= since (unix seconds); 0 disables filter)
  @returns(JSON object with enabled/error/items) }
function StatsGetReleaseRacesJson(const aRelease: String; const aPage: integer; const aPageSize: integer; const aSinceUnix: Int64): RawJSON;

{ @abstract(Returns paged native release aggregates matching the search and comma-separated sections)
  @param(aPage page number)
  @param(aPageSize number of releases)
  @param(aSinceUnix earliest last-recorded file time in Unix seconds; 0 includes all history)
  @param(aSearch release name substring)
  @param(aSections comma-separated section names; empty includes all sections)
  @returns(JSON page with release aggregates and historical sections) }
function StatsGetRaceReleasesJson(const aPage, aPageSize: integer; const aSinceUnix: Int64;
  const aSearch, aSections: RawUTF8): RawJSON;

{ @abstract(Returns a page of native transfers and full destination totals for one release)
  @param(aRelease release name)
  @param(aPage page number)
  @param(aPageSize number of transfers)
  @param(aSections comma-separated section names; empty includes all sections)
  @param(aSearch file, site or section substring)
  @param(aDestination receiving site filter)
  @returns(JSON page with transfer rows and destination totals) }
function StatsGetRaceReleaseDetailsJson(const aRelease: RawUTF8; const aPage, aPageSize: integer;
  const aSections, aSearch, aDestination: RawUTF8): RawJSON;

{ Creates a backup of stats-database - this is needed because the file is in use and can't be copied
  @param(aPath path where the backup should be stored in the filesystem with last slash, e.g. /path/to/file/)
  @param(aFileName filename including fileextension) }
procedure doStatsBackup(const aPath, aFileName: String);

implementation

uses
  SysUtils, Contnrs, Generics.Collections, dbhandler, debugunit, configunit, sitesunit, irc, mystrings, slcriticalsection2, DateUtils, mormot.rest.sqlite3, mormot.core.unicode, mormot.core.os, mormot.db.raw.sqlite3, mormot.core.text, mormot.core.json, mormot.core.variants;

type
  TSQLSlowKickRecord = class(TOrmNoCase)
  private
    FSourceSite, FTargetSite: RawUTF8;
    FTimeStamp: TDateTime;
    FOutcome: Integer;
  published
    property SourceSite: RawUTF8 read FSourceSite write FSourceSite;
    property TargetSite: RawUTF8 read FTargetSite write FTargetSite;
    property TimeStamp: TDateTime read FTimeStamp write FTimeStamp;
    property Outcome: Integer read FOutcome write FOutcome;
  end;

  TStatSlowKickRecord = record
    FSourceSite, FTargetSite: RawUTF8;
    FTimeStamp: TDateTime;
    FOutcome: TFxpOutcome;
  end;

const
  section = 'stats';

var
  ORMStatsDB: TSQLRestClientDB; //< Rest Client for all database interactions
  ORMStatsModel: TSQLModel; //< SQL ORM model for stats database
  glStatRaceQueue: TQueue<TStatRaceRecord>; //< StatRace records to be written into the DB
  glSlowKickQueue: TList<TStatSlowKickRecord>; //< FXP results to be written into the DB
  glStatRaceLock: TSlCriticalSection2; //< Lock for the race stats queue and the FXP results
  glLastStatsCleanTime: TDateTime;  //< When was the stats DB last cleaned from old entries
  glTWriteStatsThreadRunning: boolean = False; //< True if the thread which writes stats is running
  glWriteStatsThreadShouldStop: boolean = False; //< True if the thread which writes stats should terminate
  glDeleteAfterDays: integer;
  glMinFileSize: Int64;

function _GetMinFilesize: Int64; inline;
begin
  Result := glMinFileSize;
end;

procedure statsInit;
var
  fDBName: String;
begin
  if not config.ReadBool(section, 'enabled', True) then
    Exit;

  glLastStatsCleanTime := MinDateTime;
  fDBName := Trim(config.ReadString(section, 'database', 'stats.db'));
  glDeleteAfterDays := config.ReadInteger(Section, 'delete_after_days', 0);
  glMinFileSize := config.ReadInteger(section, 'min_filesize', 100000);

  ORMStatsModel := TSQLModel.Create([TSQLStatsRecord, TSQLSitesRecord, TSQLSectionRecord, TSQLFileInfoRecord,
    TSQLSlowKickRecord]);
  try
    ORMStatsDB := CreateORMSQLite3DB(ORMStatsModel, fDBName, '');
    // the period and release filters would scan the whole table without these
    ORMStatsDB.Server.CreateSqlIndex(TSQLFileInfoRecord, 'TimeStamp', False);
    ORMStatsDB.Server.CreateSqlIndex(TSQLFileInfoRecord, 'ReleaseName', False);
    ORMStatsDB.Server.CreateSqlIndex(TSQLSlowKickRecord, 'TimeStamp', False);
    glSlowKickQueue := TList<TStatSlowKickRecord>.Create;
    glStatRaceQueue := TQueue<TStatRaceRecord>.Create;
    glStatRaceLock := TSlCriticalSection2.Create('glStatRaceLock');
    glWriteStatsThreadShouldStop := False; // still set if the statistics are initialized again
    TWriteStatsToDBThread.Create;
  except
    on e: Exception do
    begin
      Debug(dpError, section, Format('[EXCEPTION] statsInit: %s', [e.Message]));
      exit;
    end;
  end;
end;

procedure statsUninit;
begin
  Debug(dpSpam, section, 'Uninit1');
  if Assigned(ORMStatsDB) then
  begin
    glWriteStatsThreadShouldStop := True;

    while glTWriteStatsThreadRunning do
      Sleep(100);

    // Checkpoint WAL to merge changes back into main database and truncate WAL file
    ORMStatsDB.DB.Execute('PRAGMA wal_checkpoint(TRUNCATE)');
    FreeAndNil(ORMStatsDB);
  end;
  if Assigned(ORMStatsModel) then
  begin
    ORMStatsModel.Free;
  end;
  glStatRaceLock.Free;
  glStatRaceQueue.Free;
  FreeAndNil(glSlowKickQueue);
  Debug(dpSpam, section, 'Uninit2');
end;

function IsStatsDatabaseActive: Boolean;
begin
  if (ORMStatsDB = nil) then
    Result := False
  else
    Result := True;
end;

type
  // One transfer's (size, speed) pair, collected per aggregate so the speed
  // distribution can be percentile-trimmed before averaging (see _AggSpeed).
  // Shared at unit scope: every per-release/per-site/per-route speed average
  // in this unit uses the same outlier-trimmed methodology.
  TSpeedSample = record
    Size: Int64;
    Speed: Int64;
  end;

const
  // Tiny files complete in a single block and report a bogus instantaneous speed,
  // so a transfer's speed only counts toward the aggregates once the file is at
  // least this big. (Bytes/files totals are unaffected.) The remaining low/high
  // measurement outliers are then trimmed statistically per aggregate (_AggSpeed).
  SPEED_MIN_FILESIZE = 1024 * 1024; // 1 MB
  // Minimum sample count before the p5/p95 trim kicks in — below this the set is
  // too small to trim meaningfully, so all samples are kept.
  SPEED_TRIM_MIN_SAMPLES = 10;

// In-place ascending quicksort for an Int64 array (used to find percentiles).
procedure _SortInt64(var a: TArray<Int64>);
  procedure QSort(L, R: Integer);
  var
    I, J: Integer;
    Pivot, Tmp: Int64;
  begin
    I := L; J := R; Pivot := a[(L + R) div 2];
    repeat
      while a[I] < Pivot do Inc(I);
      while a[J] > Pivot do Dec(J);
      if I <= J then
      begin
        Tmp := a[I]; a[I] := a[J]; a[J] := Tmp;
        Inc(I); Dec(J);
      end;
    until I > J;
    if L < J then QSort(L, J);
    if I < R then QSort(I, R);
  end;
begin
  if Length(a) > 1 then
    QSort(0, High(a));
end;

// Nearest-rank percentile of an ascending-sorted Int64 array (aFrac in 0..1).
function _Percentile(const aSortedAsc: TArray<Int64>; const aFrac: Double): Int64;
var
  idx: Integer;
begin
  if Length(aSortedAsc) = 0 then
    Exit(0);
  idx := Round(aFrac * (Length(aSortedAsc) - 1));
  if idx < 0 then idx := 0;
  if idx > High(aSortedAsc) then idx := High(aSortedAsc);
  Result := aSortedAsc[idx];
end;

// Finalise avg/peak speed (KB/s) from a list of (size, speed) samples. With
// enough samples the speed distribution is trimmed to its p5..p95 band first,
// so a few mismeasured slow/fast outliers can't skew the volume-weighted avg or
// inflate the peak; below the threshold all samples are kept. avg is the
// volume-weighted throughput (Σ bytes / Σ seconds); peak is the max kept speed.
procedure _AggSpeed(const aSamples: TList<TSpeedSample>; out aAvgKBs, aPeakKBs: Int64);
var
  speeds: TArray<Int64>;
  i: Integer;
  lo, hi, sp: Int64;
  n: Integer;
  bytes: Int64;
  secs: Double;
begin
  aAvgKBs := 0;
  aPeakKBs := 0;
  n := aSamples.Count;
  if n = 0 then
    Exit;
  SetLength(speeds, n);
  for i := 0 to n - 1 do
    speeds[i] := aSamples[i].Speed;
  _SortInt64(speeds);
  if n >= SPEED_TRIM_MIN_SAMPLES then
  begin
    lo := _Percentile(speeds, 0.05);
    hi := _Percentile(speeds, 0.95);
  end
  else
  begin
    lo := speeds[0];
    hi := speeds[n - 1];
  end;
  bytes := 0;
  secs := 0;
  for i := 0 to n - 1 do
  begin
    sp := aSamples[i].Speed;
    if (sp < lo) or (sp > hi) then
      Continue;
    bytes := bytes + aSamples[i].Size;
    secs := secs + (aSamples[i].Size / (sp * 1024));
    if sp > aPeakKBs then
      aPeakKBs := sp;
  end;
  if secs > 0 then
    aAvgKBs := Round((bytes / secs) / 1024);
end;

// The stored timestamps are local time, but SQLite's 'now' is UTC: pass this instead of 'now', so that the
// start of a day, month or year is the local one.
function _LocalNow: String;
begin
  Result := FormatDateTime('yyyy"-"mm"-"dd hh":"nn":"ss', Now);
end;

function _SQLPeriodFromPeriod(const aPeriod: String): RawUTF8;
begin
  if aPeriod = 'MONTH' then
    Result := 'start of month'
  else if aPeriod = 'YEAR' then
    Result := 'start of year'
  else
    Result := 'start of day';
end;

function StatsGetSlowKickStatsJson(const aTargetSite, aPeriod: String): RawJSON;
var
  fResultDoc, fPairs, fRoutes, fPair: TDocVariantData;
  fRoute: PDocVariantData;
  fSql, fJson: RawUTF8;
  fRowCount: PtrInt;
  fIndex: Integer;
begin
  fResultDoc.InitFast(dvObject);
  fPairs.InitFast(dvArray);
  fRoutes.InitFast(dvArray);
  fResultDoc.AddValue('enabled', IsStatsDatabaseActive);

  if IsStatsDatabaseActive then
    try
      fSql := 'SELECT TargetSite AS targetSite, SourceSite AS sourceSite,' +
        ' COUNT(CASE WHEN COALESCE(Outcome, 0) IN (0, 2) THEN 1 END) AS count,' +
        ' COUNT(CASE WHEN COALESCE(Outcome, 0) = 0 THEN 1 END) AS legacyCount,' +
        ' COUNT(CASE WHEN Outcome IN (1, 2, 3) THEN 1 END) AS attempts,' +
        ' COUNT(CASE WHEN Outcome = 1 THEN 1 END) AS successful,' +
        ' COUNT(CASE WHEN Outcome = 3 THEN 1 END) AS otherFailures,' +
        ' CAST(strftime(''%s'', MAX(CASE WHEN COALESCE(Outcome, 0) IN (0, 2)' +
        ' THEN TimeStamp END), ''utc'') AS INTEGER) AS lastKickUnix' +
        ' FROM SlowKickRecord WHERE TimeStamp >= date(' + QuotedStr(_LocalNow) + ', ' + QuotedStr(_SQLPeriodFromPeriod(aPeriod)) + ')';
      if (aTargetSite <> '') and (aTargetSite <> '*') then
        fSql := fSql + ' AND TargetSite = ' + QuotedStr(StringToUTF8(aTargetSite));
      fSql := fSql + ' GROUP BY TargetSite, SourceSite ORDER BY TargetSite, count DESC, SourceSite';
      fRowCount := 0;
      fJson := ORMStatsDB.DB.ExecuteJson(fSql, True, @fRowCount);
      if (fJson = '') or ((fRowCount > 0) and
        (not fRoutes.InitJson(fJson, JSON_FAST) or (fRoutes.Kind <> dvArray))) then
        raise Exception.Create('Invalid slow-kick statistics response');
      for fIndex := 0 to fRoutes.Count - 1 do
      begin
        fRoute := _Safe(fRoutes.Values[fIndex]);
        if fRoute^.I['count'] = 0 then
          Continue;
        fPair.InitFast(dvObject);
        fPair.AddValue('targetSite', fRoute^.U['targetSite']);
        fPair.AddValue('sourceSite', fRoute^.U['sourceSite']);
        fPair.AddValue('count', fRoute^.I['count']);
        fPairs.AddItem(Variant(fPair));
      end;
    except
      on E: Exception do
      begin
        Debug(dpError, section, 'Could not load slow-kick statistics: %s', [E.Message]);
        fResultDoc.AddValue('error', 'Could not load slow-kick statistics.');
        fPairs.InitFast(dvArray);
        fRoutes.InitFast(dvArray);
      end;
    end;

  fResultDoc.AddValue('pairs', Variant(fPairs));
  fResultDoc.AddValue('routes', Variant(fRoutes));
  Result := fResultDoc.ToJSON;
end;

function StatsGetRaceStatsJson(const aSitename, aPeriod: String; const aDetailed: Boolean): RawJSON;
type
  TDirectionStats = record
    Bytes: Int64;
    Files: Int64;
  end;
  TFileSizeStats = record
    InBytes: Int64;
    OutBytes: Int64;
    InFiles: Int64;
    OutFiles: Int64;
    // Finalised per-direction speed (KB/s, 0 = no usable speed data).
    InAvgSpeedKBs: Int64;
    OutAvgSpeedKBs: Int64;
    InPeakKBs: Int64;
    OutPeakKBs: Int64;
  end;
  TStatsDirection = (stFrom, stTo);
  TDirEntry = record
    Site: String;
    Bytes: Int64;
    Files: Int64;
    AvgSpeedKBs: Int64; // volume-weighted avg (0 = no speed data)
    PeakKBs: Int64;
  end;
var
  fPeriod, fSQLPeriod, fSiteFilter: String;
  fAllBytes: Int64;
  fAllFiles: Int64;

  procedure _InitTotals(out aTotals: TFileSizeStats);
  begin
    aTotals.InBytes := 0;
    aTotals.OutBytes := 0;
    aTotals.InFiles := 0;
    aTotals.OutFiles := 0;
    aTotals.InAvgSpeedKBs := 0;
    aTotals.OutAvgSpeedKBs := 0;
    aTotals.InPeakKBs := 0;
    aTotals.OutPeakKBs := 0;
  end;

  procedure _GetTransferStats(const aSitename, aSQLPeriod: String; out aTotals: TFileSizeStats);
  var
    fStatsRec: TSQLStatsRecord;
    fSpeed, fSize: Int64;
    fInSamples, fOutSamples: TList<TSpeedSample>;
    fSample: TSpeedSample;
  begin
    _InitTotals(aTotals);
    fInSamples := TList<TSpeedSample>.Create;
    fOutSamples := TList<TSpeedSample>.Create;
    try
      fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client,
        '(DstSiteRec.Name = ? OR SrcSiteRec.Name = ?) AND timestamp > date(?, ?)',
        [], [aSitename, aSitename, _LocalNow, aSQLPeriod]);
      try
        while fStatsRec.FillOne do
        begin
          fSpeed := fStatsRec.SpeedKBs;
          fSize := fStatsRec.FileInfoRec.FileSize;
          fSample.Size := fSize;
          fSample.Speed := fSpeed;
          if aSitename = UTF8ToString(fStatsRec.DstSiteRec.Name) then
          begin
            aTotals.InBytes := aTotals.InBytes + fSize;
            Inc(aTotals.InFiles);
            if (fSpeed > 0) and (fSize >= SPEED_MIN_FILESIZE) then
              fInSamples.Add(fSample);
          end
          else if aSitename = UTF8ToString(fStatsRec.SrcSiteRec.Name) then
          begin
            aTotals.OutBytes := aTotals.OutBytes + fSize;
            Inc(aTotals.OutFiles);
            if (fSpeed > 0) and (fSize >= SPEED_MIN_FILESIZE) then
              fOutSamples.Add(fSample);
          end;
        end;
      finally
        fStatsRec.Free;
      end;
      _AggSpeed(fInSamples, aTotals.InAvgSpeedKBs, aTotals.InPeakKBs);
      _AggSpeed(fOutSamples, aTotals.OutAvgSpeedKBs, aTotals.OutPeakKBs);
    finally
      fInSamples.Free;
      fOutSamples.Free;
    end;
  end;

  procedure _GetDetailedTransferStats(const aSitename, aSQLPeriod: String; const aDirection: TStatsDirection;
    out aEntries: TArray<TDirEntry>);
  var
    fStatsRec: TSQLStatsRecord;
    fSiteStats: TDictionary<String, TDirectionStats>;
    fSamples: TDictionary<String, TList<TSpeedSample>>; // per-partner (size,speed) samples
    fPair: TPair<String, TDirectionStats>;
    fStats: TDirectionStats;
    fOtherSite: String;
    fEntry: TDirEntry;
    fList: TList<TSpeedSample>;
    i: integer;

    procedure _SortEntries(var a: TArray<TDirEntry>);
      procedure QuickSort(L, R: Integer);
      var
        I, J: Integer;
        Pivot: TDirEntry;
        Tmp: TDirEntry;
      begin
        I := L;
        J := R;
        Pivot := a[(L + R) div 2];
        repeat
          while (a[I].Bytes > Pivot.Bytes) or
                ((a[I].Bytes = Pivot.Bytes) and (CompareText(a[I].Site, Pivot.Site) < 0)) do
            Inc(I);
          while (a[J].Bytes < Pivot.Bytes) or
                ((a[J].Bytes = Pivot.Bytes) and (CompareText(a[J].Site, Pivot.Site) > 0)) do
            Dec(J);
          if I <= J then
          begin
            Tmp := a[I];
            a[I] := a[J];
            a[J] := Tmp;
            Inc(I);
            Dec(J);
          end;
        until I > J;
        if L < J then
          QuickSort(L, J);
        if I < R then
          QuickSort(I, R);
      end;
    begin
      if Length(a) > 1 then
        QuickSort(0, High(a));
    end;

    // Collect a transfer's (size, speed) sample for a partner (≥1 MB prefilter;
    // the p5/p95 trim happens later in _AggSpeed).
    procedure _AddSample(const aOther: String; const aSpeed, aSize: Int64);
    var
      lst: TList<TSpeedSample>;
      smp: TSpeedSample;
    begin
      if (aSpeed <= 0) or (aSize < SPEED_MIN_FILESIZE) then
        Exit;
      if not fSamples.TryGetValue(aOther, lst) then
      begin
        lst := TList<TSpeedSample>.Create;
        fSamples.Add(aOther, lst);
      end;
      smp.Size := aSize;
      smp.Speed := aSpeed;
      lst.Add(smp);
    end;

  begin
    SetLength(aEntries, 0);
    fSiteStats := TDictionary<String, TDirectionStats>.Create;
    fSamples := TDictionary<String, TList<TSpeedSample>>.Create;
    try
      case aDirection of
        stFrom:
          begin
            fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client,
              'SrcSiteRec.Name = ? AND timestamp > date(?, ?)',
              [], [aSitename, _LocalNow, aSQLPeriod]);
            try
              while fStatsRec.FillOne do
              begin
                if aSitename <> UTF8ToString(fStatsRec.SrcSiteRec.Name) then
                  Continue;
                fOtherSite := UTF8ToString(fStatsRec.DstSiteRec.Name);
                if not fSiteStats.TryGetValue(fOtherSite, fStats) then
                begin
                  fStats.Bytes := 0;
                  fStats.Files := 0;
                end;
                fStats.Bytes := fStats.Bytes + fStatsRec.FileInfoRec.FileSize;
                Inc(fStats.Files);
                _AddSample(fOtherSite, fStatsRec.SpeedKBs, fStatsRec.FileInfoRec.FileSize);
                fSiteStats.AddOrSetValue(fOtherSite, fStats);
              end;
            finally
              fStatsRec.Free;
            end;
          end;
        stTo:
          begin
            fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client,
              'DstSiteRec.Name = ? AND timestamp > date(?, ?)',
              [], [aSitename, _LocalNow, aSQLPeriod]);
            try
              while fStatsRec.FillOne do
              begin
                if aSitename <> UTF8ToString(fStatsRec.DstSiteRec.Name) then
                  Continue;
                fOtherSite := UTF8ToString(fStatsRec.SrcSiteRec.Name);
                if not fSiteStats.TryGetValue(fOtherSite, fStats) then
                begin
                  fStats.Bytes := 0;
                  fStats.Files := 0;
                end;
                fStats.Bytes := fStats.Bytes + fStatsRec.FileInfoRec.FileSize;
                Inc(fStats.Files);
                _AddSample(fOtherSite, fStatsRec.SpeedKBs, fStatsRec.FileInfoRec.FileSize);
                fSiteStats.AddOrSetValue(fOtherSite, fStats);
              end;
            finally
              fStatsRec.Free;
            end;
          end;
      end;
      SetLength(aEntries, fSiteStats.Count);
      i := 0;
      for fPair in fSiteStats do
      begin
        fEntry.Site := fPair.Key;
        fEntry.Bytes := fPair.Value.Bytes;
        fEntry.Files := fPair.Value.Files;
        if fSamples.TryGetValue(fPair.Key, fList) then
          _AggSpeed(fList, fEntry.AvgSpeedKBs, fEntry.PeakKBs)
        else
        begin
          fEntry.AvgSpeedKBs := 0;
          fEntry.PeakKBs := 0;
        end;
        aEntries[i] := fEntry;
        Inc(i);
      end;
      _SortEntries(aEntries);
    finally
      for fList in fSamples.Values do
        fList.Free;
      fSamples.Free;
      fSiteStats.Free;
    end;
  end;

  procedure _WriteDirArray(const aFieldName: RawUTF8; const aEntries: TArray<TDirEntry>; var aFirstField: Boolean;
    const aWriter: TJsonWriter);
  var
    i: integer;
  begin
    if not aFirstField then
      aWriter.AddComma;
    aFirstField := False;
    aWriter.AddFieldName(aFieldName);
    aWriter.AddDirect('[');
    for i := 0 to High(aEntries) do
    begin
      if i > 0 then
        aWriter.AddComma;
      aWriter.AddDirect('{');
      aWriter.AddFieldName('site');
      aWriter.AddJsonString(UTF8Encode(aEntries[i].Site));
      aWriter.AddComma;
      aWriter.AddFieldName('bytes');
      aWriter.Add(aEntries[i].Bytes);
      aWriter.AddComma;
      aWriter.AddFieldName('files');
      aWriter.Add(aEntries[i].Files);
      aWriter.AddComma;
      aWriter.AddFieldName('avgSpeedKBs');
      aWriter.Add(aEntries[i].AvgSpeedKBs);
      aWriter.AddComma;
      aWriter.AddFieldName('peakKBs');
      aWriter.Add(aEntries[i].PeakKBs);
      aWriter.AddDirect('}');
    end;
    aWriter.AddDirect(']');
  end;

  function _NormalizePeriod(const aPeriod: String): String;
  var
    p: String;
  begin
    p := UpperCase(Trim(aPeriod));
    if (p <> 'YEAR') and (p <> 'MONTH') then
      p := 'DAY';
    Result := p;
  end;

var
  temp: TTextWriterStackBuffer;
  w: TJsonWriter;
  i: integer;
  s: TSite;
  fTotals: TFileSizeStats;
  fInBySite, fOutBySite: TArray<TDirEntry>;
  fFirstSite, fFirstField: Boolean;
begin
  fPeriod := _NormalizePeriod(aPeriod);
  fSQLPeriod := _SQLPeriodFromPeriod(fPeriod);
  fSiteFilter := Trim(aSitename);
  if fSiteFilter = '' then
    fSiteFilter := '*';

  w := TJsonWriter.CreateOwnedStream(temp);
  try
    w.AddDirect('{');
    w.AddFieldName('enabled');
    w.Add(IsStatsDatabaseActive);
    w.AddComma;
    w.AddFieldName('site');
    w.AddJsonString(UTF8Encode(fSiteFilter));
    w.AddComma;
    w.AddFieldName('period');
    w.AddJsonString(UTF8Encode(fPeriod));
    w.AddComma;
    w.AddFieldName('sqlPeriod');
    w.AddJsonString(UTF8Encode(fSQLPeriod));
    w.AddComma;
    w.AddFieldName('detailed');
    w.Add(aDetailed);

    if not IsStatsDatabaseActive then
    begin
      w.AddComma;
      w.AddFieldName('error');
      w.AddJsonString(UTF8Encode('Stats are disabled.'));
      w.AddDirect('}');
      w.SetText(RAWUTF8(Result));
      Exit;
    end;

    w.AddComma;
    w.AddFieldName('sites');
    w.AddDirect('[');

    fAllBytes := 0;
    fAllFiles := 0;
    fFirstSite := True;

    if fSiteFilter = '*' then
    begin
      if sites <> nil then
      begin
        for i := 0 to sites.Count - 1 do
        begin
          s := TSite(sites.Items[i]);
          if s = nil then
            Continue;
          if (s.Name = getAdminSiteName) then
            Continue;

          _GetTransferStats(s.Name, fSQLPeriod, fTotals);
          Inc(fAllBytes, fTotals.InBytes + fTotals.OutBytes);
          Inc(fAllFiles, fTotals.InFiles + fTotals.OutFiles);

          if not fFirstSite then
            w.AddComma;
          fFirstSite := False;

          w.AddDirect('{');
          fFirstField := True;
          w.AddFieldName('name');
          w.AddJsonString(UTF8Encode(s.Name));
          fFirstField := False;
          w.AddComma;
          w.AddFieldName('inBytes');
          w.Add(fTotals.InBytes);
          w.AddComma;
          w.AddFieldName('outBytes');
          w.Add(fTotals.OutBytes);
          w.AddComma;
          w.AddFieldName('inFiles');
          w.Add(fTotals.InFiles);
          w.AddComma;
          w.AddFieldName('outFiles');
          w.Add(fTotals.OutFiles);
          w.AddComma;
          w.AddFieldName('inAvgSpeedKBs');
          w.Add(fTotals.InAvgSpeedKBs);
          w.AddComma;
          w.AddFieldName('outAvgSpeedKBs');
          w.Add(fTotals.OutAvgSpeedKBs);
          w.AddComma;
          w.AddFieldName('inPeakKBs');
          w.Add(fTotals.InPeakKBs);
          w.AddComma;
          w.AddFieldName('outPeakKBs');
          w.Add(fTotals.OutPeakKBs);

          if aDetailed then
          begin
            _GetDetailedTransferStats(s.Name, fSQLPeriod, stTo, fInBySite);
            _GetDetailedTransferStats(s.Name, fSQLPeriod, stFrom, fOutBySite);
            fFirstField := False;
            _WriteDirArray('inBySite', fInBySite, fFirstField, w);
            _WriteDirArray('outBySite', fOutBySite, fFirstField, w);
          end;

          w.AddDirect('}');
        end;
      end;
    end
    else
    begin
      _GetTransferStats(fSiteFilter, fSQLPeriod, fTotals);
      Inc(fAllBytes, fTotals.InBytes + fTotals.OutBytes);
      Inc(fAllFiles, fTotals.InFiles + fTotals.OutFiles);

      w.AddDirect('{');
      fFirstField := True;
      w.AddFieldName('name');
      w.AddJsonString(UTF8Encode(fSiteFilter));
      fFirstField := False;
      w.AddComma;
      w.AddFieldName('inBytes');
      w.Add(fTotals.InBytes);
      w.AddComma;
      w.AddFieldName('outBytes');
      w.Add(fTotals.OutBytes);
      w.AddComma;
      w.AddFieldName('inFiles');
      w.Add(fTotals.InFiles);
      w.AddComma;
      w.AddFieldName('outFiles');
      w.Add(fTotals.OutFiles);
      w.AddComma;
      w.AddFieldName('inAvgSpeedKBs');
      w.Add(fTotals.InAvgSpeedKBs);
      w.AddComma;
      w.AddFieldName('outAvgSpeedKBs');
      w.Add(fTotals.OutAvgSpeedKBs);
      w.AddComma;
      w.AddFieldName('inPeakKBs');
      w.Add(fTotals.InPeakKBs);
      w.AddComma;
      w.AddFieldName('outPeakKBs');
      w.Add(fTotals.OutPeakKBs);

      if aDetailed then
      begin
        _GetDetailedTransferStats(fSiteFilter, fSQLPeriod, stTo, fInBySite);
        _GetDetailedTransferStats(fSiteFilter, fSQLPeriod, stFrom, fOutBySite);
        fFirstField := False;
        _WriteDirArray('inBySite', fInBySite, fFirstField, w);
        _WriteDirArray('outBySite', fOutBySite, fFirstField, w);
      end;
      w.AddDirect('}');
    end;

    w.AddDirect(']');
    w.AddComma;
    w.AddFieldName('totalBytes');
    w.Add(fAllBytes);
    w.AddComma;
    w.AddFieldName('totalFiles');
    w.Add(fAllFiles);
    w.AddDirect('}');
    w.SetText(RAWUTF8(Result));
  finally
    w.Free;
  end;
end;

function StatsGetRecentRacesJson(const aPage: integer; const aPageSize: integer; const aSinceUnix: Int64): RawJSON;
var
  fPage: integer;
  fPageSize: integer;
  fOffset: integer;
  fStatsRec: TSQLStatsRecord;
  fSinceDt: TDateTime;
  fSinceIso: RawUTF8;
  fWhereSql: RawUTF8;
  fResultDoc: variant;
  fRow: variant;
  fItemsVar: variant;
  fItemsArr: TDocVariantData absolute fItemsVar;
begin
  fPage := aPage;
  if fPage <= 0 then
    fPage := 1;
  if fPage > 5 then
    fPage := 5;

  fPageSize := aPageSize;
  if fPageSize <= 0 then
    fPageSize := 500;
  if fPageSize > 500 then
    fPageSize := 500;

  fOffset := (fPage - 1) * fPageSize;

  TDocVariant.New(fResultDoc);
  TDocVariantData(fResultDoc).AddValue('enabled', IsStatsDatabaseActive);
  TDocVariantData(fResultDoc).AddValue('error', '');
  TDocVariantData(fResultDoc).AddValue('page', fPage);
  TDocVariantData(fResultDoc).AddValue('pageSize', fPageSize);
  TDocVariantData(fResultDoc).AddValue('maxPages', 5);
  fItemsArr.InitFast(dvArray);

  if not IsStatsDatabaseActive then
  begin
    TDocVariantData(fResultDoc).AddValue('error', 'stats disabled');
    TDocVariantData(fResultDoc).AddValue('items', fItemsVar);
    Result := VariantSaveJSON(fResultDoc);
    Exit;
  end;

  try
    if aSinceUnix > 0 then
    begin
      fSinceDt := UnixToDateTime(aSinceUnix, False);
      fSinceIso := DateToIso8601(fSinceDt, False);
      fWhereSql := StringToUTF8(Format('timestamp >= ? order by StatsRecord.RowID desc limit %d offset %d', [fPageSize, fOffset]));
      fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client, fWhereSql, [], [fSinceIso]);
    end
    else
    begin
      fWhereSql := StringToUTF8(Format('1=1 order by StatsRecord.RowID desc limit %d offset %d', [fPageSize, fOffset]));
      fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client, fWhereSql, [], []);
    end;
    try
      while fStatsRec.FillOne do
      begin
        TDocVariant.New(fRow);
        TDocVariantData(fRow).AddValue('Id', fStatsRec.ID);
        TDocVariantData(fRow).AddValue('TsUnix', DateTimeToUnix(fStatsRec.FileInfoRec.TimeStamp, False));
        TDocVariantData(fRow).AddValue('SrcSite', fStatsRec.SrcSiteRec.Name);
        TDocVariantData(fRow).AddValue('DstSite', fStatsRec.DstSiteRec.Name);
        TDocVariantData(fRow).AddValue('Section', fStatsRec.SectionRec.Section);
        TDocVariantData(fRow).AddValue('Release', fStatsRec.FileInfoRec.ReleaseName);
        TDocVariantData(fRow).AddValue('FileName', fStatsRec.FileInfoRec.FileName);
        TDocVariantData(fRow).AddValue('SizeBytes', fStatsRec.FileInfoRec.FileSize);
        TDocVariantData(fRow).AddValue('SpeedKBs', fStatsRec.SpeedKBs);
        fItemsArr.AddItem(fRow);
      end;
    finally
      fStatsRec.Free;
    end;
  except
    on E: Exception do
    begin
      Debug(dpError, section, Format('[EXCEPTION] StatsGetRecentRacesJson: %s', [E.Message]));
      TDocVariantData(fResultDoc).AddValue('error', UTF8Encode(E.Message));
    end;
  end;

  TDocVariantData(fResultDoc).AddValue('items', fItemsVar);
  Result := VariantSaveJSON(fResultDoc);
end;

function StatsGetReleaseRacesJson(const aRelease: String; const aPage: integer; const aPageSize: integer; const aSinceUnix: Int64): RawJSON;
var
  fPage: integer;
  fPageSize: integer;
  fOffset: integer;
  fStatsRec: TSQLStatsRecord;
  fSinceDt: TDateTime;
  fSinceIso: RawUTF8;
  fReleaseUtf8: RawUTF8;
  fWhereSql: RawUTF8;
  fResultDoc: variant;
  fRow: variant;
  fItemsVar: variant;
  fItemsArr: TDocVariantData absolute fItemsVar;
begin
  fPage := aPage;
  if fPage <= 0 then
    fPage := 1;

  fPageSize := aPageSize;
  if fPageSize <= 0 then
    fPageSize := 500;
  if fPageSize > 500 then
    fPageSize := 500;

  fOffset := (fPage - 1) * fPageSize;

  TDocVariant.New(fResultDoc);
  TDocVariantData(fResultDoc).AddValue('enabled', IsStatsDatabaseActive);
  TDocVariantData(fResultDoc).AddValue('error', '');
  TDocVariantData(fResultDoc).AddValue('page', fPage);
  TDocVariantData(fResultDoc).AddValue('pageSize', fPageSize);
  TDocVariantData(fResultDoc).AddValue('release', StringToUTF8(Trim(aRelease)));
  fItemsArr.InitFast(dvArray);

  if not IsStatsDatabaseActive then
  begin
    TDocVariantData(fResultDoc).AddValue('error', 'stats disabled');
    TDocVariantData(fResultDoc).AddValue('items', fItemsVar);
    Result := VariantSaveJSON(fResultDoc);
    Exit;
  end;

  if Trim(aRelease) = '' then
  begin
    TDocVariantData(fResultDoc).AddValue('error', 'release required');
    TDocVariantData(fResultDoc).AddValue('items', fItemsVar);
    Result := VariantSaveJSON(fResultDoc);
    Exit;
  end;

  try
    fReleaseUtf8 := StringToUTF8(Trim(aRelease));

    if aSinceUnix > 0 then
    begin
      fSinceDt := UnixToDateTime(aSinceUnix, False);
      fSinceIso := DateToIso8601(fSinceDt, False);
      fWhereSql := StringToUTF8(Format('FileInfoRec.ReleaseName = ? AND timestamp >= ? order by timestamp desc limit %d offset %d', [fPageSize, fOffset]));
      fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client, fWhereSql, [], [fReleaseUtf8, fSinceIso]);
    end
    else
    begin
      fWhereSql := StringToUTF8(Format('FileInfoRec.ReleaseName = ? order by timestamp desc limit %d offset %d', [fPageSize, fOffset]));
      fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client, fWhereSql, [], [fReleaseUtf8]);
    end;

    try
      while fStatsRec.FillOne do
      begin
        TDocVariant.New(fRow);
        TDocVariantData(fRow).AddValue('Id', fStatsRec.ID);
        TDocVariantData(fRow).AddValue('TsUnix', DateTimeToUnix(fStatsRec.FileInfoRec.TimeStamp, False));
        TDocVariantData(fRow).AddValue('SrcSite', fStatsRec.SrcSiteRec.Name);
        TDocVariantData(fRow).AddValue('DstSite', fStatsRec.DstSiteRec.Name);
        TDocVariantData(fRow).AddValue('Section', fStatsRec.SectionRec.Section);
        TDocVariantData(fRow).AddValue('Release', fStatsRec.FileInfoRec.ReleaseName);
        TDocVariantData(fRow).AddValue('FileName', fStatsRec.FileInfoRec.FileName);
        TDocVariantData(fRow).AddValue('SizeBytes', fStatsRec.FileInfoRec.FileSize);
        TDocVariantData(fRow).AddValue('SpeedKBs', fStatsRec.SpeedKBs);
        fItemsArr.AddItem(fRow);
      end;
    finally
      fStatsRec.Free;
    end;
  except
    on E: Exception do
    begin
      Debug(dpError, section, Format('[EXCEPTION] StatsGetReleaseRacesJson: %s', [E.Message]));
      TDocVariantData(fResultDoc).AddValue('error', UTF8Encode(E.Message));
    end;
  end;

  TDocVariantData(fResultDoc).AddValue('items', fItemsVar);
  Result := VariantSaveJSON(fResultDoc);
end;

const
  RACE_TRANSFER_JOIN = ' FROM StatsRecord s JOIN FileInfoRecord f ON f.ID = s.FileInfoRec' +
    ' LEFT JOIN SectionRecord sec ON sec.ID = s.SectionRec';
  RACE_DESTINATION_JOIN = ' LEFT JOIN SitesRecord dst ON dst.ID = s.DstSiteRec';

function _RaceSectionFilter(const aSections: RawUTF8): RawUTF8;
var
  fPart: String;
  fSections: RawUTF8;
begin
  fSections := '';
  for fPart in UTF8ToString(aSections).Split([',']) do
    if Trim(fPart) <> '' then
    begin
      if fSections <> '' then
        fSections := fSections + ',';
      fSections := fSections + QuotedStr(StringToUTF8(Trim(fPart)));
    end;
  Result := '';
  if fSections <> '' then
    Result := ' AND sec.Section IN (' + fSections + ')';
end;

procedure _ReadRaceRows(const aSql: RawUTF8; out aRows: TDocVariantData);
var
  fJson: RawUTF8;
  fRowCount: PtrInt;
begin
  fRowCount := 0;
  fJson := ORMStatsDB.DB.ExecuteJson(aSql, True, @fRowCount);
  if fJson = '' then
    raise Exception.Create('Unable to query the race stats database');
  if fRowCount = 0 then
    aRows.InitFast(dvArray)
  else if not aRows.InitJson(fJson, JSON_FAST) or not aRows.IsArray then
    raise Exception.Create('Invalid response from the race stats database');
end;

function _RaceHistoryPage(const aPage, aPageSize: integer; out aPageSizeUsed: integer;
  out aLimit: RawUTF8): variant;
var
  fPage: integer;
begin
  fPage := aPage;
  if fPage < 1 then
    fPage := 1;
  aPageSizeUsed := aPageSize;
  if aPageSizeUsed < 1 then
    aPageSizeUsed := 100
  else if aPageSizeUsed > 500 then
    aPageSizeUsed := 500;
  aLimit := FormatUtf8(' LIMIT % OFFSET %', [aPageSizeUsed + 1, Int64(fPage - 1) * aPageSizeUsed]);
  TDocVariant.New(Result);
  TDocVariantData(Result).AddValue('enabled', IsStatsDatabaseActive);
  TDocVariantData(Result).AddValue('page', fPage);
  TDocVariantData(Result).AddValue('pageSize', aPageSizeUsed);
end;

function _RaceRecordedTime(const aIso: RawUTF8): Int64;
var
  fTime: TDateTime;
begin
  Result := 0;
  if TryISO8601ToDate(UTF8ToString(aIso), fTime, False) then
    Result := DateTimeToUnix(fTime, False);
end;

// Outlier-trimmed average speed of a release over its transfers of at least 1 MB.
function _ReleaseAvgSpeed(const aRelease, aSections: RawUTF8): Int64;
var
  fRows: TDocVariantData;
  fSamples: TList<TSpeedSample>;
  fSample: TSpeedSample;
  fPeak: Int64;
  i: integer;
begin
  _ReadRaceRows(FormatUtf8('SELECT f.FileSize AS sz, s.SpeedKBs AS sp' + RACE_TRANSFER_JOIN +
    ' WHERE f.ReleaseName = % AND s.SpeedKBs > 0 AND f.FileSize >= %',
    [QuotedStr(aRelease), SPEED_MIN_FILESIZE]) + _RaceSectionFilter(aSections), fRows);
  fSamples := TList<TSpeedSample>.Create;
  try
    for i := 0 to fRows.Count - 1 do
    begin
      fSample.Size := _Safe(fRows.Values[i])^.I['sz'];
      fSample.Speed := _Safe(fRows.Values[i])^.I['sp'];
      fSamples.Add(fSample);
    end;
    _AggSpeed(fSamples, Result, fPeak);
  finally
    fSamples.Free;
  end;
end;

function StatsGetRaceReleasesJson(const aPage, aPageSize: integer; const aSinceUnix: Int64;
  const aSearch, aSections: RawUTF8): RawJSON;
var
  fPageSize: integer;
  fLimit, fWhere, fSearch, fError: RawUTF8;
  fRows: TDocVariantData;
  fRow: PDocVariantData;
  fResultDoc, fItems, fSections: variant;
  fHasMore: Boolean;
  i: integer;
begin
  fResultDoc := _RaceHistoryPage(aPage, aPageSize, fPageSize, fLimit);
  TDocVariantData(fItems).InitFast(dvArray);
  TDocVariantData(fSections).InitFast(dvArray);
  fHasMore := False;
  fError := '';
  if not IsStatsDatabaseActive then
    fError := 'stats disabled'
  else
    try
      fWhere := ' WHERE f.ReleaseName <> ''''' + _RaceSectionFilter(aSections);
      fSearch := QuotedStr(StringToUTF8(Trim(UTF8ToString(aSearch))));
      if fSearch <> '''''' then
        fWhere := fWhere + ' AND instr(lower(f.ReleaseName), lower(' + fSearch + ')) > 0';
      // releases with a file since the start of the period; narrowed before grouping
      // so that the time index is used instead of grouping the whole history
      if aSinceUnix > 0 then
        fWhere := fWhere + ' AND f.ReleaseName IN (SELECT ReleaseName FROM FileInfoRecord WHERE TimeStamp >= ' +
          QuotedStr(DateToIso8601(UnixToDateTime(aSinceUnix, False), False)) + ')';

      _ReadRaceRows('SELECT f.ReleaseName AS Release, COALESCE(GROUP_CONCAT(DISTINCT sec.Section), '''') AS Section,' +
        ' MIN(f.TimeStamp) AS Earliest, MAX(f.TimeStamp) AS Latest,' +
        ' COUNT(*) AS TransferCount, COALESCE(SUM(f.FileSize), 0) AS SumSizeBytes' +
        RACE_TRANSFER_JOIN + fWhere + ' GROUP BY f.ReleaseName' +
        ' ORDER BY Latest DESC, f.ReleaseName ASC' + fLimit, fRows);
      fHasMore := fRows.Count > fPageSize;
      for i := 0 to fRows.Count - 1 do
      begin
        if i = fPageSize then
          Break;
        fRow := _Safe(fRows.Values[i]);
        TDocVariantData(fItems).AddItem(_ObjFast([
          'Release', fRow^.U['Release'], 'Section', fRow^.U['Section'],
          'EarliestTsUnix', _RaceRecordedTime(fRow^.U['Earliest']),
          'LatestTsUnix', _RaceRecordedTime(fRow^.U['Latest']),
          'TransferCount', fRow^.I['TransferCount'], 'SumSizeBytes', fRow^.I['SumSizeBytes'],
          'AvgSpeedKBs', _ReleaseAvgSpeed(fRow^.U['Release'], aSections)]));
      end;
      _ReadRaceRows('SELECT Section FROM SectionRecord WHERE Section <> '''' ORDER BY Section', fRows);
      for i := 0 to fRows.Count - 1 do
        TDocVariantData(fSections).AddItem(_Safe(fRows.Values[i])^.U['Section']);
    except
      on E: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] StatsGetRaceReleasesJson: %s', [E.Message]));
        fError := StringToUTF8(E.Message);
      end;
    end;
  TDocVariantData(fResultDoc).AddValue('error', fError);
  TDocVariantData(fResultDoc).AddValue('hasMore', fHasMore);
  TDocVariantData(fResultDoc).AddValue('items', fItems);
  TDocVariantData(fResultDoc).AddValue('sections', fSections);
  Result := VariantSaveJSON(fResultDoc);
end;

function StatsGetRaceReleaseDetailsJson(const aRelease: RawUTF8; const aPage, aPageSize: integer;
  const aSections, aSearch, aDestination: RawUTF8): RawJSON;
var
  fPageSize: integer;
  fLimit, fWhere, fSearch, fRelease, fError: RawUTF8;
  fRows: TDocVariantData;
  fRow: PDocVariantData;
  fResultDoc, fItems, fSites: variant;
  fHasMore: Boolean;
  i: integer;
begin
  fResultDoc := _RaceHistoryPage(aPage, aPageSize, fPageSize, fLimit);
  TDocVariantData(fItems).InitFast(dvArray);
  TDocVariantData(fSites).InitFast(dvArray);
  fHasMore := False;
  fError := '';
  fRelease := StringToUTF8(Trim(UTF8ToString(aRelease)));
  if not IsStatsDatabaseActive then
    fError := 'stats disabled'
  else if fRelease = '' then
    fError := 'release required'
  else
    try
      fWhere := ' WHERE f.ReleaseName = ' + QuotedStr(fRelease) + _RaceSectionFilter(aSections);
      _ReadRaceRows('SELECT dst.Name AS Site, COUNT(*) AS TransferCount,' +
        ' COALESCE(SUM(f.FileSize), 0) AS SumSizeBytes' + RACE_TRANSFER_JOIN + RACE_DESTINATION_JOIN +
        fWhere + ' AND dst.Name <> '''' GROUP BY dst.Name ORDER BY SumSizeBytes DESC, dst.Name ASC', fRows);
      TDocVariantData(fSites) := fRows;

      if aDestination <> '' then
        fWhere := fWhere + ' AND dst.Name = ' + QuotedStr(aDestination);
      fSearch := QuotedStr(StringToUTF8(Trim(UTF8ToString(aSearch))));
      if fSearch <> '''''' then
        fWhere := fWhere + FormatUtf8(' AND (instr(lower(f.FileName), lower(%)) > 0' +
          ' OR instr(lower(src.Name), lower(%)) > 0 OR instr(lower(dst.Name), lower(%)) > 0' +
          ' OR instr(lower(sec.Section), lower(%)) > 0)', [fSearch, fSearch, fSearch, fSearch]);

      _ReadRaceRows('SELECT s.ID AS Id, f.TimeStamp AS Recorded, COALESCE(src.Name, '''') AS SrcSite,' +
        ' COALESCE(dst.Name, '''') AS DstSite, COALESCE(sec.Section, '''') AS Section,' +
        ' f.ReleaseName AS Release, f.FileName AS FileName, f.FileSize AS SizeBytes,' +
        ' COALESCE(s.SpeedKBs, 0) AS SpeedKBs' +
        RACE_TRANSFER_JOIN + RACE_DESTINATION_JOIN + ' LEFT JOIN SitesRecord src ON src.ID = s.SrcSiteRec' +
        fWhere + ' ORDER BY f.TimeStamp DESC, s.ID DESC' + fLimit, fRows);
      fHasMore := fRows.Count > fPageSize;
      for i := 0 to fRows.Count - 1 do
      begin
        if i = fPageSize then
          Break;
        fRow := _Safe(fRows.Values[i]);
        TDocVariantData(fItems).AddItem(_ObjFast([
          'Id', fRow^.I['Id'], 'TsUnix', _RaceRecordedTime(fRow^.U['Recorded']),
          'SrcSite', fRow^.U['SrcSite'], 'DstSite', fRow^.U['DstSite'], 'Section', fRow^.U['Section'],
          'Release', fRow^.U['Release'], 'FileName', fRow^.U['FileName'], 'SizeBytes', fRow^.I['SizeBytes'],
          'SpeedKBs', fRow^.I['SpeedKBs']]));
      end;
    except
      on E: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] StatsGetRaceReleaseDetailsJson: %s', [E.Message]));
        fError := StringToUTF8(E.Message);
      end;
    end;
  TDocVariantData(fResultDoc).AddValue('error', fError);
  TDocVariantData(fResultDoc).AddValue('hasMore', fHasMore);
  TDocVariantData(fResultDoc).AddValue('items', fItems);
  TDocVariantData(fResultDoc).AddValue('sites', fSites);
  Result := VariantSaveJSON(fResultDoc);
end;

procedure writeStatsToDB(const aStatRaceRecord: TStatRaceRecord);
var
  fSrcSiteRec, fDstSiteRec: TSQLSitesRecord;
  fSectionRec: TSQLSectionRecord;
  fFileInfoRec: TSQLFileInfoRecord;
  fStatsRec: TSQLStatsRecord;
begin
  // we only need the ID
  fSrcSiteRec := TSQLSitesRecord.CreateAndFillPrepare(ORMStatsDB.Client, 'Name = ?', [aStatRaceRecord.FSrcSite], 'ID');
  fDstSiteRec := TSQLSitesRecord.CreateAndFillPrepare(ORMStatsDB.Client, 'Name = ?', [aStatRaceRecord.FDstSite], 'ID');
  fSectionRec := TSQLSectionRecord.CreateAndFillPrepare(ORMStatsDB.Client, 'Section = ?', [aStatRaceRecord.FSection], 'ID');
  try
    if not fSrcSiteRec.FillOne then
    begin
      fSrcSiteRec.Name := StringToUTF8(aStatRaceRecord.FSrcSite);

      if ORMStatsDB.Add(fSrcSiteRec, True, False) = 0 then
      begin
        Debug(dpError, section, '[statsProcessRace] Could not add srcsite %s to database!', [aStatRaceRecord.FSrcSite]);
        exit;
      end;
    end;

    if not fDstSiteRec.FillOne then
    begin
      fDstSiteRec.Name := StringToUTF8(aStatRaceRecord.FDstSite);

      if ORMStatsDB.Add(fDstSiteRec, True, False) = 0 then
      begin
        Debug(dpError, section, '[statsProcessRace] Could not add dstsite %s to database!', [aStatRaceRecord.FDstSite]);
        exit;
      end;
    end;

    if not fSectionRec.FillOne then
    begin
      fSectionRec.Section := StringToUTF8(aStatRaceRecord.FSection);

      if ORMStatsDB.Add(fSectionRec, True, False) = 0 then
      begin
        Debug(dpError, section, '[statsProcessRace] Could not add section %s to database!', [aStatRaceRecord.FSection]);
        exit;
      end;
    end;

    // we only need the ID
    fFileInfoRec := TSQLFileInfoRecord.CreateAndFillPrepare(ORMStatsDB.Client, 'ReleaseName = ? AND FileName = ?', [aStatRaceRecord.FRls, aStatRaceRecord.FFilename], 'ID');
    try
      if not fFileInfoRec.FillOne then
      begin
        fFileInfoRec.ReleaseName := StringToUTF8(aStatRaceRecord.FRls);
        fFileInfoRec.FileName := StringToUTF8(aStatRaceRecord.FFilename);
        fFileInfoRec.FileSize := aStatRaceRecord.FFilesize;
        fFileInfoRec.TimeStamp := Now;

        if ORMStatsDB.Add(fFileInfoRec, True, False) = 0 then
        begin
          Debug(dpError, section, '[statsProcessRace] Could not add %s file info for %s (%d) to database!', [aStatRaceRecord.FRls, aStatRaceRecord.FFilename, aStatRaceRecord.FFilesize]);
          exit;
        end;
      end;

      // prevent duplicate entries
      fStatsRec := TSQLStatsRecord.CreateAndFillPrepare(ORMStatsDB.Client, 'SrcSiteRec = ? AND DstSiteRec = ? AND SectionRec = ? AND FileInfoRec = ?', [fSrcSiteRec.ID, fDstSiteRec.ID, fSectionRec.ID, fFileInfoRec.ID], 'ID');
      try
        if not fStatsRec.FillOne then
        begin
          fStatsRec.SrcSiteRec := fSrcSiteRec.AsTOrm;
          fStatsRec.DstSiteRec := fDstSiteRec.AsTOrm;
          fStatsRec.SectionRec := fSectionRec.AsTOrm;
          fStatsRec.FileInfoRec := fFileInfoRec.AsTOrm;
          fStatsRec.SpeedKBs := aStatRaceRecord.FSpeedKBs;

          if ORMStatsDB.Add(fStatsRec, True, False) = 0 then
          begin
            Debug(dpError, section, '[statsProcessRace] Could not add stats record for %s %s (%d) to database!', [aStatRaceRecord.FRls, aStatRaceRecord.FFilename, aStatRaceRecord.FFilesize]);
            exit;
          end;
        end;
      finally
        fStatsRec.Free;
      end;
    finally
      fFileInfoRec.Free;
    end;
  finally
    fSrcSiteRec.Free;
    fDstSiteRec.Free;
    fSectionRec.Free;
  end;
end;

procedure statsProcessRace(const aSrcSite, aDstSite, aSection, aRls, aFilename: String; const aFilesize: Int64;
  const aSpeedKBs: Int64);
var
  fStatRaceRecord: TStatRaceRecord;
begin

  if not IsStatsDatabaseActive then
  begin
    Debug(dpSpam, section, '[statsProcessRace] stats disabled.');
    exit;
  end;

  if (aFilesize < _GetMinFilesize) then
  begin
    Debug(dpSpam, section, Format('[statsProcessRace] Filesize %d for %s is too small', [aFilesize, aFilename]));
    exit;
  end;

  //add the race stats to the queue
  fStatRaceRecord.FSrcSite := aSrcSite;
  fStatRaceRecord.FDstSite := aDstSite;
  fStatRaceRecord.FSection := aSection;
  fStatRaceRecord.FRls := aRls;
  fStatRaceRecord.FFilename := aFileName;
  fStatRaceRecord.FFilesize := aFilesize;
  fStatRaceRecord.FSpeedKBs := aSpeedKBs;

  try
    glStatRaceLock.Enter('statsProcessRace');
    try
      glStatRaceQueue.Enqueue(fStatRaceRecord);
    finally
      glStatRaceLock.Leave;
    end;
  except
    on e: Exception do
    begin
      Debug(dpError, section, Format('[EXCEPTION] QueueStats: %s', [e.Message]));
    end;
  end;
end;

procedure statsRecordFxpOutcome(const aSourceSite, aTargetSite: String; const aOutcome: TFxpOutcome);
var
  fRecord: TStatSlowKickRecord;
begin
  if not IsStatsDatabaseActive or (glSlowKickQueue = nil) or
    (aSourceSite = '') or (aTargetSite = '') or SameText(aSourceSite, aTargetSite) then
    Exit;

  fRecord.FSourceSite := StringToUTF8(UpperCase(aSourceSite));
  fRecord.FTargetSite := StringToUTF8(UpperCase(aTargetSite));
  fRecord.FTimeStamp := Now;
  fRecord.FOutcome := aOutcome;
  glStatRaceLock.Enter('statsRecordFxpOutcome');
  try
    glSlowKickQueue.Add(fRecord);
  finally
    glStatRaceLock.Leave;
  end;
end;

procedure _WriteSlowKick(const aRecord: TStatSlowKickRecord);
var
  fRow: TSQLSlowKickRecord;
begin
  fRow := TSQLSlowKickRecord.Create;
  try
    fRow.SourceSite := aRecord.FSourceSite;
    fRow.TargetSite := aRecord.FTargetSite;
    fRow.TimeStamp := aRecord.FTimeStamp;
    fRow.Outcome := Ord(aRecord.FOutcome);
    if ORMStatsDB.Add(fRow, True, False) = 0 then
      Debug(dpError, section, 'Could not record FXP outcome from %s to %s',
        [UTF8ToString(fRow.SourceSite), UTF8ToString(fRow.TargetSite)]);
  finally
    FreeAndNil(fRow);
  end;
end;

function RemoveStats(const aSitename: String): Boolean; overload;
var
  fStatsRec: TSQLStatsRecord;
  fFileInfoIDs: TList<Integer>;
  fItem, fID: Integer;
  fOnlyUsedForDeletedSites: Boolean;
begin
  Result := False;

  if not IsStatsDatabaseActive then
  begin
    Debug(dpSpam, section, '[RemoveStats] stats disabled.');
    exit;
  end;

  { delete sitename from site table }
  try
    if not ORMStatsDB.Delete(TSQLSitesRecord, 'Name = ?', [aSitename]) then
    begin
      Debug(dpError, section, '[RemoveStats] Could not remove %s!', [aSitename]);
      exit;
    end;
  except
    on e: Exception do
    begin
      Debug(dpError, section, Format('[EXCEPTION] RemoveStats: %s', [e.Message]));
      exit;
    end;
  end;

  { delete the slow kick results of the site }
  ORMStatsDB.Delete(TSQLSlowKickRecord, 'SourceSite = ? OR TargetSite = ?',
    [StringToUTF8(UpperCase(aSitename)), StringToUTF8(UpperCase(aSitename))]);

  { delete fileinfo table entries only if not referenced more than once }
  fFileInfoIDs := TList<Integer>.Create;
  try
    // get all file IDs where src and dst are already deleted
    fStatsRec := TSQLStatsRecord.CreateAndFillPrepare(ORMStatsDB.Client, 'SrcSiteRec = ? AND DstSiteRec = ?', [], [0, 0]);
    try
      while fStatsRec.FillOne do
      begin
        fID := TID(fStatsRec.FileInfoRec);
        if not fFileInfoIDs.Contains(fID) then
          fFileInfoIDs.Add(fID);
      end;
    finally
      fStatsRec.Free;
    end;

    for fItem in fFileInfoIDs do
    begin
      fOnlyUsedForDeletedSites := True;

      // try to get entry which use the same FileInfo Record but at least one site is still there
      fStatsRec := TSQLStatsRecord.CreateAndFillPrepare(ORMStatsDB.Client, '(SrcSiteRec <> ? OR DstSiteRec <> ?) AND FileInfoRec = ?', [], [0, 0, fItem]);
      try
        if fStatsRec.FillOne then
        begin
          fOnlyUsedForDeletedSites := False;
        end;
      finally
        fStatsRec.Free;
      end;

      // remove items from db which are used only for deleted sites
      if fOnlyUsedForDeletedSites then
      begin
        if not ORMStatsDB.Delete(TSQLFileInfoRecord, 'ID = ?', [fItem]) then
        begin
          Debug(dpError, Section, '[RemoveStats] Could not delete fileinfo ID %d!', [fItem]);
          Exit;
        end;
      end;
    end;
  finally
    fFileInfoIDs.Free;
  end;

  if not ORMStatsDB.Delete(TSQLStatsRecord, 'SrcSiteRec = ? AND DstSiteRec = ? AND FileInfoRec = ?', [0, 0, 0]) then
  begin
    Debug(dpError, section, '[RemoveStats] Could not delete stats record!');
    exit;
  end;

  Result := True;
end;

procedure StatRaces(const aNetname, aChannel, aSitename, aPeriod: String; const aDetailed: Boolean);
type
  TFileSizeStats = record
    FilesCountIn: Int64;
    FilesCountOut: Int64;
    SizeIn: Double;
    SizeOut: Double;
  end;
  TStatsDirection = (stFrom, stTo);
var
  s: TSite;
  i: integer;
  fSQLPeriod: String;
  fFileSizeStats: TFileSizeStats;
  fAllFilesTransfered: Int64;
  fAllSizeTransfered: Double;
  fSizeAllUnit: String;

  function GetSQLPeriod(const aPeriod: String): String;
  begin
    if (aPeriod = 'MONTH') then
    begin
      Result := 'start of month';
    end
    else if (aPeriod = 'YEAR') then
    begin
      Result := 'start of year';
    end
    else
    begin
      Result := 'start of day';
    end;
  end;

  procedure InitValues(out aFileSizeStats: TFileSizeStats);
  begin
    aFileSizeStats.FilesCountIn := 0;
    aFileSizeStats.FilesCountOut := 0;
    aFileSizeStats.SizeIn := 0;
    aFileSizeStats.SizeOut := 0;
  end;

  procedure GetTransferStats(const aSitename, aSQLPeriod: String; out aFileSizeStats: TFileSizeStats);
  var
    fStatsRec: TSQLStatsRecord;
  begin
    InitValues(aFileSizeStats);

    fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client, 
      '(DstSiteRec.Name = ? OR SrcSiteRec.Name = ?) AND timestamp > date(?, ?)',
      [], [aSitename, aSitename, _LocalNow, aSQLPeriod]);
    try
      while fStatsRec.FillOne do
      begin
        if aSitename = UTF8ToString(fStatsRec.DstSiteRec.Name) then
        begin
          aFileSizeStats.SizeIn := aFileSizeStats.SizeIn + fStatsRec.FileInfoRec.FileSize;
          Inc(aFileSizeStats.FilesCountIn);
        end
        else if aSitename = UTF8ToString(fStatsRec.SrcSiteRec.Name) then
        begin
          aFileSizeStats.SizeOut := aFileSizeStats.SizeOut + fStatsRec.FileInfoRec.FileSize;
          Inc(aFileSizeStats.FilesCountOut);
        end;
      end;
    finally
      fStatsRec.Free;
    end;
  end;

  procedure GetDetailedTransferStats(const aNetname, aChannel, aSitename, aSQLPeriod: String; const aDirection: TStatsDirection);
  var
    fStatsRec: TSQLStatsRecord;
    fSiteInfosList: TDictionary<String, TFileSizeStats>;
    fFileSizeStats: TFileSizeStats;
    fListItem: TPair<String, TFileSizeStats>;
    fSitename, fSizeUnit: String;
    fSize: Double;
  begin
    fSiteInfosList := TDictionary<String, TFileSizeStats>.Create;
    try
      case aDirection of
        stFrom:
          begin
            // input site is source
            fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client,
              'SrcSiteRec.Name = ? AND timestamp > date(?, ?)',
              [], [aSitename, _LocalNow, aSQLPeriod]);
            try
              while fStatsRec.FillOne do
              begin
                if aSitename = UTF8ToString(fStatsRec.SrcSiteRec.Name) then
                begin
                  fSitename := UTF8ToString(fStatsRec.DstSiteRec.Name);
                  if not fSiteInfosList.ContainsKey(fSitename) then
                  begin
                    InitValues(fFileSizeStats);

                    fFileSizeStats.SizeOut := fFileSizeStats.SizeOut + fStatsRec.FileInfoRec.FileSize;
                    Inc(fFileSizeStats.FilesCountOut);

                    fSiteInfosList.Add(fSitename, fFileSizeStats);
                  end
                  else
                  begin
                    fFileSizeStats := fSiteInfosList.Items[fSitename];

                    fFileSizeStats.SizeOut := fFileSizeStats.SizeOut + fStatsRec.FileInfoRec.FileSize;
                    Inc(fFileSizeStats.FilesCountOut);

                    fSiteInfosList.AddOrSetValue(fSitename, fFileSizeStats);
                  end;
                end;
              end;
            finally
              fStatsRec.Free;
            end;

            for fListItem in fSiteInfosList do
            begin
              fSize := fListItem.Value.SizeOut;
              RecalcSizeValueAndUnit(fSize, fSizeUnit, 0);
              irc_addtext(aNetname, aChannel, Format('  <b>to</b> %s: %.2f %s (%d files)', [fListItem.Key, fSize, fSizeUnit, fListItem.Value.FilesCountOut]));
            end;
          end;

        stTo:
          begin
            // input site is destination
            fStatsRec := TSQLStatsRecord.CreateAndFillPrepareJoined(ORMStatsDB.Client,
              'DstSiteRec.Name = ? AND timestamp > date(?, ?)',
              [], [aSitename, _LocalNow, aSQLPeriod]);
            try
              while fStatsRec.FillOne do
              begin
                if aSitename = UTF8ToString(fStatsRec.DstSiteRec.Name) then
                begin
                  fSitename := UTF8ToString(fStatsRec.SrcSiteRec.Name);
                  if not fSiteInfosList.ContainsKey(fSitename) then
                  begin
                    InitValues(fFileSizeStats);

                    fFileSizeStats.SizeIn := fFileSizeStats.SizeIn + fStatsRec.FileInfoRec.FileSize;
                    Inc(fFileSizeStats.FilesCountIn);

                    fSiteInfosList.Add(fSitename, fFileSizeStats);
                  end
                  else
                  begin
                    fFileSizeStats := fSiteInfosList.Items[fSitename];

                    fFileSizeStats.SizeIn := fFileSizeStats.SizeIn + fStatsRec.FileInfoRec.FileSize;
                    Inc(fFileSizeStats.FilesCountIn);

                    fSiteInfosList.AddOrSetValue(fSitename, fFileSizeStats);
                  end;
                end;
              end;
            finally
              fStatsRec.Free;
            end;

            for fListItem in fSiteInfosList do
            begin
              fSize := fListItem.Value.SizeIn;
              RecalcSizeValueAndUnit(fSize, fSizeUnit, 0);
              irc_addtext(aNetname, aChannel, Format('  <b>from</b> %s: %.2f %s (%d files)', [fListItem.Key, fSize, fSizeUnit, fListItem.Value.FilesCountIn]));
            end;
          end;
      end;
    finally
      fSiteInfosList.Free;
    end;
  end;

  procedure PrintStatsToIRC(const aSitename, aSQLPeriod: String; var aFileSizeStats: TFileSizeStats);
  var
    fSizeInUnit, fSizeOutUnit: String;
  begin
    RecalcSizeValueAndUnit(aFileSizeStats.SizeIn, fSizeInUnit, 0);
    RecalcSizeValueAndUnit(aFileSizeStats.SizeOut, fSizeOutUnit, 0);
    irc_addtext(aNetname, aChannel, Format('%s race stats of site: <b><c7>%s</c></b>', [aSQLPeriod, aSitename]));

    irc_addtext(aNetname, aChannel, Format('TOTAL <b>in</b>: <c9>%.2f</c> %s (%d files)', [aFileSizeStats.SizeIn, fSizeInUnit, aFileSizeStats.FilesCountIn]));
    if aDetailed then
    begin
      GetDetailedTransferStats(aNetname, aChannel, aSitename, aSQLPeriod, stTo);
    end;

    irc_addtext(aNetname, aChannel, Format('TOTAL <b>out</b>: <c4>%.2f</c> %s (%d files)', [aFileSizeStats.SizeOut, fSizeOutUnit, aFileSizeStats.FilesCountOut]));
    if aDetailed then
    begin
      GetDetailedTransferStats(aNetname, aChannel, aSitename, aSQLPeriod, stFrom);
    end;
  end;

begin
  if not IsStatsDatabaseActive then
  begin
    Debug(dpSpam, section, '[StatRaces] stats disabled.');
    irc_addtext(aNetname, aChannel, 'Stats are disabled.');
    exit;
  end;

  fSQLPeriod := GetSQLPeriod(aPeriod);

  if aSitename = '*' then
  begin
    fAllFilesTransfered := 0;
    fAllSizeTransfered := 0;

    for i := 0 to sites.Count - 1 do
    begin
      s := TSite(sites.Items[i]);
      if (s.Name = getAdminSiteName) then
        Continue;

      GetTransferStats(s.Name, fSQLPeriod, fFileSizeStats);

      // in and out values will have the same total amount
      Inc(fAllFilesTransfered, fFileSizeStats.FilesCountIn + fFileSizeStats.FilesCountOut);
      fAllSizeTransfered := fAllSizeTransfered + fFileSizeStats.SizeIn + fFileSizeStats.SizeOut;

      PrintStatsToIRC(s.Name, fSQLPeriod, fFileSizeStats);
    end;

    RecalcSizeValueAndUnit(fAllSizeTransfered, fSizeAllUnit, 0);
    irc_addtext(aNetname, aChannel, Format('<b>Total In + Out:</b> <c07>%.2f</c> %s (%d files)', [fAllSizeTransfered, fSizeAllUnit, fAllFilesTransfered]));
  end
  else
  begin
    s := FindSiteByName('', aSitename);
    GetTransferStats(s.Name, fSQLPeriod, fFileSizeStats);
    PrintStatsToIRC(s.Name, fSQLPeriod, fFileSizeStats);
  end;
end;

procedure doStatsBackup(const aPath, aFileName: String);
begin
  if not IsStatsDatabaseActive then
  begin
    Debug(dpSpam, section, '[doStatsBackup] stats disabled.');
    exit;
  end;

  if ORMStatsDB.DB.BackupBackground(aPath + aFileName, -1, 0, nil) then
    ORMStatsDB.DB.BackupBackgroundWaitUntilFinished(5);
end;

constructor TWriteStatsToDBThread.Create;
begin
  inherited Create(False);
  {$IFDEF DEBUG}
    NameThreadForDebugging('StatsWriter', self.ThreadID);
  {$ENDIF}
  FreeOnTerminate := True;
  glTWriteStatsThreadRunning := True;
end;

destructor TWriteStatsToDBThread.Destroy;
begin
  glTWriteStatsThreadRunning := False;
end;

procedure TWriteStatsToDBThread.Execute;
var
  fStatRaceQueue: TQueue<TStatRaceRecord>;
  i: Integer;
  fRec: TSQLFileInfoRecord;
  fCleanDate: TDateTime;
  fSlowKicks: TArray<TStatSlowKickRecord>;
  fSlowKick: TStatSlowKickRecord;
begin
  while IsStatsDatabaseActive do
  begin

    //only sleep if the thread should not stop, else finish work as fast as possible
    if not glWriteStatsThreadShouldStop then
      sleep(1000);

    try
      // replace glStatRaceLock with a new queue and process the records of the existing one
      fStatRaceQueue := glStatRaceQueue;

      // lock here to be sure the enqueuing threads don't use the old reference while we're iterating
      glStatRaceLock.Enter('Execute');
      try
        glStatRaceQueue := TQueue<TStatRaceRecord>.Create;
        fSlowKicks := glSlowKickQueue.ToArray;
        glSlowKickQueue.Clear;
      finally
        glStatRaceLock.Leave;
      end;

      //if the thread should stop and there are no more items to process, break the loop
      if glWriteStatsThreadShouldStop and (fStatRaceQueue.Count = 0) and (Length(fSlowKicks) = 0) then
      begin
        fStatRaceQueue.Free;
        break;
      end;

      if fStatRaceQueue.Count > 0 then
        Debug(dpSpam, Section, Format('Write %d stats entries to the DB', [fStatRaceQueue.Count]));

      try
        ORMStatsDB.DB.TransactionBegin;
        try
          while fStatRaceQueue.Count > 0 do
          begin
            writeStatsToDB(fStatRaceQueue.Dequeue);
          end;
          for fSlowKick in fSlowKicks do
            _WriteSlowKick(fSlowKick);
          ORMStatsDB.DB.Commit;
        except
          on e: Exception do
          begin
            Debug(dpError, Section, Format('[EXCEPTION] WriteRaceStats DB: %s', [e.Message]));
            ORMStatsDB.DB.Rollback;
          end;
        end;
      finally
        fStatRaceQueue.Free;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, section, Format('[EXCEPTION] WriteRaceStats: %s', [e.Message]));
      end;
    end;

    try
      if (glDeleteAfterDays > 0) and not glWriteStatsThreadShouldStop then
      begin

        // clean the stats DB of old entries once each day
        if (DaysBetween(glLastStatsCleanTime, Today()) > 0) then
        begin
          i := 0;
          fCleanDate := IncDay(Today(), glDeleteAfterDays * -1);
          ORMStatsDB.Delete(TSQLSlowKickRecord, 'TimeStamp < ?', [DateToIso8601(fCleanDate, False)]);

          // only delete 1000 at a time
          fRec := TSQLFileInfoRecord.CreateAndFillPrepare(ORMStatsDB.Client, 'TimeStamp < ? limit 1000', [DateToIso8601(fCleanDate, False)]);
          try
            ORMStatsDB.DB.TransactionBegin;
            try
              while not glWriteStatsThreadShouldStop and fRec.FillOne do
              begin
                ORMStatsDB.Delete(TSQLStatsRecord, 'FileInfoRec = ?', [fRec.ID]);
                ORMStatsDB.Delete(TSQLFileInfoRecord, 'ID = ?', [fRec.ID]);
                i := i + 1;
              end;
              ORMStatsDB.DB.Commit;
            except
              on e: Exception do
              begin
                Debug(dpError, Section, Format('[EXCEPTION] Clean Stats DB (rollback): %s', [e.Message]));
                ORMStatsDB.DB.Rollback;
              end
            end;
          finally
            fRec.Free;
          end;

          // if no more entries have been found today, check again tomorrow
          if i = 0 then
          begin
            glLastStatsCleanTime := Today();
            Debug(dpSpam, Section, 'Finished cleaning old stats for today, now do "pragma optimize"');
            ORMStatsDB.Execute('pragma optimize;');
          end
          else
            Debug(dpSpam, Section, Format('Cleaned %d entries from stats db which are older than %d days', [i, glDeleteAfterDays]));

        end;
      end;
    except
      on e: Exception do
      begin
        Debug(dpError, Section, Format('[EXCEPTION] Clean Stats DB: %s', [e.Message]));
      end;
    end;
  end;
end;

end.
