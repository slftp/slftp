unit slapi.issueshookTests;

interface

uses
  {$IFDEF FPC}
    fpcunit, testregistry;
  {$ELSE}
    DUnitX.TestFramework, DUnitX.DUnitCompatibility;
  {$ENDIF}

type
  TTestSlapiIssuesHook = class(TTestCase)
  published
    procedure TestSiteFilterMatches_EmptyList_ReturnsFalse;
    procedure TestSiteFilterMatches_ExactMatch_ReturnsTrue;
    procedure TestSiteFilterMatches_CaseInsensitive;
    procedure TestSiteFilterMatches_WildcardMatch;
    procedure TestSiteFilterMatches_NoMatch_ReturnsFalse;
    procedure TestSiteFilterMatches_MultipleEntries;
    procedure TestSiteFilterMatches_WhitespaceTrimmed;
    procedure TestIsSiteFilteredForIssueType_UnknownType_ReturnsFalse;
    procedure TestIssueLogFiltered_WhenNotFiltered_CallsGlIssueLogProc;
    procedure TestIssueLogFiltered_WhenFiltered_DoesNotCallGlIssueLogProc;
    procedure TestClearedIssuesCanBeReportedAgain;
  end;

implementation

uses
  SysUtils, Classes, slapi.issueshook, slapi.issues, encinifile, mrdohutils;

const
  TEST_SITE_A = 'site-alpha';
  TEST_SITE_B = 'site-beta';
  TEST_SECTION_A = 'section-alpha';

var
  GLastIssueType: string;
  GLastSection: string;
  GLastRelease: string;
  GLastSite: string;
  GLastReason: string;
  GLastKbEvent: string;
  GLastDedupKey: string;
  GLastDedupTtl: integer;
  GCallCount: integer;

procedure IssueLogCallback(const aIssueType, aSection, aReleaseName, aSiteName,
  aReason, aKbEvent: string; const aDedupKey: string; const aDedupTtlSeconds: integer);
begin
  Inc(GCallCount);
  GLastIssueType := aIssueType;
  GLastSection := aSection;
  GLastRelease := aReleaseName;
  GLastSite := aSiteName;
  GLastReason := aReason;
  GLastKbEvent := aKbEvent;
  GLastDedupKey := aDedupKey;
  GLastDedupTtl := aDedupTtlSeconds;
end;

procedure ResetCallbackState;
begin
  GCallCount := 0;
  GLastIssueType := '';
  GLastSection := '';
  GLastRelease := '';
  GLastSite := '';
  GLastReason := '';
  GLastKbEvent := '';
  GLastDedupKey := '';
  GLastDedupTtl := 0;
end;

{ TTestSlapiIssuesHook }

procedure TTestSlapiIssuesHook.TestSiteFilterMatches_EmptyList_ReturnsFalse;
begin
  CheckFalse(SiteFilterMatches('', TEST_SITE_A), 'Empty list should not match');
  CheckFalse(SiteFilterMatches(',,,', TEST_SITE_A), 'Comma-only list should not match');
end;

procedure TTestSlapiIssuesHook.TestSiteFilterMatches_ExactMatch_ReturnsTrue;
begin
  CheckTrue(SiteFilterMatches(TEST_SITE_A, TEST_SITE_A), 'Exact match');
  CheckTrue(SiteFilterMatches('some-tag', 'some-tag'), 'Exact match 2');
end;

procedure TTestSlapiIssuesHook.TestSiteFilterMatches_CaseInsensitive;
begin
  CheckTrue(SiteFilterMatches('site-alpha', TEST_SITE_A), 'lower vs upper');
  CheckTrue(SiteFilterMatches(TEST_SITE_A, 'site-alpha'), 'upper vs lower');
  CheckTrue(SiteFilterMatches('Site-Alpha', 'SITE-ALPHA'), 'mixed case');
end;

procedure TTestSlapiIssuesHook.TestSiteFilterMatches_WildcardMatch;
begin
  CheckTrue(SiteFilterMatches('*hd-only*', 'us hd-only'), 'leading + trailing wildcard');
  CheckTrue(SiteFilterMatches('site-alpha*', 'site-alpha-extra'), 'leading wildcard');
  CheckTrue(SiteFilterMatches('site-?lpha', 'site-alpha'), 'single-char wildcard');
end;

procedure TTestSlapiIssuesHook.TestSiteFilterMatches_NoMatch_ReturnsFalse;
begin
  CheckFalse(SiteFilterMatches('site-other', TEST_SITE_A), 'different site');
  CheckFalse(SiteFilterMatches('site-alpha*', TEST_SITE_B), 'wildcard no match');
end;

procedure TTestSlapiIssuesHook.TestSiteFilterMatches_MultipleEntries;
begin
  CheckTrue(SiteFilterMatches('other1,site-alpha,other2', TEST_SITE_A), 'middle entry matches');
  CheckTrue(SiteFilterMatches('other1,other2,site-alpha', TEST_SITE_A), 'last entry matches');
  CheckTrue(SiteFilterMatches('site-alpha,other1,other2', TEST_SITE_A), 'first entry matches');
end;

procedure TTestSlapiIssuesHook.TestSiteFilterMatches_WhitespaceTrimmed;
begin
  CheckTrue(SiteFilterMatches(' site-alpha , site-beta ', TEST_SITE_A), 'trimmed both sides');
  CheckTrue(SiteFilterMatches('  site-alpha', TEST_SITE_A), 'leading space trimmed');
end;

procedure TTestSlapiIssuesHook.TestIsSiteFilteredForIssueType_UnknownType_ReturnsFalse;
begin
  CheckFalse(IsSiteFilteredForIssueType('UNKNOWN_TYPE', TEST_SITE_A),
    'Unknown type should never filter');
end;

procedure TTestSlapiIssuesHook.TestIssueLogFiltered_WhenNotFiltered_CallsGlIssueLogProc;
begin
  GlIssueLogProc := @IssueLogCallback;
  ResetCallbackState;
  try
    IssueLogFiltered('SKIP', TEST_SECTION_A, 'release-name', TEST_SITE_A,
      'reason text', 'NEWDIR', 'dedup-key', 60);
    CheckEquals(1, GCallCount, 'Should call proc exactly once');
    CheckEquals('SKIP', GLastIssueType, 'Type forwarded');
    CheckEquals(TEST_SECTION_A, GLastSection, 'Section forwarded');
    CheckEquals('release-name', GLastRelease, 'Release forwarded');
    CheckEquals(TEST_SITE_A, GLastSite, 'Site forwarded');
    CheckEquals('reason text', GLastReason, 'Reason forwarded');
    CheckEquals('NEWDIR', GLastKbEvent, 'KbEvent forwarded');
    CheckEquals('dedup-key', GLastDedupKey, 'DedupKey forwarded');
    CheckEquals(60, GLastDedupTtl, 'DedupTtl forwarded');
  finally
    GlIssueLogProc := nil;
  end;
end;

procedure TTestSlapiIssuesHook.TestIssueLogFiltered_WhenFiltered_DoesNotCallGlIssueLogProc;
var
  fSavedList: string;
begin
  fSavedList := spamcfg.ReadString('kb', 'skip_sites', '');
  GlIssueLogProc := @IssueLogCallback;
  ResetCallbackState;
  try
    spamcfg.WriteString('kb', 'skip_sites', TEST_SITE_A);
    spamcfg.UpdateFile;
    IssueLogFiltered('SKIP', TEST_SECTION_A, 'release-name', TEST_SITE_A,
      'reason text', 'NEWDIR');
    CheckEquals(0, GCallCount, 'Should NOT call proc when filtered');
  finally
    spamcfg.WriteString('kb', 'skip_sites', fSavedList);
    spamcfg.UpdateFile;
    GlIssueLogProc := nil;
  end;
end;

procedure TTestSlapiIssuesHook.TestClearedIssuesCanBeReportedAgain;
var
  fStore: TIssuesStore;

  procedure Report;
  begin
    fStore.AddIssue('SKIP', TEST_SECTION_A, 'release-name', TEST_SITE_A, 'reason text', 'NEWDIR', 'dedup-key', 300);
  end;

begin
  // the application's store: a second one cannot be created, its lock name is taken
  fStore := IssuesStore;
  fStore.Clear;
  try
    Report;
    Report;
    CheckEquals(1, Length(fStore.GetSnapshot(10, 0, '')), 'the duplicate must be dropped');

    fStore.ClearByTypes('SKIP');
    Report;
    CheckEquals(1, Length(fStore.GetSnapshot(10, 0, '')), 'must be listed again after clearing its type');

    fStore.ClearBySection(TEST_SECTION_A);
    Report;
    CheckEquals(1, Length(fStore.GetSnapshot(10, 0, '')), 'must be listed again after clearing its section');
  finally
    fStore.Clear;
  end;
end;

initialization
  {$IFDEF FPC}
    RegisterTest('slapi.issueshook', TTestSlapiIssuesHook.Suite);
  {$ELSE}
    TDUnitX.RegisterTestFixture(TTestSlapiIssuesHook);
  {$ENDIF}

end.
