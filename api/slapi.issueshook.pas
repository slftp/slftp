unit slapi.issueshook;

interface

uses
  Classes, SysUtils, slmasks, encinifile, mrdohutils;

type
  TIssueLogProc = procedure(const aIssueType, aSection, aReleaseName, aSiteName, aReason, aKbEvent: string;
    const aDedupKey: string; const aDedupTtlSeconds: integer);

var
  GlIssueLogProc: TIssueLogProc = nil;

function SiteFilterMatches(const aFilterList, aSiteName: string): Boolean;
function IsSiteFilteredForIssueType(const aIssueType, aSiteName: string): Boolean;
procedure IssueLog(const aIssueType, aSection, aReleaseName, aSiteName, aReason, aKbEvent: string;
  const aDedupKey: string = ''; const aDedupTtlSeconds: integer = 0);
procedure IssueLogFiltered(const aIssueType, aSection, aReleaseName, aSiteName, aReason, aKbEvent: string;
  const aDedupKey: string = ''; const aDedupTtlSeconds: integer = 0);

implementation

function FilterListToConfigKey(const aIssueType: string): string;
begin
  if SameText(aIssueType, 'SKIP') then
    Result := 'skip_sites'
  else if SameText(aIssueType, 'DONT_MATCH') then
    Result := 'dont_match_sites'
  else if SameText(aIssueType, 'NUKE') then
    Result := 'nuke_sites'
  else if SameText(aIssueType, 'MISSING_SECTION') then
    Result := 'missing_sites'
  else
    Result := '';
end;

function SiteFilterMatches(const aFilterList, aSiteName: string): Boolean;
var
  fList, fToken: string;
  fIdx, fStart, fLen: integer;
  fMask: TslMask;
  fMatchSite: string;
begin
  Result := False;
  fMatchSite := UpperCase(aSiteName);
  fList := aFilterList;
  fLen := Length(fList);
  fStart := 1;
  for fIdx := 1 to fLen + 1 do
  begin
    if (fIdx > fLen) or (fList[fIdx] = ',') then
    begin
      fToken := Trim(Copy(fList, fStart, fIdx - fStart));
      if fToken <> '' then
      begin
        try
          fMask := TslMask.Create(fToken);
          try
            if fMask.Matches(fMatchSite) then
            begin
              Result := True;
              Exit;
            end;
          finally
            fMask.Free;
          end;
        except
          on e: Exception do
            ; // Fail-Open: ignore malformed patterns
        end;
      end;
      fStart := fIdx + 1;
    end;
  end;
end;

function IsSiteFilteredForIssueType(const aIssueType, aSiteName: string): Boolean;
var
  fKey, fList: string;
begin
  fKey := FilterListToConfigKey(aIssueType);
  if fKey = '' then
    Exit(False);
  if spamcfg = nil then
    Exit(False);
  fList := spamcfg.ReadString('kb', fKey, '');
  Result := SiteFilterMatches(fList, aSiteName);
end;

procedure IssueLog(const aIssueType, aSection, aReleaseName, aSiteName, aReason, aKbEvent: string;
  const aDedupKey: string; const aDedupTtlSeconds: integer);
var
  proc: TIssueLogProc;
begin
  proc := GlIssueLogProc;
  if Assigned(proc) then
    proc(aIssueType, aSection, aReleaseName, aSiteName, aReason, aKbEvent, aDedupKey, aDedupTtlSeconds);
end;

procedure IssueLogFiltered(const aIssueType, aSection, aReleaseName, aSiteName, aReason, aKbEvent: string;
  const aDedupKey: string; const aDedupTtlSeconds: integer);
begin
  if not IsSiteFilteredForIssueType(aIssueType, aSiteName) then
    IssueLog(aIssueType, aSection, aReleaseName, aSiteName, aReason, aKbEvent, aDedupKey, aDedupTtlSeconds);
end;

end.
