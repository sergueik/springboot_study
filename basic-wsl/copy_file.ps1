param (
 [String]$targetpath = '/tmp',
 [string]$sourcepath = join-path -path (resolve-path -path '.').path  -childpath 'w\WSLSessionManager\bin\Debug' ,
 [string[]]$filemask =  @('*.dll','*.exe'),
 [String]$distribution = 'Alpine',
)
$wsl = get-command 'wsl.exe' -errorAction silentlycontinue
if ($wsl -eq $null ) {
  write-error 'cannot continue'
}
$utility_distributions = @('wsl-utility') 
$distributions = & $wsl.source --list --running --quiet | select-string '[a-z]+' 
# NOTE: '\S+' does not work

$cnt = ($distributions  | where-object { -not $utility_distributions.contains($_ )}|measure-object).Count 
write-debug ('Found {0} running distributions' -f $cnt)
$registrydata =  get-childitem -path 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Lxss' | foreach-object { get-itemproperty $_.PSPath }  | select-object -property DistributionName,BasePath,Version,Flags,State
<#
DistributionName : Alpine
BasePath         : C:\Users\Owner\AppData\Local\Packages\36828agowa338.AlpineWSL_my43bytk1c4nr\LocalState
Version          : 2
Flags            : 15
State            : 1

DistributionName : Debian
BasePath         : C:\Users\Owner\AppData\Local\Packages\TheDebianProject.DebianGNULinux_76v4gfsz19hv4\LocalState
Version          : 2
Flags            : 15
State            : 1

DistributionName : Alpine-2
BasePath         : \\?\C:\Users\Owner\AppData\Local\Packages\36828agowa338.Alpine2WSL_Manual
Version          : 2
Flags            : 15
State            : 1

DistributionName : Ubuntu
BasePath         : C:\Users\Owner\AppData\Local\Packages\CanonicalGroupLimited.Ubuntu_79rhkp1fndgsc\LocalState
Version          : 2
Flags            : 15
State            : 1

#>
$distributions = $registrydata |select-object -expandproperty DistributionName
if ( -not $distributions.Contains($distribution) ) {
  write-error ('The distribution {0} is not exist on this host ( distributions: {1}' -f $distribution, ($distributions -join ','))
}
$destinationpath = ('\\wsl$\{0}\{1}' -f $distribution , (($targetpath -replace '/', '\' ) -replace '^\\', ''))
test-path -path  $destinationpath -errorAction silentlycontinue
get-childitem -path $destinationpath -errorAction silentlycontinue

# the following does not work on some  builds and should not be relied
# test-path -path ('\\wsl.localhost\{0}\{1}' -f $distribution , $targetpath ) -errorAction silentlycontinue
# get-childitem -path ('\\wsl.localhost\{0}\{1}' -f $distribution , $targetpath ) -errorAction silentlycontinue

$files = get-childitem -path (join-path -path $sourcepath -childpath '\*' ) -file -include $filemask

# TODO : Get-ChildItem : Cannot convert 'System.Object[]' to the type 'System.String' required by parameter 'Filter'. 
# Specified method is not supported.

$shell = new-object -comobject 'Shell.Application'
$destinationFolder = $null
$destinationpath = $null
$destination_namespace = $shell.Namespace($destinationpath)
$flags = 0x0004 -bor 0x0010 -bor 0x0200 -bor 0x0400
# https://learn.microsoft.com/en-us/windows/win32/shell/consts-enums-flags
# https://learn.microsoft.com/en-us/windows/win32/api/shobjidl_core/nf-shobjidl_core-ifileoperation-setoperationflags
# FOF_SILENT
# FOF_NOCONFIRMATION
# FOF_NOCONFIRMMKDIR
# FOF_NOERRORUI
$files2 = $files | select-object -first 1 | select-object -property FullName,Name
$files2 | foreach-object { $destination_namespace.CopyHere($_.fullname, $flags )}
$wait_seconds = 300 
$retry_milliseconds = 1000 * $wait_seconds / 10
[Datetime]$time_to_complete = [DateTime]::UtcNow.AddSeconds($wait_seconds)
$retry = $true
do {
  $retry = $false; 
  $files2| foreach-object { 
  $filename = $_.name 
  write-host ('Check the {0}' -f $filename )
  if ( -not $destination_namespace.ParseName($filename)) {$retry = $true } };
  if ($retry) {
	  start-sleep -millisecond $retry_milliseconds
  }
} while ($retry -and [DateTime]::UtcNow -lt $time_to_complete)

# TODO:
<#
wsl.exe -d Alpine --cd /tmp --exec ls -1 "WSL Session Manager.exe"
WSL Session Manager.exe
#>