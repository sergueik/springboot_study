param (
  [String]$targetpath = '/tmp',
  [string]$sourcepath = (join-path -path (resolve-path -path '.').path -childpath 'w\WSLSessionManager\bin\Debug'),
  [string[]]$filemask =  @('*.dll','*.exe'),
  [String]$distribution = 'Alpine',
  [switch]$rename
)
# $rename = $true
if ($rename ) {
	write-host 'rename on collisions'
}
function release {
  param ([Parameter(Mandatory)]
    [System.Management.Automation.PSReference]$ref,
    [switch]$force
  )
  $object = $ref.Value

  if ($null -eq $object) {
    return
  }

  # https://learn.microsoft.com/en-us/dotnet/api/system.runtime.interopservices.marshal.iscomobject?view=netframework-4.8
  if (-not [System.Runtime.InteropServices.Marshal]::IsComObject($object)){
    return
  }

  if ($force) {
    # release all references to RCW setting reference count to zero
    # https://learn.microsoft.com/en-us/dotnet/api/system.runtime.interopservices.marshal.finalreleasecomobject?view=netframework-4.8
    [System.Runtime.InteropServices.Marshal]::FinalReleaseComObject($object) | Out-Null
  }
  else {
    # decrement the RCW reference count
    # https://learn.microsoft.com/en-us/dotnet/api/system.runtime.interopservices.marshal.releasecomobject?view=netframework-4.8
    [System.Runtime.InteropServices.Marshal]::ReleaseComObject($object) | Out-Null
  }
  $object = $null
  Remove-Variable object
}

$wsl = get-command 'wsl.exe' -errorAction silentlycontinue
if ($wsl -eq $null ) {
  write-error 'cannot continue'
  exit -1
}
$utility_distributions = @('wsl-utility')
$distributions = & $wsl.source --list --running --quiet | select-string '[a-z]+'
# NOTE: '\S+' does not work

$cnt = ($distributions | where-object { -not $utility_distributions.contains($_ )}|measure-object).Count
write-debug ('Found {0} running distributions' -f $cnt)
$registrydata =  get-childitem -path 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Lxss' | foreach-object { get-itemproperty $_.PSPath }  | select-object -property DistributionName,BasePath,Version,Flags,State
<#
DistributionName : Alpine
BasePath         : C:\Users\Owner\AppData\Local\Packages\36828agowa338.AlpineWSL_my43bytk1c4nr\LocalState
Version          : 2
Flags            : 15
State            : 1
...
#>
# NOTE: the 'State' is not reflecting

$distributions = $registrydata |select-object -expandproperty DistributionName
if ( -not $distributions.Contains($distribution) ) {
  write-error ('The distribution {0} is not exist on this host ( distributions: {1}' -f $distribution, ($distributions -join ','))
}
$destinationpath = ('\\wsl$\{0}\{1}' -f $distribution , (($targetpath -replace '/', '\' ) -replace '^\\', ''))
test-path -path  $destinationpath -errorAction silentlycontinue
get-childitem -path $destinationpath -errorAction silentlycontinue

# the following does not work on some builds and should not be relied
# test-path -path ('\\wsl.localhost\{0}\{1}' -f $distribution , $targetpath ) -errorAction silentlycontinue
# get-childitem -path ('\\wsl.localhost\{0}\{1}' -f $distribution , $targetpath ) -errorAction silentlycontinue

$files = get-childitem -path (join-path -path $sourcepath -childpath '\*' ) -file -include $filemask
# write-host ('copying {0} files' -f $files.count )
# TODO : Get-ChildItem : Cannot convert 'System.Object[]' to the type 'System.String' required by parameter 'Filter'.
# Specified method is not supported.
# https://learn.microsoft.com/en-us/windows/win32/shell/consts-enums-flags
# https://learn.microsoft.com/en-us/windows/win32/api/shobjidl_core/nf-shobjidl_core-ifileoperation-setoperationflags
# FOF_SILENT 0x0004
# FOF_RENAMEONCOLLISION 0x0008
# FOF_NOCONFIRMATION 0x0010
# FOF_NOCONFIRMMKDIR
# FOF_NOCOPYSECURITYATTRIBS 0x0800
# FOF_NOERRORUI 0x0400
# NOTE: cannot 
# $files2 = @()
$files2 = [System.Collections.Generic.List[Object]]::new()
if ($files -is [array]) { 
  $files2.AddRange(( =$files | select-object -property FullName,Name))
} else { 
  $files2.Add(($files | select-object -property FullName,Name))
}
try {

  $shell = new-object -comobject 'Shell.Application'
  $destination_namespace = $shell.Namespace($destinationpath)
  $flags = 0x0004 -bor 0x0010 -bor 0x0200 -bor 0x0400 -bor 0x0800
  if ($rename) {
    $flags = $flags -bor 0x0008
  }
  write-host ('copying {0} files' -f $files2.count )
  @(0..($files2.Count - 1) )| foreach-object {
	$filename = $files2[$_].Name
	$fullname = $files2[$_].FullName
    write-host ('Preparing to copy file: "{0}"' -f $fullname )
  }
  @(0..($files2.Count -1) )| foreach-object {
	$filename = $files2[$_].Name
	$fullname = $files2[$_].FullName
    write-host ('copying file: "{0}"' -f $fullname )
    $destination_namespace.CopyHere($fullname, $flags )
    write-host '.'
  }
} finally {
  # NOTE: order matters: perform release the folder namespace before the Shell application
  # decrements the RCW reference count.
  release -ref ([ref] $destination_namespace )
  # forces that RCW reference count to zero.
  release -ref ([ref] $shell ) -force
  # requests collection of unreachable managed objects
  [GC]::Collect( )
  # waits for finalizers to execute
  [GC]::WaitForPendingFinalizers(  )

}
try {

  $shell = new-object -comobject 'Shell.Application'
  $destination_namespace = $shell.Namespace($destinationpath)
  $wait_seconds = 300
  $retry_milliseconds = 1000 * $wait_seconds / 10
  [Datetime]$time_to_complete = [DateTime]::UtcNow.AddSeconds($wait_seconds)
  $retry = $true
  write-host ('verifying {0} files' -f $files2.count )
  do {
    $retry = $false;
    @(0..($files2.Count -1) )| foreach-object {
	  $filename = $files2[$_].Name
    	$fullname = $files2[$_].FullName
      write-host ('Check the {0}' -f $filename )
      if ( -not $destination_namespace.ParseName($filename)) {$retry = $true } };
      if ($retry) {
        start-sleep -millisecond $retry_milliseconds
    }
  } while ($retry -and [DateTime]::UtcNow -lt $time_to_complete)
  
} finally {
  # NOTE: order matters: perform release the folder namespace before the Shell application
  # decrements the RCW reference count.
  release -ref ([ref] $destination_namespace )
  # forces that RCW reference count to zero.
  release -ref ([ref] $shell ) -force
  # requests collection of unreachable managed objects
  [GC]::Collect( )
  # waits for finalizers to execute
  [GC]::WaitForPendingFinalizers(  )

}
# confirm
@(0..($files2.Count -1) )| foreach-object {
  $filename = $files2[$_].Name
  $fullname = $files2[$_].FullName
  if ($rename) {
    $filename = $filename -replace '.([^.]+)$', '*.\$1'
    write-host ("`& {0} -d {1} --exec find {2} -name ""{3}"" -print 2>&1" -f $wsl.source, $distribution, $targetpath, $filename)
    $result = & $wsl.source -d $distribution --exec find $targetpath -name "${filename}" -print 2>&1
  } else {
    write-host ("`& {0} -d {1} --cd {2} --exec ls -1 ""{3}"" 2>&1" -f $wsl.source, $distribution, $targetpath, $filename)
    $result = & $wsl.source -d $distribution --cd $targetpath --exec ls -1 "${filename}" 2>&1
  }
  # write-output ($result -join [Environment]::newline)
  if ($LASTEXITCODE -eq 0) {
    Write-host ('Confirmed: {0}' -f $filename)
    write-host ( ($result -join [Environment]::NewLine))
  } else {
    Write-Warning ('Not confirmed: {0} ({1})' -f $filename, ($result -join [Environment]::NewLine))
  }
}

