function Create-Shortcut {
  param (
    [string]$Source,
    [string]$DestinationLnk,
    [string]$IconLocation = (resolve-path -path '.').path + '\launch-resource.dll,0',
    [string]$description = $null,
    [string]$Arguments
  )


  begin {
    $v = $null  
    $w = $null
    $s = $null
    $w = New-Object -ComObject WScript.Shell
  }

  process {
    if (!$Source) {Throw 'No Source'}
    if (!$DestinationLnk) {Throw 'No DestinationLnk'}
    # TODO: the file extensions in the file path string passed to `CreateShortcut` *must* end in 
    # `.lnk` or `.url`, otherwise the method will fail

    $s = $w.CreateShortcut($DestinationLnk)
    $s.TargetPath = $Source
    write-host $s.IconLocation
    $s.IconLocation = $IconLocation 
    if ($Arguments) {
      $s.Arguments = $Arguments
    }
    if ($description -ne $null) {
      write-host ('Setting the Description of {1}: "{0}"' -f $description, $destinationLnk)
      $s.Description = $description
      <# 
      <#
        NOTE: to change what fields (like target path or comment) Windows displays across all .lnk tooltips globally, 
        edit the Registry under HKEY_CLASSES_ROOT\.lnk\ShellEx and HKEY_CLASSES_ROOT\lnkfile (InfoTip)
      #>
    }
    $s.Save()
    if ($description -ne $null) {
    
    # Reopen from disk, not from the existing COM object
    $v = $w.CreateShortcut($DestinationLnk)
      write-host ('Getting the Description of {1}: "{0}"' -f $v.Description, $destinationLnk)
    }
  }
  end {
    function Release-Ref ($ref) {
      ([System.Runtime.InteropServices.Marshal]::ReleaseComObject([System.__ComObject]$ref) -gt 0)
      [System.GC]::Collect()
      [System.GC]::WaitForPendingFinalizers()
    }
    $s, $w, $v | % {$null = Release-Ref $_}
  }
}


$filepath = (resolve-path -path 'dist\index.html').path
[Uri] $fileUri = new-object Uri($filepath)
new-item -path 'launch.lnk' -itemtype file -erroraction silentlycontinue
$destination = (resolve-path -path 'launch.lnk').path
$arguments =  ('--user-data-dir=C:\temp\chrome-file-test --allow-file-access-from-files {0}' -f $fileUri.AbsoluteUri)
$key = 'HKLM:\SOFTWARE\Classes\ChromeHTML\shell\open\command'
$s =  (Get-Item -Path $key).GetValue('') -replace ' *--.*', ''
Create-Shortcut -Source $s -Arguments "$arguments" -DestinationLnk "$destination" -Verbose

# [enum]::GetValues([Environment+SpecialFolder])

$desktop_directory = [Environment]::GetFolderPath( [Environment+SpecialFolder]::DesktopDirectory )

if ([string]::IsNullOrEmpty($desktop_directory)) {
  throw 'Cannot resolve user Desktop directory'
}

if (-not (Test-Path -LiteralPath $desktop_directory -PathType Container)) {
  throw "Desktop directory is unavailable: $desktop_directory"
}

$desktop_link = Join-Path $desktop_directory 'launch.lnk'

Create-Shortcut -Source $destination -DestinationLnk $desktop_link -description 'this is new description'

