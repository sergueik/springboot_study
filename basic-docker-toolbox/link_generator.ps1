$o = new-object -ComObject WScript.Shell
$name = 'Docker Quickstart Terminal'
$filename = ('{0}.lnk' -f $name)
new-item -path $filename -itemtype file -erroraction silentlycontinue
$destination = (resolve-path -path $filename).path

function Release-Ref ($ref) {
  ([System.Runtime.InteropServices.Marshal]::ReleaseComObject([System.__ComObject]$ref) -gt 0)
  [System.GC]::Collect()
  [System.GC]::WaitForPendingFinalizers()
}


$s = $o.CreateShortcut($Destination)
$s.TargetPath = "C:\Program Files\Git\bin\bash.exe"
$s.Arguments = '--login -i "C:\Program Files\Docker Toolbox\start.sh"'
$s.IconLocation = '%SystemDrive%\Program Files\Docker Toolbox/docker-quickstart-terminal.ico'
$s.Save()
$s, $o | foreach-object {$null = Release-Ref $_}
