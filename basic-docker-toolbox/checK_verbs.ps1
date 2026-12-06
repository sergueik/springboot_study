param (
  [string]$link = 'Docker Quickstart Terminal.lnk'
)

[string]$path = (resolve-path -path '.').path + '\' + $link
$shell = New-Object -ComObject Shell.Application
$folder = $shell.Namespace((Split-Path $path))
$item = $folder.ParseName((Split-Path $path -Leaf))

# Enumerate available shell verbs
$item.Verbs() | ForEach-Object {
  $verb = $_
  $name = $verb.name 
  if ($verb.name -eq '') {
    $o = $verb | Get-Member|select-object -first 1
    $o|format-list | write-debug
    $name = ('{0}|{1}' -f ($o.TypeName -replace 'System.__ComObject#{',''),$o.name)
  }
  write-output ('"{0}"' -f $name)
}

