$databasePath = Join-Path $env:TEMP 'generated-fixture.accdb'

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
  if (-not [System.Runtime.Interopservices.Marshal]::IsComObject($object)){
    return
  }
  if (-not ([bool]$PSBoundParameters['force'].IsPresent)) {
    # decrement the RCW reference count
    # https://learn.microsoft.com/en-us/dotnet/api/system.runtime.interopservices.marshal.releasecomobject?view=netframework-4.8
    [System.Runtime.Interopservices.Marshal]::ReleaseComObject($object) | out-null
  } else {
    # release all references to RCW setting reference count to zero
    # https://learn.microsoft.com/en-us/dotnet/api/system.runtime.interopservices.marshal.finalreleasecomobject?view=netframework-4.8
    [System.Runtime.Interopservices.Marshal]::FinalReleaseComObject($object) | out-null
  }
  $object = $null
  Remove-Variable object
}


if (Test-Path $databasePath) {
  Remove-Item $databasePath -Force
}
$access = $null
$module = $null
$vbe = $null
$doCmd = $null
$control = $null
$form  = $null
$project = $null
$query  = $null
$db  = $null

# https://learn.microsoft.com/en-us/office/vba/api/access.application
$access = new-object -ComObject Access.Application
# https://learn.microsoft.com/en-us/office/vba/api/office.msoautomationsecurity
$automationSecurity = 2
try {
  $access.Visible = $false
  $automationSecurity = $access.AutomationSecurity
  $access.UserControl = $false
  $access.AutomationSecurity = 1 # low
  # Create an Access 2007+ database (.accdb)
  # 12 = acNewDatabaseFormatAccess2007
  $access.NewCurrentDatabase($databasePath, 12)

  $dbopen = $true
  # https://learn.microsoft.com/en-us/office/client-developer/access/desktop-database-reference/database-object-dao
  # Create a table using DAO - returned DAO Database object variable
  # https://learn.microsoft.com/en-us/office/vba/api/access.application.currentdb
  # https://learn.microsoft.com/en-us/office/vba/api/access.docmd
  # https://github.com/OfficeDev/VBA-content/blob/master/VBA/Access-VBA/articles/docmd-runcommand-method-access.md
  $db = $access.CurrentDb()
  # NOTE: potential excepion:
  #   
  # create database using Access DoCmd SQL instead of DAO  
  # https://learn.microsoft.com/en-us/office/client-developer/access/desktop-database-reference/database-execute-method-dao
  # https://learn.microsoft.com/en-us/office/client-developer/access/desktop-database-reference/recordsetoptionenum-enumeration-dao
  # Exception Calling 'CurrentDb':
  # Eror loading type library / DLL .
  # Exception from HRESULT: 0x80029C4A (TYPE_E_CANTLOADLIBRARY) 
  $db.Execute( 'CREATE TABLE FixtureTable ( ID COUNTER CONSTRAINT PK_FixtureTable PRIMARY KEY, FixtureName TEXT(80), FixtureValue LONG )', 128 ) # fail on error

  $db.Execute( "INSERT INTO FixtureTable (FixtureName, FixtureValue) VALUES ('Example', 42)",  128 )

  # https://learn.microsoft.com/en-us/office/client-developer/access/desktop-database-reference/querydef-object-dao
  # https://learn.microsoft.com/en-us/office/client-developer/access/desktop-database-reference/database-createquerydef-method-dao
  $query = $db.CreateQueryDef( 'qdfNew', 'SELECT Id, FixtureName, FixtureValue FROM FixtureTable;' )
  # the DAO-clean alternative command is:
  $doCmd.runSQL(('CREATE VIEW {0} AS SELECT Id, FixtureName, FixtureValue FROM FixtureTable' -f  'qdfNew2'))  
  # Create a form
  # https://learn.microsoft.com/en-us/office/vba/api/access.application.createform
  $form = $access.CreateForm()
  # https://learn.microsoft.com/en-us/office/vba/api/access.form
  $formName = $form.Name
  $form.RecordSource = 'FixtureTable'
  try {
    $form.Capture = 'Example'
  }  catch [System.MissingMemberException] {
    # Could not get dispatch ID for Capture (error: 0x800A09A1))
  }
  # 109 = acTextBox, 0 = acDetail
  # https://learn.microsoft.com/en-us/office/vba/api/access.application.createcontrol
  # expression.CreateControl (FormName, ControlType, Section, Parent, ColumnName, Left, Top, Width, Height)
  $control = $access.CreateControl( $formName, 109, 0, $null, '', 1000, 1000, 3000, 300 )

  $control.Name = 'txtFixture'
  $control.ControlSource = 'FixtureName'

  # https://learn.microsoft.com/en-us/office/vba/api/access.docmd
  $doCmd = $access.DoCmd
  # https://learn.microsoft.com/en-us/office/vba/api/access.acobjecttype
  $doCmd.Save(2, $formName) # acForm
  # https://learn.microsoft.com/en-us/office/vba/api/access.acclosesave
  $doCmd.Close(2, $formName, 1) # save

  # Create a standard VBA module
  # 1 = vbext_ct_StdModule
  $vbe = $access.VBE
  $project = $access.VBE.ActiveVBProject
  $module = $project.VBComponents.Add(1)

  $module.Name = 'FixtureModule'

  $vbaSource = @'
Option Compare Database
Option Explicit

Public Function FixtureValue() As Long
  FixtureValue = 42
End Function

Public Function FixtureDescription() As String
  FixtureDescription = "Generated by PowerShell COM automation"
End Function
'@

  $module.CodeModule.AddFromString($vbaSource)
  $doCmd.Save(5, $module.Name )
  $doCmd.Close(5, $module.Name, 1)
  $access.CloseCurrentDatabase()

  Write-Host "Created: $databasePath"
}
finally {
  # Restore original security setting and clean up
  $access.AutomationSecurity = $automationSecurity
  $access.Quit()
  # order matters
  release -ref ([ref] $module)
  release -ref ([ref] $project)
  release -ref ([ref] $vbe)
  release -ref ([ref] $doCmd)
  release -ref ([ref] $control)
  release -ref ([ref] $form )
  release -ref ([ref] $query )
  release -ref ([ref] $db )
  release -ref ([ref] $access) -force
  [GC]::Collect( )
  [GC]::WaitForPendingFinalizers(  )
}
