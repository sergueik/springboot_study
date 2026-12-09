### Info
demo of the scenario [Inspect application objects and VBA](https://github.com/EvotecIT/OfficeIMO/tree/master/OfficeIMO.Access#inspect-application-objects-and-vba)
and https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Core/Documents/Vba/OfficeVbaProject.cs
backed by [EvitectIT/OfficeIMO](https://github.com/EvotecIT/OfficeIMO)
#### Access
| Step | Status | Notes |
|---|---|---|
| SDK discovery and ranking | Done | Identified SDK options supporting both Windows .NET Framework and modern .NET 8.0. Both implementation paths still warrant exploration. |
| Core application | Done | Successfully verified the core functionality through short-lived, one-off container executions. |
| Scalable application | In progress | Building a basic ASP.NET Core REST server integrating the core application, with throttling and audit capabilities, to make the functionality accessible to non-technical users. |
| Console .NET application | Done | Proof of concept demonstrating that the functionality can be explored and extended using Visual Studio and similar IDEs. |
| Windows Forms application | In progress | Investigating support for less conventional Windows network shares, which may be required as storage locations for original documents. |
| Tool / MCP integration | Not started | May provide a better integration option than the REST server; worth evaluating before committing to the integration approach. |
| Fallback COM automation | Exploring | **Risk:** COM automation failures may be difficult to detect or diagnose reliably. **Cost:** Each Access database may require execution in an individual desktop instance. The application may not be genuinely headless, introducing operational, scalability and deployment constraints. |
#### Excel
| Step | Status | Notes |
|---|---|---|
| SDK discovery and ranking | Done | Same SDK<br/>support of downlevel Windows .NET Framework uncertain. |
| Core application | Done | Successfully verified the core functionality through short-lived, one-off container executions. |
| Console .NET application | required additional dependencies and cusom side-by-side binding redirect configuration to run | leaked netstandard dependency |
| Java alternative | Done|  LibreOffice Headless + uno, stable. Converts VB into OpenOffice Script |
```code
                  Source code
                      |
             +--------+--------+
             |                 |
         .NET 8            .NET 4.7.2
             |                 |
       Modern SDK        Legacy compiler
             |                 |
         Docker           Windows
             |                 |
             +--------+--------+
                      |
                Same CLI design
                Same extraction
                Same fixtures
```
### Background

The [OfficeIMO](https://officeimo.com/) – Free cross-platform Microsoft Word .NET library
Assemblies for COM-free .NET app for creating, reading, editing, converting, rendering, and extracting Office, Visio, CHM, PDF, and other formants also including email, OneNote

### Build Container

```sh
docker pull mcr.microsoft.com/dotnet/sdk:8.0-alpine
docker pull mcr.microsoft.com/dotnet/runtime:8.0-alpine
```
```sh
export IMAGE=test-access
docker build --build-arg APP=AccessVBAInspect -f Dockerfile.app -t $IMAGE .
```
```text
Step 1/12 : FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
 ---> 5e56dd94b4c2
Step 2/12 : WORKDIR /source
 ---> Running in 2714571de2f4
Removing intermediate container 2714571de2f4
 ---> a8e4428b0bf3
Step 3/12 : ARG PROJECT=AccessVBAInspect
 ---> Running in f28058550fc5
Removing intermediate container f28058550fc5
 ---> 1af4c139ac0d
Step 4/12 : COPY example/${PROJECT}/${PROJECT}.csproj ./${PROJECT}/${PROJECT}.csproj
 ---> b3763578e817
Step 5/12 : RUN dotnet restore ./${PROJECT}/${PROJECT}.csproj --runtime linux-musl-x64
 ---> Running in d164acb0de3d
  Determining projects to restore...
  Restored /source/AccessVBAInspect/AccessVBAInspect.csproj (in 50.38 sec).
Removing intermediate container d164acb0de3d
 ---> e4b2bffbcd9c
Step 6/12 : COPY example ./
 ---> 68f83cfab6ea
Step 7/12 : WORKDIR /source/${PROJECT}
 ---> Running in db8261d14ce9
Removing intermediate container db8261d14ce9
 ---> 44d2e4d30cfa
Step 8/12 : RUN dotnet build -c Release -o /app
 ---> Running in bfcdf2b98eb5
  Determining projects to restore...
  All projects are up-to-date for restore.
  AccessVBAInspect -> /app/AccessVBAInspect.dll
Build succeeded.
    0 Warning(s)
    0 Error(s)
Time Elapsed 00:00:14.12
Removing intermediate container bfcdf2b98eb5
 ---> 11b5a10d645c
Step 9/12 : RUN dotnet publish --no-self-contained --runtime linux-musl-x64  --configuration Release --output /app/linux-musl-x64 --no-restore
 ---> Running in 96a6513f2989
  AccessVBAInspect -> /source/AccessVBAInspect/bin/Release/net8.0/linux-musl-x64/AccessVBAInspect.dll
  AccessVBAInspect -> /app/linux-musl-x64/
Removing intermediate container 96a6513f2989
 ---> 3c5e71831670
Step 10/12 : FROM mcr.microsoft.com/dotnet/runtime:8.0-alpine AS publish
 ---> 3fa529c25dbf
Step 11/12 : WORKDIR /app
 ---> Running in bf72f0ebf538
Removing intermediate container bf72f0ebf538
 ---> 0a4c21842cc4
Step 12/12 : COPY --from=build /app .
 ---> 46f28d9ce673
Successfully built 46f28d9ce673
Successfully tagged test:latest
```
* if you like to use upstream project fixture
```sh
git clone --depth 1 https://github.com/EvotecIT/OfficeIMO ../OfficeIMO
find ../OfficeIMO/ -iname '*.accdb'
cp ../OfficeIMO/OfficeIMO.Access.Tests/Fixtures/Application/objects-ace12.accdb application.accdb
```
```sh
export IMAGE=test-access
export WORKDIR=$(pwd)
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect
```
```sh
export IMAGE=test-access
export WORKDIR=$(echo ${USERPROFILE}| sed 's|\\|/|g;s|c:|/c|i')/data
export WORKDIR=/c/Users/${USERNAME}/data
cp application.accdb ${WORKDIR}
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect --help
```
```text
Description:
  Examine Access file. Extract Modules, Queries, References, Forms
Usage:
  AccessVBAInspect <files>... [options]
Arguments:
  <files>  files to examine
Options:
  --extract <extract>  Content to extract. Specify additional content by
                       repetition. Accepted values:
                       Modules,Forms,Queries,References
  -?, -h, --help       Show help and usage information
  --version            Show version information
```
```sh
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect application.accdb --extract Forms --extract Queries --extract Modules
```
```text
AccessVBAInspect Exctacting: Forms,Queries,Modules
Modules:
Attribute VB_Name = "FixtureModule"
Option Compare Database
Option Compare Database
Option Explicit
Public Function FixtureValue() As Long
  FixtureValue = 42
End Function
Public Function FixtureDescription() As String
  FixtureDescription = "Generated by PowerShell COM automation"
End Function
Forms:
Form1:
Forms/0/Blob: 1788 bytes
Forms/0/TypeInfo: 123 bytes
Forms/0/BlobDelta: 0 bytes
Forms/0/PropData: 13 bytes
Queries:
Query: qdfNew
SELECT Id, FixtureName, FixtureValue
FROM [FixtureTable];
Query: ~sq_fForm1
SQL unavailable
Status: Success
```
### Minimal Application
```sh
export IMAGE=test-access
export WORKDIR=$(pwd)
export IMAGE=test-access
export WORKDIR=$(echo ${USERPROFILE}| sed 's|\\|/|g;s|c:|/c|i')/data
export WORKDIR=/c/Users/${USERNAME}/data
cp Access_Example_VBA.accdb ${WORKDIR}
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE sh
```
in the container:
```sh
pwd
cp /app/AccessVBAInspect .
cp /app/AccessVBAInspect.* .
cp /app/System.CommandLine.dll  .
cp /app/OfficeIMO.Core.dll   .
cp /app/OfficeIMO.Access.dll .
cp /app/OfficeIMO.dll   .
./AccessVBAInspect Access_Example_VBA.accdb --extract Forms --extract Queries --extract Modules
```
this processes the file successfully
```text
AccessVBAInspect Exctacting: Forms,Queries,Modules
Modules:
Forms:
Forms/12/Blob: 167568 bytes
Forms/12/PropData: 22 bytes
....
Public Function HeaderString() As String
'--------------------------------------------------------------------------------------------------------------------
' Purpose:              To show the filters from the main form
'
' Ver.  Date            Author              Details
' 1.00  09 JUL 2007     Anthony Duguid      Initial version
'-----------------------------------------------------------------------------------------------------------------
...
...
Query: ~sq_dzzz510_Gas_Line_Pulls_rpt~sq_dsrp002_Organization_Logo_srp
SELECT LOGO_TB.*
FROM [LOGO_TB]
WHERE (((LOGO_TB.ORGN_LOGO_ID)=2));....
Status: Success
```
```
IMAGE=test-minimal-access
docker build -f Dockerfile.minimal-access -t $IMAGE .
```
```sh
docker images $IMAGE
```
```text
REPOSITORY            TAG                 IMAGE ID            CREATED             SIZE
test-minimal-access   latest              881946d87fb6        5 seconds ago       95.2MB
```
```sh
IMAGE=test-minimal-access
export WORKDIR=$(pwd)
NAME=test-minimal-access
IMAGE=test-minimal-access
export WORKDIR=$(echo ${USERPROFILE}| sed 's|\\|/|g;s|c:|/c|i')/data
export WORKDIR=/c/Users/${USERNAME}/data
cp Access_Example_VBA.accdb ${WORKDIR}
docker run --name $NAME --rm -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect Access_Example_VBA.accdb  --extract Forms --extract Queries --extract Modules | tee a.log
```
```sh
head a.log
```
```text
AccessVBAInspect Exctacting: Forms,Queries,Modules
Modules:
Attribute VB_Name = "modFileFunctions"
Option Compare Database
'------------------------------------------------------------------------------------------------------------
...
Status: Success
```
```
docker cp example/ExcelVBAInspect/ExcelVBAInspect.csproj $IMAGE:/tmp
```
```sh
apk add libxml2-utils
xmllint --xpath '//Project/ItemGroup/PackageReference/@Include' /tmp/ExcelVBAInspect.csproj
```
```text
 Include="OfficeIMO"
 Include="OfficeIMO.Access"
 Include="OfficeIMO.Core"
 Include="System.CommandLine"
```
```powerhshell
$o = select-xml -path ( (resolve-path -path '.').path + '\app\example\ExcelVBAInspect\ExcelVBAInspect.csproj') -XPath "//PackageReference" ;$o|foreach-object {write-output $_.Node.Include }
```
```text
OfficeIMO
OfficeIMO.Excel
OfficeIMO.Core
System.CommandLine
DocumentFormat.OpenXml.Framework
DocumentFormat.OpenXml
System.IO.Packaging
```
```sh
xmllint --xpath '//PackageReference/@Include' a.xml | sed 's|Include=||g'
```
```text
 "OfficeIMO"
 "OfficeIMO.Access"
 "OfficeIMO.Core"
 "System.CommandLine"
```
```sh
cd /app
cp ExcelVBAInspect* /data/
xmllint --xpath '//Project/ItemGroup/PackageReference/@Include' /tmp/ExcelVBAInspect.csproj | sed 's|Include=||g;s|"||g' | xargs -IX  cp X.dll /data
cd /data
```
```
./ExcelVBAInspect --extract Modules --inputfile macro-enabled_workbook1.xlsm
```
```text
Unhandled exception: System.IO.FileNotFoundException: Could not load file or assembly 'DocumentFormat.OpenXml.Framework, Version=3.5.1.0, Culture=neutral, PublicKeyToken=8fb06cb64d019a17'. The system cannot find the file specified.
File name: 'DocumentFormat.OpenXml.Framework, Version=3.5.1.0, Culture=neutral, PublicKeyToken=8fb06cb64d019a17'
   at ExcelVBAInspect.Program.InspectFiles(FileInfo[] files, ExtractionTarget[] targets)
   at ExcelVBAInspect.Program.<>c__DisplayClass3_0.<Main>b__1(ParseResult parseResult) in /source/ExcelVBAInspect/Program.cs:line 163
   at System.CommandLine.Invocation.AnonymousSynchronousCommandLineAction.Invoke(ParseResult parseResult)
   at System.CommandLine.Invocation.InvocationPipeline.Invoke(ParseResult parseResult)
Status: Error
```
```text
Failed to inspect /data/macro-enabled_workbook1.xlsm: Could not load file or assembly 'System.IO.Packaging, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a'. The system cannot find the file specified.
```
```sh
docker run --rm --name dotnet -it --rm mcr.microsoft.com/dotnet/sdk:8.0-alpine sh
```
```sh
docker cp $IMAGE:/app/ExcelVBAInspect.dll .
docker cp ExcelVBAInspect.dll dotnet:/tmp
```
```sh
export IMAGE=test-excel
dotnet tool update -g refdump
export PATH="$PATH:/root/.dotnet/tools"
refdump /tmp/AccessVBAInspect.dll -g
AccessVBAInspect, Version=1.0.0.0, Culture=neutral, PublicKeyToken=null
/tmp/AccessVBAInspect.dll
OfficeIMO.Access, Version=3.6.2.0, Culture=neutral, PublicKeyToken=null
OfficeIMO.Core, Version=3.6.2.0, Culture=neutral, PublicKeyToken=null
System.Collections, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.CommandLine, Version=2.0.0.0, Culture=neutral, PublicKeyToken=31bf3856ad364e35
System.Console, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Linq, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Runtime, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
```
```sh
refdump /tmp/ExcelVBAInspect.dll -g
```
```text
ExcelVBAInspect, Version=1.0.0.0, Culture=neutral, PublicKeyToken=null
/tmp/ExcelVBAInspect.dll
OfficeIMO.Core, Version=3.6.1.0, Culture=neutral, PublicKeyToken=null
OfficeIMO.Excel, Version=3.6.1.0, Culture=neutral, PublicKeyToken=null
System.Collections, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.CommandLine, Version=2.0.0.0, Culture=neutral, PublicKeyToken=31bf3856ad364e35
System.Console, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Linq, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Runtime, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
```
```sh
docker cp $IMAGE:/app/OfficeIMO.Excel.dll .
docker cp OfficeIMO.Excel.dll dotnet:/tmp
```
```sh
refdump /tmp/OfficeIMO.Excel.dll -g
```
```text
OfficeIMO.Excel, Version=3.6.1.0, Culture=neutral, PublicKeyToken=null
/tmp/OfficeIMO.Excel.dll
DocumentFormat.OpenXml, Version=3.5.1.0, Culture=neutral, PublicKeyToken=8fb06cb64d019a17
DocumentFormat.OpenXml.Framework, Version=3.5.1.0, Culture=neutral, PublicKeyToken=8fb06cb64d019a17
OfficeIMO.Core, Version=3.6.1.0, Culture=neutral, PublicKeyToken=null
System.Collections, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Collections.Concurrent, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.ComponentModel.Primitives, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.ComponentModel.TypeConverter, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Data.Common, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.IO.Compression, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b77a5c561934e089
System.IO.Compression.ZipFile, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b77a5c561934e089
System.IO.Packaging, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Linq, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Linq.Expressions, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Memory, Version=8.0.0.0, Culture=neutral, PublicKeyToken=cc7b13ffcd2ddd51
System.Net.Http, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Net.Primitives, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Runtime, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Runtime.InteropServices, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Runtime.Intrinsics, Version=8.0.0.0, Culture=neutral, PublicKeyToken=cc7b13ffcd2ddd51
System.Runtime.Numerics, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Runtime.Serialization.Primitives, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Security.Cryptography, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Text.Encoding.CodePages, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Text.Encoding.Extensions, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Text.Encodings.Web, Version=8.0.0.0, Culture=neutral, PublicKeyToken=cc7b13ffcd2ddd51
System.Text.Json, Version=8.0.0.0, Culture=neutral, PublicKeyToken=cc7b13ffcd2ddd51
System.Text.RegularExpressions, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Threading, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Threading.Tasks.Parallel, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Xml.ReaderWriter, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
System.Xml.XDocument, Version=8.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
```
### Fixtures
|Fixture|Contents|Extraction target|
|-------|--------|-----------------|
|`basic.accdb`|One table, one form|Object inventory|
|`broken.accdb`|Module, Database with error|Object inventory|
|`vba.accdb`|Standard module, functions|VBA source|
|`references.accdb`|VBA project references|GUIDs, versions, paths|
|`controls.accdb`|Form with textbox, button, label|Control metadata|
|`queries.accdb`|Select, parameter, action queries|Query definitions|
|`relationships.accdb`|Two related tables|Relationship metadata|
The generator script can run from Powershell ISE or in console
```powershell
. .\generate_fixture.ps1
```
```sh
export IMAGE=test-access
export WORKDIR=$(echo ${USERPROFILE}| sed 's|\\|/|g;s|c:|/c|i')/data
export WORKDIR=/c/Users/${USERNAME}/data
cp ~/Downloads/generated-fixture.accdb ${WORKDIR}/application.accdb
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect
```
```text
export IMAGE=test
export WORKDIR=$(echo ${USERPROFILE}| sed 's|\\|/|g;s|c:|/c|i')/data
export WORKDIR=/c/Users/${USERNAME}/data
cp application.accdb ${WORKDIR}
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect
```
```text
Created: C:\Users\sergueik\AppData\Local\Temp\generated-fixture.accdb
```
when run this pops the confirmation from Access applicaton:
![Capture Confirmation](screenshots/capture-confirmation.png) litreally offering
```text
Save As
Module Name:
FixtureModule
```
and refusing to close until confirmed. Confirm the dialog. The notes below apply to when the dialog is not confirmed but `msaccess.exe` is forcibly closed
the file is locked
```cmd
pushd %TEMP%
copy generated-fixture.accdb e:\
The process cannot access the file because it is being used by another process.
        0 fimle(s) copied.
```
killing the Access makes file possible to copy, and opening  it again confirms it is still featuring FixtureTable and Form1
![Capure Access](screenshots/capture-access.png)
but the file is probably corrupt:
```sh
base64 -d < fixtures/broken.accdb.base64 > $WORKDIR/broken.accdb
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect broken.accdb --extract Modules --extract Forms --extract Forms  --extract Queries
```
```text
File: /data/broken.accdb
Extract: 4 targets
Unhandled exception: System.IO.InvalidDataException: Native Access table row count disagrees with its owned live records.
   at OfficeIMO.Access.AccessNativeRowCursor.ReadCore(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeRowCursor.cs:line 46
   at OfficeIMO.Access.AccessNativeRowCursor.Read(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeRowCursor.cs:line 31
   at OfficeIMO.Access.AccessNativeDatabase.ReadAceStorage(AccessNativeTable table, Dictionary`2 streams, CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeDatabase.ApplicationStorage.cs:line 21
   at OfficeIMO.Access.AccessNativeDatabase.ReadApplicationStorage(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeDatabase.ApplicationStorage.cs:line 11
   at OfficeIMO.Access.AccessNativeDatabase.LoadApplicationObjects(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeDatabase.Application.cs:line 17
   at OfficeIMO.Access.AccessNativeDatabase.LoadCatalog(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeDatabase.Catalog.cs:line 71
   at OfficeIMO.Access.AccessDocument.FromBytes(Byte[] bytes, AccessLoadOptions options, CancellationToken cancellationToken, String path) in /_/OfficeIMO.Access/AccessDocument.Lifecycle.cs:line 54
   at OfficeIMO.Access.AccessDocument.Load(String path, AccessLoadOptions options, CancellationToken cancellationToken) in /_/OfficeIMO.Access/AccessDocument.Lifecycle.cs:line 64
   at AccessVBAInspect.Program.InspectFiles(FileInfo[] files, ExtractionTarget[] targets) in /source/AccessVBAInspect/Program.cs:line 25
   at AccessVBAInspect.Program.<>c__DisplayClass1_0.<Main>b__0(ParseResult parseResult) in /source/AccessVBAInspect/Program.cs:line 70
   at System.CommandLine.Invocation.AnonymousSynchronousCommandLineAction.Invoke(ParseResult parseResult)
   at System.CommandLine.Invocation.InvocationPipeline.Invoke(ParseResult parseResult)
Status: Error
```
alternatively
```sh
base64 -d < fixtures/broken.accdb.base64 > $WORKDIR/broken.accdb
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect broken.accdb --extract Modules --extract Forms --extract Forms  --extract Queries
```
```text
File: /data/broken.accdb
Extract: 4 targets
Unhandled exception: System.InvalidOperationException: Failed to calculate the result.
 ---> System.IO.InvalidDataException: Native Access table row count disagrees with its owned live records.
   at OfficeIMO.Access.AccessNativeRowCursor.ReadCore(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeRowCursor.cs:line 46
   at OfficeIMO.Access.AccessNativeRowCursor.Read(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeRowCursor.cs:line 31
   at OfficeIMO.Access.AccessNativeDatabase.ReadAceStorage(AccessNativeTable table, Dictionary`2 streams, CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeDatabase.ApplicationStorage.cs:line 21
   at OfficeIMO.Access.AccessNativeDatabase.ReadApplicationStorage(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeDatabase.ApplicationStorage.cs:line 11
   at OfficeIMO.Access.AccessNativeDatabase.LoadApplicationObjects(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeDatabase.Application.cs:line 17
   at OfficeIMO.Access.AccessNativeDatabase.LoadCatalog(CancellationToken cancellation) in /_/OfficeIMO.Access/Native/AccessNativeDatabase.Catalog.cs:line 71
   at OfficeIMO.Access.AccessDocument.FromBytes(Byte[] bytes, AccessLoadOptions options, CancellationToken cancellationToken, String path) in /_/OfficeIMO.Access/AccessDocument.Lifecycle.cs:line 54
   at OfficeIMO.Access.AccessDocument.Load(String path, AccessLoadOptions options, CancellationToken cancellationToken) in /_/OfficeIMO.Access/AccessDocument.Lifecycle.cs:line 64
   at AccessVBAInspect.Program.InspectFiles(FileInfo[] files, ExtractionTarget[] targets) in /source/AccessVBAInspect/Program.cs:line 29
   --- End of inner exception stack trace ---
   at AccessVBAInspect.Program.InspectFiles(FileInfo[] files, ExtractionTarget[] targets) in /source/AccessVBAInspect/Program.cs:line 59
   at AccessVBAInspect.Program.<>c__DisplayClass1_0.<Main>b__0(ParseResult parseResult) in /source/AccessVBAInspect/Program.cs:line 83
   at System.CommandLine.Invocation.AnonymousSynchronousCommandLineAction.Invoke(ParseResult parseResult)
   at System.CommandLine.Invocation.InvocationPipeline.Invoke(ParseResult parseResult)
Status: Error
```
after repair and compact in Access the error disappears
```sh
docker run --rm --name $IMAGE -it -w  /source/AccessVBAInspect -v /c/Users/$USERNAME/data:/source/AccessVBAInspect test-access /app/AccessVBAInspect
```
```text
Form1:
Forms/0/Blob: 1616 bytes
Forms/0/TypeInfo: 68 bytes
Forms/0/BlobDelta: 0 bytes
Forms/0/PropData: 13 bytes
stdole: *\G{00020430-0000-0000-C000-000000000046}#2.0#0#C:\Windows\System32\stdole2.tlb#OLE Automation
DAO: *\G{4AC9E1DA-5BAD-4AC7-86E3-24F4CDCECA28}#c.0#0#C:\Program Files\Common Files\Microsoft Shared\OFFICE15\ACEDAO.DLL#Microsoft Office 15.0 Access database engine Object Library
```
```sh
export WORKDIR=/c/Users/${USERNAME}/data
curl -skLo $WORKDIR/Access_Example_VBA.accdb https://github.com/Access-projects/Access-examples/raw/refs/heads/master/Access_Example_VBA.accdb
```
```text
Access-examples/raw/refs/heads/master/Access_Example_VBA.accdb
```
```sh
ls -hl $WORKDIR/Access_Example_VBA.accdb
```
```text
-rw-r--r-- 1 kouzm 197609 3.3M Nov 29 18:19 /c/Users/kouzm/Data/Access_Example_VBA.accdb
```
```sh
file $WORKDIR/Access_Example_VBA.accdb
```
```text
Access_Example_VBA.accdb: Microsoft Access Database
```
```sh
export IMAGE=test-access
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/AccessVBAInspect Access_Example_VBA.accdb --extract Modules --extract Forms --extract Forms  --extract Queries | tee result.txt
```
or run Program version:
```cmd
cd program\Program\bin\Debug
copy %USERPROFILE%\Data\Access_Example_VBA.accdb .
.\AccessVBAInspect.exe -inputfile=Access_Example_VBA.accdb -extract=Forms,Modules,Queries 2> result.txt
```
```text
Opened 1977 bytes: 254 streams
33 Modules:
Attribute VB_Name = "modFileFunctions"
Option Compare Database
'--------------------------------------------------------------------------------------------------------------------
' Purpose:              Creates a filter string from the passed in arguments.
'
' Ver.  Date            Author              Details
' 1.00  01-JAN-2001     Microsoft           Initial version.
'--------------------------------------------------------------------------------------------------------------------
Option Explicit
'API Functions
Private Declare Function GetOpenFileName Lib "comdlg32.dll" Alias _
    "GetOpenFileNameA" (pOpenfilename As OPENFILENAME) As Boolean
...
// 10K omitted
59 Queries:
Query: ~sq_c220_Location_List_dst~sq_ccboTRAP_TYPE_ID
SELECT TRAP_TYPE_TB.TRAP_TYPE_ID, TRAP_TYPE_TB.TRAP_TYPE_NAME
FROM [TRAP_TYPE_TB]
ORDER BY TRAP_TYPE_TB.TRAP_TYPE_NAME;
Query: ~sq_czzz210_Trap_Pull_Data_Entry_frm~sq_csfr211_Pull_List_sfr
SELECT TRAP_PULL_TB.*
FROM [TRAP_PULL_TB]
WHERE (((TRAP_PULL_TB.TRAP_PULL_DATE)=Forms![210_Trap_Pull_dst]!txtTRAP_PULL_DATE));
Query: ~sq_d510~sq_dChild52
SQL unavailable
Query: ~sq_d510~sq_dChild55
SQL unavailable
...
13 Forms:
001_About_frm:
Forms/12/Blob: 167568 bytes
Forms/12/PropData: 22 bytes
Forms/12/TypeInfo: 620 bytes
Forms/12/BlobDelta: 0 bytes
002_Splash_Screen_frm:
Forms/8/Blob: 160169 bytes
Forms/8/PropData: 22 bytes
Forms/8/TypeInfo: 217 bytes
Forms/8/BlobDelta: 0 bytes
...
```
### Build Console Appication
```sh
curl -skLo ~/Downloads/OfficeIMO.Access.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Access.3.6.2.nupkg
curl -skLo ~/Downloads/OfficeIMO.Core.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Core.3.6.2.nupkg
curl -skLo ~/Downloads/OfficeIMO.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.3.6.2.nupkg
```
```sh
curl -skLo ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg https://globalcdn.nuget.org/packages/officeimo.excel.3.6.2.nupkg?packageVersion=3.6.2
```
```sh
unzip -ql ~/Downloads/OfficeIMO.Access.3.6.2.nupkg
```
```text
  Length      Date    Time    Name
---------  ---------- -----   ----
      483  2026-11-06 10:53   _rels/.rels
     1463  2026-11-06 10:53   OfficeIMO.Access.nuspec
     4670  2026-11-05 10:20   CAPABILITIES.md
     6956  2026-11-05 10:20   OfficeIMO.png
    17606  2026-11-05 10:20   README.md
    29896  2026-11-05 10:20   SUPPORT.md
     5705  2026-11-05 10:20   operations.json
     1084  2026-11-05 10:21   Licenses/Polyfill-LICENSE.txt
   291808  2026-11-06 09:53   lib/net10.0/OfficeIMO.Access.dll
    84341  2026-11-06 09:53   lib/net10.0/OfficeIMO.Access.xml
   297440  2026-11-06 09:53   lib/net472/OfficeIMO.Access.dll
    84341  2026-11-06 09:53   lib/net472/OfficeIMO.Access.xml
   291808  2026-11-06 09:53   lib/net8.0/OfficeIMO.Access.dll
    84341  2026-11-06 09:53   lib/net8.0/OfficeIMO.Access.xml
   296928  2026-11-06 09:53   lib/netstandard2.0/OfficeIMO.Access.dll
    84341  2026-11-06 09:53   lib/netstandard2.0/OfficeIMO.Access.xml
      780  2026-11-06 10:53   [Content_Types].xml
      783  2026-11-06 10:53   package/services/metadata/core-properties/nuget.psmdcp
    13114  2026-11-06 11:04   .signature.p7s
```
```sh
file ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg
```
```text
OfficeIMO.Excel.3.6.2.nupkg: Microsoft OOXML
```
```
curl -skLo ~/Downloads/microsoft.bcl.asyncinterfaces.10.0.9.nupkg https://globalcdn.nuget.org/packages/microsoft.bcl.asyncinterfaces.10.0.9.nupkg?packageVersion=10.0.9
unzip -ql ~/Downloads/microsoft.bcl.asyncinterfaces.10.0.9.nupkg
mkdir program/packages/microsoft.bcl.asyncinterfaces.10.0.9
unzip -qu ~/Downloads/microsoft.bcl.asyncinterfaces.10.0.9.nupkg lib/net462/Microsoft.Bcl.AsyncInterfaces.* -d program/packages/microsoft.bcl.asyncinterfaces.10.0.9/
```
```sh
pushd program/excel
curl -skLo ~/Downloads/documentformat.openxml.framework.3.5.1.nupkg https://globalcdn.nuget.org/packages/documentformat.openxml.framework.3.5.1.nupkg?packageVersion=3.5.1
mkdir -p  ../packages/documentformat.openxml.framework.3.5.1
unzip -qu ~/Downloads/documentformat.openxml.framework.3.5.1.nupkg lib/net46/DocumentFormat.OpenXml.Framework.* -d ../packages/documentformat.openxml.framework.3.5.1
```
```sh
curl -skLo ~/Downloads/documentformat.openxml.3.5.1.nupkg https://globalcdn.nuget.org/packages/documentformat.openxml.3.5.1.nupkg?packageVersion=3.5.1
unzip -ql ~/Downloads/documentformat.openxml.3.5.1.nupkg
mkdir -p  ../packages/documentformat.openxml.3.5.1
unzip -qu ~/Downloads/documentformat.openxml.3.5.1.nupkg lib/net46/DocumentFormat.OpenXml.* -d ../packages/documentformat.openxml.3.5.1/
```
```
curl -skLo ~/Downloads/system.runtime.compilerservices.unsafe.6.1.0.nupkg  https://globalcdn.nuget.org/packages/system.runtime.compilerservices.unsafe.6.1.0.nupkg?packageVersion=6.1.0
mkdir -p ../packages/system.runtime.compilerservices.unsafe.6.1.0
unzip -ql ~/Downloads/system.runtime.compilerservices.unsafe.6.1.0.nupkg
unzip -qu ~/Downloads/system.runtime.compilerservices.unsafe.6.1.0.nupkg lib/net462/System.Runtime.CompilerServices.Unsafe.* program/packages//system.runtime.compilerservices.unsafe.6.1.0/
```
```powershell
[Reflection.AssemblyName]::GetAssemblyName(((resolve-path -path '.').path + ".\System.Runtime.CompilerServices.Unsafe.dll" )).FullName
```
```text
System.Runtime.CompilerServices.Unsafe, Version=6.0.1.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a
```
combine with the needed info from exception:
```text
System.IO.FileLoadException: Could not load file or
assembly 'Microsoft.Bcl.AsyncInterfaces, Version=10.0.0.9, Culture=neutral, PublicKeyToken=cc7b13ffcd2ddd51'
or one of its dependencies.
The located assembly's manifest definition does not match the assembly reference.
(Exception from HRESULT: 0x80131040)
```
```text
 curl -kLo ~/Downloads/microsoft.bcl.asyncinterfaces.10.0.9.nupkg https://globalcdn.nuget.org/packages/microsoft.bcl.asyncinterfaces.10.0.9.nupkg?packageVersion=10.0.9
 curl -skL https://globalcdn.nuget.org/packages/microsoft.bcl.asyncinterfaces.10.0.9.nupkg?packageVersion=10.0.9
 curl -skLo ~/Downloads/OfficeIMO.3.6.0.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.0/OfficeIMO.3.6.0.nupkg
 curl -skLo ~/Downloads/OfficeIMO.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.3.6.2.nupkg
 curl -skLo ~/Downloads/OfficeIMO.Access.3.6.0.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.0/OfficeIMO.Access.3.6.0.nupkg
 curl -skLo ~/Downloads/OfficeIMO.Access.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Access.3.6.2.nupkg
 curl -skLo ~/Downloads/OfficeIMO.Core.3.6.0.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.0/OfficeIMO.Core.3.6.0.nupkg
 curl -skLo ~/Downloads/OfficeIMO.Core.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Core.3.6.2.nupkg
 curl -skLo ~/Downloads/OfficeIMO.Excel.3.2.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.2.2/OfficeIMO.Excel.3.2.2.nupkg
 curl -skLo ~/Downloads/OfficeIMO.Excel.3.2.2.nupkg https://globalcdn.nuget.org/packages/officeimo.excel.3.2.2.nupkg?packageVersion=3.2.2
 curl -skLo ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg https://globalcdn.nuget.org/packages/officeimo.excel.3.6.2.nupkg?packageVersion=3.6.2
 curl -skLo ~/Downloads/microsoft.bcl.asyncinterfaces.10.0.9.nupkg https://globalcdn.nuget.org/packages/microsoft.bcl.asyncinterfaces.10.0.9.nupkg?packageVersion=10.0.9
 curl -skLo ~/Downloads/microsoft.bcl.asyncinterfaces.11.0.0.nupkg https://globalcdn.nuget.org/packages/microsoft.bcl.asyncinterfaces.11.0.0.nupkg?packageVersion=11.0.0
 curl -skLo ~/Downloads/system.threading.tasks.extensions.4.3.0.nupkg https://globalcdn.nuget.org/packages/system.threading.tasks.extensions.4.3.0.nupkg?packageVersion=4.3.0
 curl -skLo ~/Downloads/system.threading.tasks.extensions.4.6.3.nupkg https://globalcdn.nuget.org/packages/system.threading.tasks.extensions.4.6.3.nupkg?packageVersion=4.6.3
 curl ~/Downloads/Microsoft.Bcl.AsyncInterfaces-10.0.9.nuget -skLo https://globalcdn.nuget.org/packages/microsoft.bcl.asyncinterfaces.10.0.9.nupkg?packageVersion=10.0.9
 curl ~/Downloads/Microsoft.Bcl.AsyncInterfaces-10.0.9.nuget -skLo https://www.nuget.org/api/v2/package/Microsoft.Bcl.AsyncInterfaces/10.0.9
 grep -r curl .. --include 'README*' | grep status
 grep -r curl .. --include 'docker*' | grep code
 grep -r curl .. --include 'docker*' | grep status
 grep -r curl .. --include docker*' | grep status
```
to have the `App.config` (with all standard DOM required) :
```xml
<?xml version="1.0" encoding="utf-8"?>
<configuration>
  <startup>
    <supportedRuntime version="v4.0" sku=".NETFramework,Version=v4.7.2"/>
  </startup>
  <runtime>
    <assemblyBinding xmlns="urn:schemas-microsoft-com:asm.v1">
      <dependentAssembly>
        <assemblyIdentity name="Microsoft.Bcl.AsyncInterfaces" publicKeyToken="cc7b13ffcd2ddd51" culture="neutral"/>
        <bindingRedirect oldVersion="0.0.0.0-10.0.0.9" newVersion="10.0.0.9"/>
      </dependentAssembly>
      <dependentAssembly>
        <assemblyIdentity name="System.Runtime.CompilerServices.Unsafe" publicKeyToken="b03f5f7f11d50a3a" culture="neutral"/>
        <bindingRedirect oldVersion="0.0.0.0-6.0.3.0" newVersion="6.0.1.0"/>
      </dependentAssembly>
    </assemblyBinding>
  </runtime>
</configuration>
```
```sh
pushd program/access
popd
pushd program/excel
rm -fr ../packages/OfficeIMO*
mkdir -p ../packages/{OfficeIMO.Access,OfficeIMO.Core,OfficeIMO}.3.6.2
mkdir -p ../packages/OfficeIMO.Excel.3.6.2
unzip -u ~/Downloads/OfficeIMO.Access.3.6.2.nupkg lib/net472/OfficeIMO.Access.dll -d ../packages/OfficeIMO.Access.3.6.2
unzip -u ~/Downloads/OfficeIMO.3.6.2.nupkg lib/net472/OfficeIMO.dll -d ../packages/OfficeIMO.3.6.2
unzip -u ~/Downloads/OfficeIMO.Core.3.6.2.nupkg lib/net472/OfficeIMO.Core.dll -d ../packages/OfficeIMO.Core.3.6.2
unzip -u ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg lib/net472/OfficeIMO.Excel.dll -d ../packages/OfficeIMO.Excel.3.6.2
find ../packages -type f
```
```
../packages/NUnit.2.6.4/lib/nunit.framework.dll
../packages/NUnit.2.6.4/lib/nunit.framework.xml
../packages/NUnit.2.6.4/license.txt
../packages/NUnit.2.6.4/NUnit.2.6.4.nupkg
../packages/OfficeIMO.3.6.0/lib/net472/OfficeIMO.dll
../packages/OfficeIMO.Access.3.6.0/lib/net472/OfficeIMO.Access.dll
../packages/OfficeIMO.Core.3.6.0/lib/net472/OfficeIMO.Core.dll
../packages/OfficeIMO.Excel.3.6.1/lib/net472/OfficeIMO.Excel.dll
../packages/repositories.config
```
Run in console, or in debugger
```cmd
AccessVBAInspect.exe -help
```
```text
Usage: AccessVBAInspect -extract=[Modules,Forms,Queries,References] -inputfile=<filename> -outputfile=<filename>
```
```cmd
AccessVBAInspect.exe -inputfilename=application.accdb -extract=Modules,Forms,Queries
```
```text
Opened 1079 bytes: 16 streams
Modules:
Attribute VB_Name = "FixtureModule"
Option Compare Database
Option Compare Database
Option Explicit
Public Function FixtureValue() As Long
  FixtureValue = 42
End Function
Public Function FixtureDescription() As String
  FixtureDescription = "Generated by PowerShell COM automation"
End Function
stdole: *\G{00020430-0000-0000-C000-000000000046}#2.0#0#C:\Windows\System32\stdole2.tlb#OLE Automation
DAO: *\G{4AC9E1DA-5BAD-4AC7-86E3-24F4CDCECA28}#c.0#0#C:\Program Files\Common Files\Microsoft Shared\OFFICE15\ACEDAO.DLL#Microsoft Office 15.0 Access database engine Object Library
Forms:
Form1:
Forms/0/Blob: 1788 bytes
Forms/0/TypeInfo: 123 bytes
Forms/0/BlobDelta: 0 bytes
Forms/0/PropData: 13 bytes
Queries:
Query: qdfNew
SELECT Id, FixtureName, FixtureValue
FROM [FixtureTable];
Query: ~sq_fForm1
SQL unavailable
```
```sh
export IMAGE=test-excel
docker run -it -w /data -v ${WORKDIR}:/data $IMAGE /app/ExcelVBAInspect --help
```
```text
Description:
  Examine Excel files. Extract VBA Modules and Macros
Usage:
  ExcelVBAInspect <files>... [options]
Arguments:
  <files>  Excel files to examine
Options:
  --extract <extract>  Content to extract. Accepted values: Modules,Macros
  -?, -h, --help       Show help and usage information
  --version            Show version information
Status: Success
```
```sh
export IMAGE=test-excel
docker build --build-arg APP=ExcelVBAInspect -f Dockerfile.app -t $IMAGE .
```
> NOTE: after the `dotnet restore` - the tool internally resolves all transient dependencies producing an unimpressively looking:
```text
anglesharp.css/1.1.3/lib/net8.0/AngleSharp.Css.dll
anglesharp/1.8.3/lib/net8.0/AngleSharp.dll
dbaclientx.dbf/1.0.12/lib/net8.0/DbaClientX.Dbf.dll
documentformat.openxml.framework/3.5.1/lib/net8.0/DocumentFormat.OpenXml.Framework.dll
documentformat.openxml/3.5.1/lib/net8.0/DocumentFormat.OpenXml.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Antiforgery.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Authentication.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Authentication.BearerToken.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Authentication.Cookies.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Authentication.Core.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Authentication.OAuth.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Authentication.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Authorization.Policy.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Authorization.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Components.Authorization.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Components.Endpoints.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Components.Forms.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Components.Server.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Components.Web.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Components.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Connections.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.CookiePolicy.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Cors.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Cryptography.Internal.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Cryptography.KeyDerivation.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.DataProtection.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.DataProtection.Extensions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.DataProtection.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Diagnostics.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Diagnostics.HealthChecks.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Diagnostics.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.HostFiltering.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Hosting.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Hosting.Server.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Hosting.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Html.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Http.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Http.Connections.Common.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Http.Connections.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Http.Extensions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Http.Features.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Http.Results.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Http.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.HttpLogging.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.HttpOverrides.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.HttpsPolicy.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Identity.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Localization.Routing.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Localization.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Metadata.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.ApiExplorer.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.Core.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.Cors.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.DataAnnotations.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.Formatters.Json.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.Formatters.Xml.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.Localization.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.Razor.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.RazorPages.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.TagHelpers.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.ViewFeatures.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Mvc.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.OutputCaching.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.RateLimiting.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Razor.Runtime.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Razor.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.RequestDecompression.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.ResponseCaching.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.ResponseCaching.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.ResponseCompression.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Rewrite.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Routing.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Routing.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Server.HttpSys.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Server.IIS.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Server.IISIntegration.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Server.Kestrel.Core.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Server.Kestrel.Transport.NamedPipes.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Server.Kestrel.Transport.Quic.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Server.Kestrel.Transport.Sockets.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Server.Kestrel.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.Session.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.SignalR.Common.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.SignalR.Core.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.SignalR.Protocols.Json.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.SignalR.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.StaticFiles.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.WebSockets.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.WebUtilities.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.AspNetCore.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Caching.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Caching.Memory.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.Binder.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.CommandLine.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.EnvironmentVariables.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.FileExtensions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.Ini.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.Json.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.KeyPerFile.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.UserSecrets.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.Xml.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Configuration.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.DependencyInjection.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.DependencyInjection.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Diagnostics.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Diagnostics.HealthChecks.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Diagnostics.HealthChecks.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Diagnostics.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Features.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.FileProviders.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.FileProviders.Composite.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.FileProviders.Embedded.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.FileProviders.Physical.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.FileSystemGlobbing.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Hosting.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Hosting.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Http.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Identity.Core.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Identity.Stores.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Localization.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Localization.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Logging.Abstractions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Logging.Configuration.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Logging.Console.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Logging.Debug.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Logging.EventLog.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Logging.EventSource.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Logging.TraceSource.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Logging.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.ObjectPool.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Options.ConfigurationExtensions.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Options.DataAnnotations.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Options.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.Primitives.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Extensions.WebEncoders.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.JSInterop.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Net.Http.Headers.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.EventLog.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.Pipelines.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.Pkcs.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.Xml.dll
microsoft.aspnetcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.RateLimiting.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.CSharp.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.VisualBasic.Core.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.VisualBasic.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Win32.Primitives.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/Microsoft.Win32.Registry.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.AppContext.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Buffers.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Collections.Concurrent.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Collections.Immutable.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Collections.NonGeneric.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Collections.Specialized.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Collections.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ComponentModel.Annotations.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ComponentModel.DataAnnotations.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ComponentModel.EventBasedAsync.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ComponentModel.Primitives.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ComponentModel.TypeConverter.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ComponentModel.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Configuration.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Console.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Core.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Data.Common.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Data.DataSetExtensions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Data.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.Contracts.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.Debug.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.DiagnosticSource.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.FileVersionInfo.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.Process.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.StackTrace.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.TextWriterTraceListener.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.Tools.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.TraceSource.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Diagnostics.Tracing.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Drawing.Primitives.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Drawing.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Dynamic.Runtime.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Formats.Asn1.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Formats.Tar.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Globalization.Calendars.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Globalization.Extensions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Globalization.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.Compression.Brotli.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.Compression.FileSystem.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.Compression.ZipFile.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.Compression.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.FileSystem.AccessControl.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.FileSystem.DriveInfo.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.FileSystem.Primitives.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.FileSystem.Watcher.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.FileSystem.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.IsolatedStorage.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.MemoryMappedFiles.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.Pipes.AccessControl.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.Pipes.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.UnmanagedMemoryStream.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.IO.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Linq.Expressions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Linq.Parallel.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Linq.Queryable.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Linq.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Memory.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Http.Json.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Http.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.HttpListener.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Mail.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.NameResolution.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.NetworkInformation.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Ping.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Primitives.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Quic.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Requests.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Security.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.ServicePoint.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.Sockets.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.WebClient.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.WebHeaderCollection.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.WebProxy.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.WebSockets.Client.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.WebSockets.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Net.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Numerics.Vectors.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Numerics.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ObjectModel.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Private.CoreLib.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Private.DataContractSerialization.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Private.Uri.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Private.Xml.Linq.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Private.Xml.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.DispatchProxy.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.Emit.ILGeneration.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.Emit.Lightweight.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.Emit.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.Extensions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.Metadata.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.Primitives.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.TypeExtensions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Reflection.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Resources.Reader.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Resources.ResourceManager.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Resources.Writer.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.CompilerServices.Unsafe.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.CompilerServices.VisualC.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Extensions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Handles.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.InteropServices.JavaScript.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.InteropServices.RuntimeInformation.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.InteropServices.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Intrinsics.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Loader.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Numerics.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Serialization.Formatters.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Serialization.Json.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Serialization.Primitives.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Serialization.Xml.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.Serialization.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Runtime.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.AccessControl.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Claims.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.Algorithms.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.Cng.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.Csp.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.Encoding.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.OpenSsl.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.Primitives.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.X509Certificates.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Cryptography.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Principal.Windows.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.Principal.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.SecureString.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Security.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ServiceModel.Web.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ServiceProcess.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Text.Encoding.CodePages.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Text.Encoding.Extensions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Text.Encoding.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Text.Encodings.Web.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Text.Json.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Text.RegularExpressions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.Channels.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.Overlapped.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.Tasks.Dataflow.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.Tasks.Extensions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.Tasks.Parallel.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.Tasks.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.Thread.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.ThreadPool.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.Timer.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Threading.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Transactions.Local.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Transactions.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.ValueTuple.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Web.HttpUtility.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Web.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Windows.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.Linq.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.ReaderWriter.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.Serialization.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.XDocument.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.XPath.XDocument.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.XPath.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.XmlDocument.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.XmlSerializer.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.Xml.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/System.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/WindowsBase.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/mscorlib.dll
microsoft.netcore.app.runtime.linux-musl-x64/8.0.34/runtimes/linux-musl-x64/lib/net8.0/netstandard.dll
officeimo.archives/3.6.1/lib/net8.0/OfficeIMO.Archives.dll
officeimo.asciidoc.markdown/3.6.1/lib/net8.0/OfficeIMO.AsciiDoc.Markdown.dll
officeimo.asciidoc/3.6.1/lib/net8.0/OfficeIMO.AsciiDoc.dll
officeimo.chm/3.6.1/lib/net8.0/OfficeIMO.Chm.dll
officeimo.core/3.6.1/lib/net8.0/OfficeIMO.Core.dll
officeimo.csv/3.6.1/lib/net8.0/OfficeIMO.CSV.dll
officeimo.djvu/3.6.1/lib/net8.0/OfficeIMO.DjVu.dll
officeimo.docbook/3.6.1/lib/net8.0/OfficeIMO.DocBook.dll
officeimo.email.html/3.6.1/lib/net8.0/OfficeIMO.Email.Html.dll
officeimo.email/3.6.1/lib/net8.0/OfficeIMO.Email.dll
officeimo.epub/3.6.1/lib/net8.0/OfficeIMO.Epub.dll
officeimo.excel.pdf/3.6.1/lib/net8.0/OfficeIMO.Excel.Pdf.dll
officeimo.excel/3.6.1/lib/net8.0/OfficeIMO.Excel.dll
officeimo.html.anglesharp/3.6.1/lib/net8.0/OfficeIMO.Html.AngleSharp.dll
officeimo.html.core/3.6.1/lib/net8.0/OfficeIMO.Html.Core.dll
officeimo.html.pdf/3.6.1/lib/net8.0/OfficeIMO.Html.Pdf.dll
officeimo.html.rtf/3.6.1/lib/net8.0/OfficeIMO.Html.Rtf.dll
officeimo.html/3.6.1/lib/net8.0/OfficeIMO.Html.dll
officeimo.iwork/3.6.1/lib/net8.0/OfficeIMO.IWork.dll
officeimo.latex.markdown/3.6.1/lib/net8.0/OfficeIMO.Latex.Markdown.dll
officeimo.latex/3.6.1/lib/net8.0/OfficeIMO.Latex.dll
officeimo.markdown.html/3.6.1/lib/net8.0/OfficeIMO.Markdown.Html.dll
officeimo.markdown.pdf/3.6.1/lib/net8.0/OfficeIMO.Markdown.Pdf.dll
officeimo.markdown/3.6.1/lib/net8.0/OfficeIMO.Markdown.dll
officeimo.mhtml/3.6.1/lib/net8.0/OfficeIMO.Mhtml.dll
officeimo.ocr/3.6.1/lib/net8.0/OfficeIMO.Ocr.dll
officeimo.onenote.markdown/3.6.1/lib/net8.0/OfficeIMO.OneNote.Markdown.dll
officeimo.onenote/3.6.1/lib/net8.0/OfficeIMO.OneNote.dll
officeimo.opendocument/3.6.1/lib/net8.0/OfficeIMO.OpenDocument.dll
officeimo.opml/3.6.1/lib/net8.0/OfficeIMO.Opml.dll
officeimo.pdf.excel/3.6.1/lib/net8.0/OfficeIMO.Pdf.Excel.dll
officeimo.pdf.ocr/3.6.1/lib/net8.0/OfficeIMO.Pdf.Ocr.dll
officeimo.pdf.powerpoint/3.6.1/lib/net8.0/OfficeIMO.Pdf.PowerPoint.dll
officeimo.pdf.word/3.6.1/lib/net8.0/OfficeIMO.Pdf.Word.dll
officeimo.pdf/3.6.1/lib/net8.0/OfficeIMO.Pdf.dll
officeimo.powerpoint.html/3.6.1/lib/net8.0/OfficeIMO.PowerPoint.Html.dll
officeimo.powerpoint.pdf/3.6.1/lib/net8.0/OfficeIMO.PowerPoint.Pdf.dll
officeimo.powerpoint/3.6.1/lib/net8.0/OfficeIMO.PowerPoint.dll
officeimo.publisher/3.6.1/lib/net8.0/OfficeIMO.Publisher.dll
officeimo.reader.all/3.6.1/lib/net8.0/OfficeIMO.Reader.All.dll
officeimo.reader.asciidoc/3.6.1/lib/net8.0/OfficeIMO.Reader.AsciiDoc.dll
officeimo.reader.chm/3.6.1/lib/net8.0/OfficeIMO.Reader.Chm.dll
officeimo.reader.core/3.6.1/lib/net8.0/OfficeIMO.Reader.Core.dll
officeimo.reader.csv/3.6.1/lib/net8.0/OfficeIMO.Reader.Csv.dll
officeimo.reader.dbf/3.6.1/lib/net8.0/OfficeIMO.Reader.Dbf.dll
officeimo.reader.djvu/3.6.1/lib/net8.0/OfficeIMO.Reader.DjVu.dll
officeimo.reader.docbook/3.6.1/lib/net8.0/OfficeIMO.Reader.DocBook.dll
officeimo.reader.email/3.6.1/lib/net8.0/OfficeIMO.Reader.Email.dll
officeimo.reader.epub/3.6.1/lib/net8.0/OfficeIMO.Reader.Epub.dll
officeimo.reader.excel/3.6.1/lib/net8.0/OfficeIMO.Reader.Excel.dll
officeimo.reader.html/3.6.1/lib/net8.0/OfficeIMO.Reader.Html.dll
officeimo.reader.image/3.6.1/lib/net8.0/OfficeIMO.Reader.Image.dll
officeimo.reader.iwork/3.6.1/lib/net8.0/OfficeIMO.Reader.IWork.dll
officeimo.reader.json/3.6.1/lib/net8.0/OfficeIMO.Reader.Json.dll
officeimo.reader.latex/3.6.1/lib/net8.0/OfficeIMO.Reader.Latex.dll
officeimo.reader.markdown/3.6.1/lib/net8.0/OfficeIMO.Reader.Markdown.dll
officeimo.reader.notebook/3.6.1/lib/net8.0/OfficeIMO.Reader.Notebook.dll
officeimo.reader.onenote/3.6.1/lib/net8.0/OfficeIMO.Reader.OneNote.dll
officeimo.reader.opendocument/3.6.1/lib/net8.0/OfficeIMO.Reader.OpenDocument.dll
officeimo.reader.opml/3.6.1/lib/net8.0/OfficeIMO.Reader.Opml.dll
officeimo.reader.pdf/3.6.1/lib/net8.0/OfficeIMO.Reader.Pdf.dll
officeimo.reader.powerpoint/3.6.1/lib/net8.0/OfficeIMO.Reader.PowerPoint.dll
officeimo.reader.publisher/3.6.1/lib/net8.0/OfficeIMO.Reader.Publisher.dll
officeimo.reader.rtf/3.6.1/lib/net8.0/OfficeIMO.Reader.Rtf.dll
officeimo.reader.subtitles/3.6.1/lib/net8.0/OfficeIMO.Reader.Subtitles.dll
officeimo.reader.visio/3.6.1/lib/net8.0/OfficeIMO.Reader.Visio.dll
officeimo.reader.word/3.6.1/lib/net8.0/OfficeIMO.Reader.Word.dll
officeimo.reader.xml/3.6.1/lib/net8.0/OfficeIMO.Reader.Xml.dll
officeimo.reader.xps/3.6.1/lib/net8.0/OfficeIMO.Reader.Xps.dll
officeimo.reader.yaml/3.6.1/lib/net8.0/OfficeIMO.Reader.Yaml.dll
officeimo.reader.zip/3.6.1/lib/net8.0/OfficeIMO.Reader.Zip.dll
officeimo.rtf/3.6.1/lib/net8.0/OfficeIMO.Rtf.dll
officeimo.visio/3.6.1/lib/net8.0/OfficeIMO.Visio.dll
officeimo.word.html/3.6.1/lib/net8.0/OfficeIMO.Word.Html.dll
officeimo.word.markdown/3.6.1/lib/net8.0/OfficeIMO.Word.Markdown.dll
officeimo.word.pdf/3.6.1/lib/net8.0/OfficeIMO.Word.Pdf.dll
officeimo.word/3.6.1/lib/net8.0/OfficeIMO.Word.dll
officeimo.xps/3.6.1/lib/net8.0/OfficeIMO.Xps.dll
officeimo/3.6.1/lib/net8.0/OfficeIMO.dll
system.commandline/2.0.0/lib/net8.0/System.CommandLine.dll
system.commandline/2.0.0/lib/net8.0/zh-Hans/System.CommandLine.resources.dll
system.io.packaging/10.0.8/lib/net8.0/System.IO.Packaging.dll
system.io.packaging/8.0.1/lib/net8.0/System.IO.Packaging.dll
yamldotnet/18.0.0/lib/net8.0/YamlDotNet.dll
```
in dotnet nuget cache folder `/root/.nuget/packages`, repeated for other *target platforms*: `net10.0`,  `net472`, `netstandard2.0`,  and locales,
total of 400/700 files.
```sh
grep 'net8.0' a.txt | grep -vE '/(ru|pl|tr|cs|fr|pt-BR|ko|ja|it|es|de|zh-Hant)/' |wc
```
the nuget has a loose equivalent of Maven `<excludes>` DOM, not quite as convenient.
  - `ExcludeAssets` can suppress selected asset types from a package reference.
  - `PrivateAssets` controls whether dependencies flow to consumers; it does not remove them from the current project's dependency graph.
  - `IncludeAssets` controls which asset categories are consumed.
For example:
```xml
<PackageReference Include="Some.Package" Version="1.0.0">
  <ExcludeAssets>compile;runtime</ExcludeAssets>
</PackageReference>
```
in the `run` container the dotnet application and "vital" dependencies combiner is *"only"* 210 files
```
./OfficeIMO.Html.Pdf.dll
./OfficeIMO.Epub.dll
./OfficeIMO.Reader.Csv.dll
./OfficeIMO.Email.Html.dll
./it/System.CommandLine.resources.dll
./OfficeIMO.Word.Pdf.dll
./OfficeIMO.IWork.dll
./AngleSharp.dll
./DocumentFormat.OpenXml.dll
./OfficeIMO.Reader.DocBook.dll
./OfficeIMO.Word.Markdown.dll
./OfficeIMO.Reader.Xps.dll
./OfficeIMO.Html.Rtf.dll
./ExcelVBAInspect.pdb
./es/System.CommandLine.resources.dll
./OfficeIMO.Html.dll
./OfficeIMO.Reader.OneNote.dll
./OfficeIMO.dll
./OfficeIMO.Mhtml.dll
./OfficeIMO.Reader.Html.dll
./OfficeIMO.Pdf.Excel.dll
./DocumentFormat.OpenXml.Framework.dll
./OfficeIMO.Reader.All.dll
./OfficeIMO.Opml.dll
./OfficeIMO.Xps.dll
./OfficeIMO.Latex.Markdown.dll
./OfficeIMO.OneNote.dll
./de/System.CommandLine.resources.dll
./OfficeIMO.Reader.Core.dll
./OfficeIMO.Word.dll
./OfficeIMO.Excel.Pdf.dll
./OfficeIMO.Visio.dll
./OfficeIMO.Reader.OpenDocument.dll
./AngleSharp.Css.dll
./zh-Hans/System.CommandLine.resources.dll
./OfficeIMO.Reader.Rtf.dll
./OfficeIMO.Archives.dll
./ja/System.CommandLine.resources.dll
./OfficeIMO.Reader.AsciiDoc.dll
./OfficeIMO.Pdf.dll
./OfficeIMO.Reader.Dbf.dll
./OfficeIMO.Markdown.dll
./OfficeIMO.DocBook.dll
./OfficeIMO.Reader.Publisher.dll
./zh-Hant/System.CommandLine.resources.dll
./ExcelVBAInspect.runtimeconfig.json
./OfficeIMO.PowerPoint.Html.dll
./OfficeIMO.OpenDocument.dll
./OfficeIMO.DjVu.dll
./OfficeIMO.Pdf.PowerPoint.dll
./OfficeIMO.AsciiDoc.Markdown.dll
./OfficeIMO.Reader.Visio.dll
./ExcelVBAInspect.dll
./OfficeIMO.Rtf.dll
./OfficeIMO.Markdown.Pdf.dll
./ExcelVBAInspect.deps.json
./ko/System.CommandLine.resources.dll
./OfficeIMO.Ocr.dll
./System.CommandLine.dll
./OfficeIMO.Markdown.Html.dll
./OfficeIMO.Core.dll
./OfficeIMO.Reader.Notebook.dll
./OfficeIMO.Reader.Word.dll
./OfficeIMO.Reader.Zip.dll
./OfficeIMO.Reader.Image.dll
./OfficeIMO.Pdf.Word.dll
./OfficeIMO.CSV.dll
./DbaClientX.Dbf.dll
./fr/System.CommandLine.resources.dll
./OfficeIMO.Pdf.Ocr.dll
./ExcelVBAInspect
./pt-BR/System.CommandLine.resources.dll
./OfficeIMO.Reader.Email.dll
./OfficeIMO.PowerPoint.dll
./OfficeIMO.Reader.Xml.dll
./OfficeIMO.Reader.Chm.dll
./OfficeIMO.Reader.Yaml.dll
./OfficeIMO.Reader.DjVu.dll
./OfficeIMO.Reader.Epub.dll
./cs/System.CommandLine.resources.dll
./OfficeIMO.Reader.Excel.dll
./System.IO.Packaging.dll
./OfficeIMO.Latex.dll
./OfficeIMO.Reader.Subtitles.dll
./tr/System.CommandLine.resources.dll
./OfficeIMO.Email.dll
./OfficeIMO.OneNote.Markdown.dll
./OfficeIMO.Publisher.dll
./pl/System.CommandLine.resources.dll
./OfficeIMO.Reader.Markdown.dll
./OfficeIMO.Reader.IWork.dll
./OfficeIMO.Reader.Pdf.dll
./OfficeIMO.PowerPoint.Pdf.dll
./OfficeIMO.Excel.dll
./ru/System.CommandLine.resources.dll
./OfficeIMO.Html.AngleSharp.dll
./OfficeIMO.Reader.Opml.dll
./OfficeIMO.Reader.PowerPoint.dll
./linux-musl-x64/OfficeIMO.Html.Pdf.dll
./linux-musl-x64/OfficeIMO.Epub.dll
./linux-musl-x64/OfficeIMO.Reader.Csv.dll
./linux-musl-x64/OfficeIMO.Email.Html.dll
./linux-musl-x64/it/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Word.Pdf.dll
./linux-musl-x64/OfficeIMO.IWork.dll
./linux-musl-x64/AngleSharp.dll
./linux-musl-x64/DocumentFormat.OpenXml.dll
./linux-musl-x64/OfficeIMO.Reader.DocBook.dll
./linux-musl-x64/OfficeIMO.Word.Markdown.dll
./linux-musl-x64/OfficeIMO.Reader.Xps.dll
./linux-musl-x64/OfficeIMO.Html.Rtf.dll
./linux-musl-x64/ExcelVBAInspect.pdb
./linux-musl-x64/es/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Html.dll
./linux-musl-x64/OfficeIMO.Reader.OneNote.dll
./linux-musl-x64/OfficeIMO.dll
./linux-musl-x64/OfficeIMO.Mhtml.dll
./linux-musl-x64/OfficeIMO.Reader.Html.dll
./linux-musl-x64/OfficeIMO.Pdf.Excel.dll
./linux-musl-x64/DocumentFormat.OpenXml.Framework.dll
./linux-musl-x64/OfficeIMO.Reader.All.dll
./linux-musl-x64/OfficeIMO.Opml.dll
./linux-musl-x64/OfficeIMO.Xps.dll
./linux-musl-x64/OfficeIMO.Latex.Markdown.dll
./linux-musl-x64/OfficeIMO.OneNote.dll
./linux-musl-x64/de/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Reader.Core.dll
./linux-musl-x64/OfficeIMO.Word.dll
./linux-musl-x64/OfficeIMO.Excel.Pdf.dll
./linux-musl-x64/OfficeIMO.Visio.dll
./linux-musl-x64/OfficeIMO.Reader.OpenDocument.dll
./linux-musl-x64/AngleSharp.Css.dll
./linux-musl-x64/zh-Hans/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Reader.Rtf.dll
./linux-musl-x64/OfficeIMO.Archives.dll
./linux-musl-x64/ja/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Reader.AsciiDoc.dll
./linux-musl-x64/OfficeIMO.Pdf.dll
./linux-musl-x64/OfficeIMO.Reader.Dbf.dll
./linux-musl-x64/OfficeIMO.Markdown.dll
./linux-musl-x64/OfficeIMO.DocBook.dll
./linux-musl-x64/OfficeIMO.Reader.Publisher.dll
./linux-musl-x64/zh-Hant/System.CommandLine.resources.dll
./linux-musl-x64/ExcelVBAInspect.runtimeconfig.json
./linux-musl-x64/OfficeIMO.PowerPoint.Html.dll
./linux-musl-x64/OfficeIMO.OpenDocument.dll
./linux-musl-x64/OfficeIMO.DjVu.dll
./linux-musl-x64/OfficeIMO.Pdf.PowerPoint.dll
./linux-musl-x64/OfficeIMO.AsciiDoc.Markdown.dll
./linux-musl-x64/OfficeIMO.Reader.Visio.dll
./linux-musl-x64/ExcelVBAInspect.dll
./linux-musl-x64/OfficeIMO.Rtf.dll
./linux-musl-x64/OfficeIMO.Markdown.Pdf.dll
./linux-musl-x64/ExcelVBAInspect.deps.json
./linux-musl-x64/ko/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Ocr.dll
./linux-musl-x64/System.CommandLine.dll
./linux-musl-x64/OfficeIMO.Markdown.Html.dll
./linux-musl-x64/OfficeIMO.Core.dll
./linux-musl-x64/OfficeIMO.Reader.Notebook.dll
./linux-musl-x64/OfficeIMO.Reader.Word.dll
./linux-musl-x64/OfficeIMO.Reader.Zip.dll
./linux-musl-x64/OfficeIMO.Reader.Image.dll
./linux-musl-x64/OfficeIMO.Pdf.Word.dll
./linux-musl-x64/OfficeIMO.CSV.dll
./linux-musl-x64/DbaClientX.Dbf.dll
./linux-musl-x64/fr/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Pdf.Ocr.dll
./linux-musl-x64/ExcelVBAInspect
./linux-musl-x64/pt-BR/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Reader.Email.dll
./linux-musl-x64/OfficeIMO.PowerPoint.dll
./linux-musl-x64/OfficeIMO.Reader.Xml.dll
./linux-musl-x64/OfficeIMO.Reader.Chm.dll
./linux-musl-x64/OfficeIMO.Reader.Yaml.dll
./linux-musl-x64/OfficeIMO.Reader.DjVu.dll
./linux-musl-x64/OfficeIMO.Reader.Epub.dll
./linux-musl-x64/cs/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Reader.Excel.dll
./linux-musl-x64/System.IO.Packaging.dll
./linux-musl-x64/OfficeIMO.Latex.dll
./linux-musl-x64/OfficeIMO.Reader.Subtitles.dll
./linux-musl-x64/tr/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Email.dll
./linux-musl-x64/OfficeIMO.OneNote.Markdown.dll
./linux-musl-x64/OfficeIMO.Publisher.dll
./linux-musl-x64/pl/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Reader.Markdown.dll
./linux-musl-x64/OfficeIMO.Reader.IWork.dll
./linux-musl-x64/OfficeIMO.Reader.Pdf.dll
./linux-musl-x64/OfficeIMO.PowerPoint.Pdf.dll
./linux-musl-x64/OfficeIMO.Excel.dll
./linux-musl-x64/ru/System.CommandLine.resources.dll
./linux-musl-x64/OfficeIMO.Html.AngleSharp.dll
./linux-musl-x64/OfficeIMO.Reader.Opml.dll
./linux-musl-x64/OfficeIMO.Reader.PowerPoint.dll
./linux-musl-x64/OfficeIMO.Chm.dll
./linux-musl-x64/OfficeIMO.Html.Core.dll
./linux-musl-x64/OfficeIMO.Reader.Json.dll
./linux-musl-x64/OfficeIMO.Reader.Latex.dll
./linux-musl-x64/OfficeIMO.AsciiDoc.dll
./linux-musl-x64/YamlDotNet.dll
./linux-musl-x64/OfficeIMO.Word.Html.dll
./OfficeIMO.Chm.dll
./OfficeIMO.Html.Core.dll
./OfficeIMO.Reader.Json.dll
./OfficeIMO.Reader.Latex.dll
./OfficeIMO.AsciiDoc.dll
./YamlDotNet.dll
./OfficeIMO.Word.Html.dll
```
likewise on `mcr.microsoft.com/dotnet/runtime:8.0`:
```text
./OfficeIMO.Latex.Markdown.dll
./OfficeIMO.Visio.dll
./es/System.CommandLine.resources.dll
./OfficeIMO.Reader.Word.dll
./OfficeIMO.Xps.dll
./OfficeIMO.Reader.Publisher.dll
./linux-x64/OfficeIMO.Latex.Markdown.dll
./linux-x64/OfficeIMO.Visio.dll
./linux-x64/es/System.CommandLine.resources.dll
./linux-x64/OfficeIMO.Reader.Word.dll
./linux-x64/OfficeIMO.Xps.dll
./linux-x64/OfficeIMO.Reader.Publisher.dll
./linux-x64/OfficeIMO.Pdf.PowerPoint.dll
./linux-x64/OfficeIMO.Reader.Pdf.dll
./linux-x64/pl/System.CommandLine.resources.dll
./linux-x64/OfficeIMO.Ocr.dll
./linux-x64/OfficeIMO.Pdf.Excel.dll
./linux-x64/cs/System.CommandLine.resources.dll
./linux-x64/OfficeIMO.OneNote.dll
./linux-x64/OfficeIMO.dll
./linux-x64/OfficeIMO.Epub.dll
./linux-x64/OfficeIMO.Excel.dll
./linux-x64/OfficeIMO.Reader.Xml.dll
./linux-x64/OfficeIMO.OpenDocument.dll
./linux-x64/OfficeIMO.Word.Pdf.dll
./linux-x64/OfficeIMO.Reader.OneNote.dll
./linux-x64/OfficeIMO.Word.Markdown.dll
./linux-x64/OfficeIMO.Reader.Subtitles.dll
./linux-x64/OfficeIMO.Latex.dll
./linux-x64/DocumentFormat.OpenXml.Framework.dll
./linux-x64/OfficeIMO.Reader.All.dll
./linux-x64/OfficeIMO.Reader.IWork.dll
./linux-x64/OfficeIMO.Chm.dll
./linux-x64/OfficeIMO.Html.Core.dll
./linux-x64/OfficeIMO.Markdown.Pdf.dll
./linux-x64/OfficeIMO.Reader.Markdown.dll
./linux-x64/OfficeIMO.Html.Pdf.dll
./linux-x64/OfficeIMO.Reader.Dbf.dll
./linux-x64/ExcelVBAInspect.deps.json
./linux-x64/OfficeIMO.Email.dll
./linux-x64/OfficeIMO.Excel.Pdf.dll
./linux-x64/zh-Hant/System.CommandLine.resources.dll
./linux-x64/System.CommandLine.dll
./linux-x64/ExcelVBAInspect.pdb
./linux-x64/OfficeIMO.Reader.Core.dll
./linux-x64/ExcelVBAInspect.runtimeconfig.json
./linux-x64/OfficeIMO.Pdf.Word.dll
./linux-x64/OfficeIMO.Reader.Xps.dll
./linux-x64/ru/System.CommandLine.resources.dll
./linux-x64/YamlDotNet.dll
./linux-x64/OfficeIMO.IWork.dll
./linux-x64/OfficeIMO.Reader.Html.dll
./linux-x64/OfficeIMO.PowerPoint.Pdf.dll
./linux-x64/OfficeIMO.Reader.AsciiDoc.dll
./linux-x64/OfficeIMO.Html.Rtf.dll
./linux-x64/OfficeIMO.Reader.Epub.dll
./linux-x64/OfficeIMO.Word.dll
./linux-x64/OfficeIMO.Reader.Rtf.dll
./linux-x64/OfficeIMO.Pdf.dll
./linux-x64/OfficeIMO.Rtf.dll
./linux-x64/ja/System.CommandLine.resources.dll
./linux-x64/zh-Hans/System.CommandLine.resources.dll
./linux-x64/OfficeIMO.Reader.Email.dll
./linux-x64/OfficeIMO.Reader.Notebook.dll
./linux-x64/OfficeIMO.Reader.OpenDocument.dll
./linux-x64/OfficeIMO.AsciiDoc.Markdown.dll
./linux-x64/OfficeIMO.CSV.dll
./linux-x64/OfficeIMO.Reader.Chm.dll
./linux-x64/OfficeIMO.Reader.Opml.dll
./linux-x64/OfficeIMO.Reader.Zip.dll
./linux-x64/OfficeIMO.Html.AngleSharp.dll
./linux-x64/fr/System.CommandLine.resources.dll
./linux-x64/it/System.CommandLine.resources.dll
./linux-x64/ko/System.CommandLine.resources.dll
./linux-x64/OfficeIMO.Reader.Yaml.dll
./linux-x64/DocumentFormat.OpenXml.dll
./linux-x64/OfficeIMO.Markdown.dll
./linux-x64/OfficeIMO.Html.dll
./linux-x64/OfficeIMO.Reader.Csv.dll
./linux-x64/OfficeIMO.Opml.dll
./linux-x64/OfficeIMO.Reader.DocBook.dll
./linux-x64/OfficeIMO.Markdown.Html.dll
./linux-x64/OfficeIMO.Publisher.dll
./linux-x64/OfficeIMO.Archives.dll
./linux-x64/OfficeIMO.DocBook.dll
./linux-x64/OfficeIMO.DjVu.dll
./linux-x64/OfficeIMO.Reader.Json.dll
./linux-x64/tr/System.CommandLine.resources.dll
./linux-x64/OfficeIMO.Word.Html.dll
./linux-x64/OfficeIMO.Core.dll
./linux-x64/OfficeIMO.Reader.Latex.dll
./linux-x64/OfficeIMO.Reader.PowerPoint.dll
./linux-x64/OfficeIMO.PowerPoint.dll
./linux-x64/OfficeIMO.AsciiDoc.dll
./linux-x64/OfficeIMO.Reader.Image.dll
./linux-x64/OfficeIMO.Reader.Excel.dll
./linux-x64/OfficeIMO.Email.Html.dll
./linux-x64/OfficeIMO.Pdf.Ocr.dll
./linux-x64/OfficeIMO.PowerPoint.Html.dll
./linux-x64/OfficeIMO.OneNote.Markdown.dll
./linux-x64/pt-BR/System.CommandLine.resources.dll
./linux-x64/OfficeIMO.Reader.DjVu.dll
./linux-x64/DbaClientX.Dbf.dll
./linux-x64/ExcelVBAInspect.dll
./linux-x64/OfficeIMO.Reader.Visio.dll
./linux-x64/AngleSharp.dll
./linux-x64/OfficeIMO.Mhtml.dll
./linux-x64/de/System.CommandLine.resources.dll
./linux-x64/ExcelVBAInspect
./linux-x64/AngleSharp.Css.dll
./linux-x64/System.IO.Packaging.dll
./OfficeIMO.Pdf.PowerPoint.dll
./OfficeIMO.Reader.Pdf.dll
./pl/System.CommandLine.resources.dll
./OfficeIMO.Ocr.dll
./OfficeIMO.Pdf.Excel.dll
./cs/System.CommandLine.resources.dll
./OfficeIMO.OneNote.dll
./OfficeIMO.dll
./OfficeIMO.Epub.dll
./OfficeIMO.Excel.dll
./OfficeIMO.Reader.Xml.dll
./OfficeIMO.OpenDocument.dll
./OfficeIMO.Word.Pdf.dll
./OfficeIMO.Reader.OneNote.dll
./OfficeIMO.Word.Markdown.dll
./OfficeIMO.Reader.Subtitles.dll
./OfficeIMO.Latex.dll
./DocumentFormat.OpenXml.Framework.dll
./OfficeIMO.Reader.All.dll
./OfficeIMO.Reader.IWork.dll
./OfficeIMO.Chm.dll
./OfficeIMO.Html.Core.dll
./OfficeIMO.Markdown.Pdf.dll
./OfficeIMO.Reader.Markdown.dll
./OfficeIMO.Html.Pdf.dll
./OfficeIMO.Reader.Dbf.dll
./ExcelVBAInspect.deps.json
./OfficeIMO.Email.dll
./OfficeIMO.Excel.Pdf.dll
./zh-Hant/System.CommandLine.resources.dll
./System.CommandLine.dll
./ExcelVBAInspect.pdb
./OfficeIMO.Reader.Core.dll
./ExcelVBAInspect.runtimeconfig.json
./OfficeIMO.Pdf.Word.dll
./OfficeIMO.Reader.Xps.dll
./ru/System.CommandLine.resources.dll
./YamlDotNet.dll
./OfficeIMO.IWork.dll
./OfficeIMO.Reader.Html.dll
./OfficeIMO.PowerPoint.Pdf.dll
./OfficeIMO.Reader.AsciiDoc.dll
./OfficeIMO.Html.Rtf.dll
./OfficeIMO.Reader.Epub.dll
./OfficeIMO.Word.dll
./OfficeIMO.Reader.Rtf.dll
./OfficeIMO.Pdf.dll
./OfficeIMO.Rtf.dll
./ja/System.CommandLine.resources.dll
./zh-Hans/System.CommandLine.resources.dll
./OfficeIMO.Reader.Email.dll
./OfficeIMO.Reader.Notebook.dll
./OfficeIMO.Reader.OpenDocument.dll
./OfficeIMO.AsciiDoc.Markdown.dll
./OfficeIMO.CSV.dll
./OfficeIMO.Reader.Chm.dll
./OfficeIMO.Reader.Opml.dll
./OfficeIMO.Reader.Zip.dll
./OfficeIMO.Html.AngleSharp.dll
./fr/System.CommandLine.resources.dll
./it/System.CommandLine.resources.dll
./ko/System.CommandLine.resources.dll
./OfficeIMO.Reader.Yaml.dll
./DocumentFormat.OpenXml.dll
./OfficeIMO.Markdown.dll
./OfficeIMO.Html.dll
./OfficeIMO.Reader.Csv.dll
./OfficeIMO.Opml.dll
./OfficeIMO.Reader.DocBook.dll
./OfficeIMO.Markdown.Html.dll
./OfficeIMO.Publisher.dll
./OfficeIMO.Archives.dll
./OfficeIMO.DocBook.dll
./OfficeIMO.DjVu.dll
./OfficeIMO.Reader.Json.dll
./tr/System.CommandLine.resources.dll
./OfficeIMO.Word.Html.dll
./OfficeIMO.Core.dll
./OfficeIMO.Reader.Latex.dll
./OfficeIMO.Reader.PowerPoint.dll
./OfficeIMO.PowerPoint.dll
./OfficeIMO.AsciiDoc.dll
./OfficeIMO.Reader.Image.dll
./OfficeIMO.Reader.Excel.dll
./OfficeIMO.Email.Html.dll
./OfficeIMO.Pdf.Ocr.dll
./OfficeIMO.PowerPoint.Html.dll
./OfficeIMO.OneNote.Markdown.dll
./pt-BR/System.CommandLine.resources.dll
./OfficeIMO.Reader.DjVu.dll
./DbaClientX.Dbf.dll
./ExcelVBAInspect.dll
./OfficeIMO.Reader.Visio.dll
./AngleSharp.dll
./OfficeIMO.Mhtml.dll
./de/System.CommandLine.resources.dll
./ExcelVBAInspect
./AngleSharp.Css.dll
./System.IO.Packaging.dll
```
compared to 11 files on .Net Framework for excel:
```sh
ls ../program/excel/Program/bin/Debug/*{dll,exe}
```
```text
../program/excel/Program/bin/Debug/ExcelVBAInspect.exe*
../program/excel/Program/bin/Debug/DocumentFormat.OpenXml.dll*
../program/excel/Program/bin/Debug/DocumentFormat.OpenXml.Framework.dll*
../program/excel/Program/bin/Debug/Microsoft.Bcl.AsyncInterfaces.dll*
../program/excel/Program/bin/Debug/OfficeIMO.Core.dll*
../program/excel/Program/bin/Debug/OfficeIMO.dll*
../program/excel/Program/bin/Debug/OfficeIMO.Excel.dll*
../program/excel/Program/bin/Debug/System.Memory.dll*
../program/excel/Program/bin/Debug/System.Runtime.CompilerServices.Unsafe.dll*
../program/excel/Program/bin/Debug/System.Threading.Tasks.Extensions.dll*
../program/excel/Program/bin/Debug/Utils.dll*
```
and 5 binary for access (including our own `Utility.dll`:
``` sh
ls ../program/access/Program/bin/Debug/*{dll,exe}
```
```text
../program/access/Program/bin/Debug/AccessVBAInspect.exe*
../program/access/Program/bin/Debug/OfficeIMO.Access.dll*
../program/access/Program/bin/Debug/OfficeIMO.Core.dll*
../program/access/Program/bin/Debug/OfficeIMO.dll*
../program/access/Program/bin/Debug/Utils.dll*
```
running the application
```sh
export IMAGE=test-excel
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE /app/ExcelVBAInspect macro-enabled_workbook1.xlsm --extract Modules
```
```text
ExcelVBAInspect Extracting: Modules
Opened /xl/vbaProject.bin: Sheet1,Sheet1 (Sheetname1),ThisWorkbook
Attribute VB_Name = "ThisWorkbook"
Attribute VB_Base = "0{00020819-0000-0000-C000-000000000046}"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = True
Attribute VB_Exposed = True
Attribute VB_TemplateDerived = False
Attribute VB_Customizable = True
Sub NameSheetsFromAList()
    'iterate from 2 to last row count, name them. then name sheet 1
    'then delete content of sheet 1
    'list of sheet names headings should start from cells(1,1) of first sheet in the active workbook
    'should not contain blank cells within the list.
    'macro renames the first sheet with the value of first sheet's first cell from top left
    Sheets(1).Select
    Dim sname1 As String
    Dim numberOfSheets As Integer
    Dim numiterations As Integer
    Dim sheetnamearay() As String
    numberOfSheets = Cells(Rows.Count, 1).End(xlUp).Row
    sname1 = Cells(1, 1).Value
...
Status: Success
```
### Bookkeeping
```sh
find program -type f -iname '*cs' |xargs -IX sh -c 'iconv -c -f UTF-8 -t ASCII $0 > /tmp/$(basename $0) ; mv /tmp/$(basename $0) $0;' X
```
```
find program -type f -iname '*.cs' -exec sh -c '
  for f do
    iconv -c -f UTF-8 -t ASCII "$f" > "$f.tmp" &&
    mv "$f.tmp" "$f"
  done
' sh {} +
```
### Misc.
**Background**: Why Opening an old Access application can feel like stepping through a time portal.
__Microsoft Access__ was marketed primarily as a desktop database for business users. Yet, looking beneath the surface, it reveals something much closer to a fully integrated development environment — debugger, report designer, table designer, forms, queries, and programmable application logic.
Access is an especially interesting survivor.
It retains much of the philosophy of the FoxPro/dBASE era: the database is not just a storage engine; it is the application, its interface, its reporting system, and often its business logic
Underneath the apparently unremarkable desktop database may be a considerable amount of intellectual property: years of accumulated business knowledge, operational decisions, data relationships, and executable logic
Access was essentially an IDE for a non-programmer target audience
![Capture Access Debugger in Action](screenshots/capture-access-objects.png)
dealing with multiple types of objects  familiar from DBase epoch:
* reports
* tables
* queries
* forms
* macros
* scripts
without necessarily calling itself an IDE
![Capture Access Debugger in Action](screenshots/capture-access-ide.png)
offering executable application logic, inspection, and troubleshooting
as well as report builders for visual construction of application output
![Capture Access Report Bulder in Action](screenshots/capture-access-report-builder.png)
and tools for structural design of the underlying data model:
![Capture Access Table Designer in Action](screenshots/capture-access-table-designer.png)
#### The Rise, Fall, and Survival of Microsoft's Business Application Empires
#### A short history of Visual Basic, FoxPro, and Microsoft Access
*Or: How three different visions of Windows business computing fought for a place in the enterprise — and how one of them managed to survive.*
#### Prologue: When Windows became a business platform
There was a time when building a Windows business application was a serious undertaking.
The operating system provided the stage, but the tools for turning business requirements into working software were still evolving. Companies needed databases, accounting systems, inventory applications, customer-management solutions, reporting tools, and countless specialized applications that did not fit neatly into the offerings of large software vendors.
Microsoft would eventually become the center of this universe. But the road to that position was neither straightforward nor particularly peaceful.
Three technologies would play important roles in this transformation: Visual Basic, FoxPro, and Access.
They were not interchangeable products. They represented different philosophies of application development, different technical strengths, and different communities of developers.
Their stories are worth examining together.
#### Act I: Visual Basic — The democratization of Windows development
Visual Basic arrived at a remarkable moment.
Windows was becoming an increasingly important business computing environment, but traditional Windows programming was demanding. Developers had to deal with APIs, message loops, resource management, and a considerable amount of infrastructure before producing anything useful.
Visual Basic changed the economics of that process.
Suddenly, a developer could place a button on a form, attach an event handler, connect application logic, and produce a working graphical application without first mastering the entire Windows programming model.
The Visual Basic development environment made application construction almost theatrical: controls appeared on the screen, properties could be adjusted interactively, and code brought the interface to life.
It was not merely a programming language. It was a new working relationship between the developer and the operating system.
Visual Basic became an enormous success. It enabled professional developers, departmental programmers, consultants, and technically inclined business users to build applications at a pace that had previously been difficult to achieve.
Then came the next revolution.
The arrival of the .NET platform changed the landscape. Classic Visual Basic, particularly the enormously popular VB6 generation, was not simply carried forward unchanged. Developers faced a migration to a new runtime, a new framework, and a different programming model.
The language survived in the form of VB.NET, but the old development ecosystem never quite retained its original identity.
The story of Visual Basic is therefore both a triumph and a cautionary tale: a technology can transform an industry and still lose the particular form in which its community first learned to love it.
#### Act II: FoxPro — The formidable contender
FoxPro came from a different tradition.
Its roots were in the xBase database world, where data processing, indexing, querying, and business-oriented application development were central concerns.
It was not merely a convenient way to display records in a graphical interface. It was a serious development environment for building data-intensive applications.
Microsoft's acquisition of Fox Software brought FoxPro into its portfolio. Over time, Visual FoxPro developed into a sophisticated environment combining database capabilities, an object-oriented programming model, and Windows application development.
For organizations that understood its strengths, FoxPro was an extremely productive platform.
It could support substantial business applications, often with relatively modest infrastructure requirements.
But technical capability and corporate destiny are two different things.
Microsoft's strategic direction increasingly centered on other platforms and technologies. Visual FoxPro eventually reached the end of its development lifecycle.
The product did not disappear because its users suddenly stopped finding it useful. Its installed base and the continued existence of legacy applications tell a more complicated story.
FoxPro's fate illustrates an uncomfortable truth about enterprise software:
**A product can be technically successful, commercially useful, and deeply embedded in business operations — and still lose its place in the vendor's future strategy.**
For developers maintaining older business systems, that distinction is not academic. It determines how long the software must continue to work, how its data must be preserved, and what happens when the original development environment is no longer available.
#### Act III: Microsoft Access — From underdog to business application workhorse
Access had a different trajectory.
Its initial proposition was relatively approachable: provide users with a desktop relational database and an integrated environment for creating queries, forms, reports, and applications.
What initially looked like a convenient database tool gradually became something much more consequential.
Access combined several capabilities that were traditionally distributed across different products:
- Relational database management.
- A visual query designer.
- Form-based user interfaces.
- Report generation.
- Application logic through Visual Basic for Applications.
- Integration with the wider Microsoft Office environment.
This combination was exceptionally powerful.
A business user could begin with a collection of tables and queries, add forms for data entry, construct reports, and gradually turn the database into a working departmental application.
A sufficiently experienced developer could take the same environment considerably further.
Access became a bridge between the individual productivity tool and the conventional enterprise application.
It was particularly effective in the space between a spreadsheet and a large centralized information system — a space occupied by an astonishing number of real business processes.
That is perhaps its most important historical achievement.
Access did not need to replace every enterprise platform. It needed to make the construction of useful business applications accessible to a much larger population of people.
And it did.
#### Act IV: The long afterlife of business software
There is a recurring pattern in enterprise computing.
A vendor announces a new direction. Development tools change. Runtimes become obsolete. Support policies evolve. Products disappear from marketing materials.
But business applications do not necessarily disappear with them.
The organization still needs the inventory application. The accounting department still needs its reporting database. The operational team still relies on the custom workflow built years earlier.
The original developer may have retired. The documentation may be incomplete. The source code may exist in an old repository, on a network share, or on a workstation nobody wants to reboot.
The application nevertheless remains part of the business.
This is where the history of Visual Basic, FoxPro, and Access becomes relevant to modern software engineering.
Their legacy is not confined to nostalgia or historical curiosity. It survives in the files, databases, macros, forms, reports, and automation artifacts that organizations still need to understand.
#### Epilogue: Why OfficeIMO matters
The OfficeIMO project approaches this legacy from a practical engineering perspective.
Microsoft Office documents are not simply passive containers of text. They can contain structured information, executable logic, application metadata, embedded objects, and references to other parts of the Office ecosystem.
A spreadsheet may contain VBA modules. An Access database may contain forms, queries, references, and application code. A document or presentation may carry more information than is immediately visible to its reader.
Understanding these artifacts is an important part of preserving institutional knowledge.
The goal is not to resurrect every obsolete development environment or reproduce every historical application.
It is to make the accumulated knowledge accessible.
Extraction, inspection, inventory, and conversion provide a path from undocumented legacy artifacts toward something that can be searched, analyzed, documented, and eventually maintained.
In that sense, OfficeIMO is working on a problem created by the very success of the Microsoft business application ecosystem.
Millions of useful solutions were built. Many outlived their original developers and sometimes even their original platforms.
The software may be old.
The business knowledge trapped inside it is not.
**The history of these technologies is therefore not simply a story of products that rose and fell. It is a story of applications that survived their creators, their development environments, and sometimes their vendors' strategic decisions.**
And those applications are still waiting to be understood.
The real subject is Microsoft's extraordinary strategic turbulence around the turn of the millennium — and Visual Basic as one of the earliest casualties of Microsoft's attempt to reinvent almost everything at once
Microsoft was exceptionally capable of creating successful technology, but during this period it was also exceptionally capable of abandoning successful technology in pursuit of something that was supposed to be even better.
the success of .NET as a technology platform does not establish the success of Microsoft's transition strategy for the people and businesses invested in Visual Basic.
Those are two different measures, and I was conflating them.
You are also making a stronger accusation than simply saying Microsoft discontinued an old product:
Microsoft took a productive ecosystem, decided that its future did not fit the new architectural vision, and effectively told its participants that they would have to find their own way into the new world.
The fact that Microsoft gave the replacement the name Visual Basic .NET arguably made the break more painful. It suggested continuity while changing important assumptions about the language, runtime, programming model, and application architecture.
### Reports
Access report is more than its name and RecordSource. I would investigate the following:
|Property|purpose|
|--------|--------------|
|Name|Object identification|
|RecordSource|Underlying table, query, or SQL|
|RecordSourceType|Table/query/SQL distinction|
|Filter|Additional data restriction|
|FilterOn|Whether filter is active|
|OrderBy|Sorting expression|
|OrderByOn|Whether sorting is active|
|GroupLevel|Grouping and aggregation|
|ControlSource|Data binding of individual controls|
|RecordsetType|Dynaset/snapshot/etc.|
|HasModule|Associated VBA code|
|Streams|Underlying serialized content|
```cmd
AccessVBAInspect.exe -inputfile=Access_Example_VBA.accdb -extract=Reports
```
```text
Opened 1977 bytes: 254 streams
8 Reports:
Report 950_Leszynski_Conventions_rpt:
CatalogEntry: AccessCatalogEntry
StoragePath: String
Definition: AccessDesignerNode
ActionMacro: AccessActionMacroInfo
Streams: IReadOnlyList`1
Id: Guid
DocumentId: Guid
Name: String
Diagnostics: IReadOnlyList`1
Reports/6/Blob: 33635 bytes
Reports/6/PropData: 22 bytes
Reports/6/TypeInfo: 694 bytes
Reports/6/BlobDelta: 0 bytes
...
```
### Metaphor
```vbscript
  try {
    $form.Capture = 'Example'
  }  catch [System.MissingMemberException] {
    # Could not get dispatch ID for Capture (error: 0x800A09A1))
  }
```
COM's `IDispatch` interface uses `GetIDsOfNames` to resolve a symbolic member name such as `Capture` into a `DISPID` (dispatch identifier). The subsequent invocation uses that identifier through `Invoke`.
and
```powershell
  $db = $access.CurrentDb()
  # Exception Calling 'CurrentDb'...
  # Eror loading type library / DLL .
  # Exception from HRESULT: 0x80029C4A (TYPE_E_CANTLOADLIBRARY)
  $db.Execute( 'CREATE TABLE FixtureTable ( ID COUNTER CONSTRAINT PK_FixtureTable PRIMARY KEY, FixtureName TEXT(80), FixtureValue LONG )', 128 ) # fail on error
```
can be recovered  by replacing with
```powershell
  $doCmd = $access.DoCmd
  $doCmd.RunSQL( 'CREATE TABLE FixtureTable ( ID COUNTER CONSTRAINT PK_FixtureTable PRIMARY KEY, FixtureName TEXT(80), FixtureValue LONG )', 128 ) # fail on error
```
However, one can patch one's own code but if inside the subject Access DB (a standalone complex appplication)
one reads an entirely legitimate line
```vb
Dim db: set db = access.CurrentDB
```
one just extracted a potentially non working code.
A few other "informative" errors one can encounter when caller is Powershell interacting with COM:
```text
You made an illegal function call
```
```text
The Property `...` cannot be found on this object
```
```text
You cannot call a method  on a null-valued expression
```
Message	Dialect / ecosystem	What it really means
You made an illegal function call	Classic VB / VBScript	The runtime rejects the operation or arguments
The Property '...' cannot be found on this object	PowerShell	The object does not expose the requested property
You cannot call a method on a null-valued expression	PowerShell	The expression evaluated to $null
Extracting source code does not establish that the extracted code remains executable in another environment despite the
presence of documented alternative route to accomplish the same operation supported by the application.
Some parts of the Access artifact set, notably,  reports -
are not necessarily self-contained, text-based artifacts.
Their appearance and contents may depend on the application runtime, database objects, queries, controls, and underlying data.
If the application depends on it, and the necessary COM/type-library machinery cannot be loaded, extracting the VBA source code has recovered the text of a program, not a working program.
A recovered application is not necessarily a recoverable application.
For legacy application inspection, this distinction matters enormously: source extraction, dependency discovery, environmental compatibility, and executable behavior are four separate questions.
Hence
* *Behind every great fortune there is a crime*
* *Behind every innocent-looking `VBScript` variable assignment there is a __COM__ lookup.*
There was an entire class of small and medium-sized enterprise software vendors whose product was essentially a database application that embodied the customer's business.
It wasn't merely a database with a few reports attached. It could contain:
- Customer and supplier records.
- Orders, invoices, inventory and accounting.
- Business rules and validation.
- User permissions and operational workflows.
- Forms, reports, macros and sometimes a programming environment.
- The company's accumulated business history.
The database was effectively the application, the data model, and much of the business logic in one package.
There are several interesting examples of that ecosystem:
Product / technology	What it represented
dBASE	Database, programming language and application platform
FoxPro	Fast xBase development environment for business applications
Clipper	Compiled database-oriented business application development
Borland Paradox	Database, forms, queries and application development
Microsoft Access	An unusually complete single-file application environment
Superbase	Integrated database and application development environment
Some historical references:
- DOS Days: dBASE history.
- Microsoft Access: its early history.
- 1993 Windows database market review.
There is one distinction worth making in your Access extraction project.
the database was the primary asset; the forms, reports and application-building facilities were the vendor's development SDK surrounding it
Microsoft still documents Application.CurrentDb as a supported Access method.
Interestingly, its documentation says that CurrentDb establishes a hidden reference to the Microsoft Office 12.0 Access Connectivity Engine object library. It returns a DAO Database object.
Microsoft Learn+1
The historical progression is approximately:
Generation	Database engine / object library
Access 2.0 / 95 / 97	Jet and earlier DAO
Access 2000–2003	Jet 4.0 / DAO 3.6
Access 2007 onward	ACE / newer DAO object libraries
Modern Office	ACE 16.0 generation, with 32/64-bit variants
So old source code can remain intact while the referenced runtime library changes.
2. Office installation and COM registration are another matter
This is where your particular HRESULT becomes significant.
Microsoft documents 0x80029C4A specifically in connection with Office architecture migrations.
One documented scenario:
1. Office 32-bit is installed.
2. Office 64-bit replaces it.
3. Old COM type-library registry entries survive.
4. A 32-bit client tries to load a library through a stale registry path.
5. COM returns TYPE_E_CANTLOADLIBRARY.
Access and Excel automation: business knowledge is much closer to the surface
This is almost the opposite situation.
Consider an Access database containing:
- qryOverdueAccounts
- qryEligibleCustomers
- CalculateInterest
- GenerateMonthlyStatements
- frmLoanApproval
unlike
BlueZone, Blue Prism, TN3270 and similar systems often contain a substantial amount of reusable technical machinery:
- Screen positioning and coordinate navigation.
- Terminal emulation and session management.
- Field recognition and screen-state detection.
- Keyboard sequences and transaction navigation.
- Handling of timeouts, retries and unexpected screens.
Much of this machinery is generic. The fact that one institution uses a particular terminal layout and another uses a different one doesn't change the underlying automation techniques very much.
The genuinely business-specific knowledge, if present, is often buried inside that infrastructure:
- Which transactions to execute.
- Which fields matter.
- Which exceptions require special handling.
- Which sequences encode institutional policy.
Even without executing anything, the names, SQL definitions, VBA procedures and relationships can expose quite recognizable business concepts.
Excel automation is similar:
- Worksheet names can represent business domains.
- Named ranges can encode business terminology.
- Formulas can expose calculation policies.
- VBA can contain validation and decision-making logic.
- Workbook relationships can reveal reporting dependencies.
1. The business knowledge has evaporated. The people who originally specified the workflows have left, and their successors inherited scripts without inheriting the reasoning behind them.
2. The automation was never particularly sophisticated. Much of the BlueZone estate may simply encode repetitive operator interactions with a terminal application. Technically elaborate, but business-wise rather ordinary.
3. The knowledge exists elsewhere. The real business rules might reside in mainframe transaction processing, COBOL, operational procedures, compliance documentation or people's heads. BlueZone merely drives the interface.
### Differential prioritization of legacy artifact inventory
The anticipated concentration of generic technical automation, relative to genuinely business-meaningful logic, justifies a measured pace of BlueZone/TN3270 inventory development. In particular, raw inventory metrics such as lines of code should not be mistaken for evidence of recoverable business knowledge. The immediate objective is to establish sufficient inventory and technical readiness to support a hypothetical future modernization platform, rather than prematurely treating the entire codebase as equally valuable business intellectual property.
Access and Excel artifacts present a different opportunity. Although these are also legacy or retired platforms, their schemas, queries, VBA modules, macros, formulas and relationships often expose business concepts and operational rules much closer to the surface.
Consequently, there is a stronger case for accelerating their inventory and maximizing the breadth of static extraction. The objective is to capture potentially valuable institutional knowledge while it remains accessible, independently of whether the original execution platforms are retained.
### NOTE:
```text
-rw-r--r-- 1 kouzm 197609 3.0G Dec  2 19:13 /c/Users/kouzm/.docker/machine/machines/default/disk.vmdk
```
one code change - removed ~10 lines processing of `References` - no dependnecy change (restore not re-run): .5 GB disk space
```text
-rw-r--r-- 1 kouzm 197609 3.5G Dec  2 19:14 /c/Users/kouzm/.docker/machine/machines/default/disk.vmdk
```
### Shell
In Microsoft Access VBA, the DoCmd object runs built-in Access actions—such as opening forms, closing windows, running SQL queries, and navigating records—from code. You call methods using the syntax DoCmd.MethodName [arguments]
### Troubleshooting
```sh
git add macro-enabled_workbook1.xlsm.base64
```
```text
warning: in the working copy of 'basic-officeimo/fixtures/macro-enabled_workbook1.xlsm.base64', LF will be replaced by CRLF the next time Git touches it
```
```sh
sed -i 's|\r||g' macro-enabled_workbook1.xlsm.base64
base64 -d macro-enabled_workbook1.xlsm.base64  > macro-enabled_workbook1.xlsm
```
The `$access.CurrentDb()` in VB Script  powershell script looks like an  ordinary method call, but it crosses several COM boundaries,
one of those boundaries involves __Data Access Objects__ (__DAO__),
not just the `Access.Application` __Access Automation__ object .
The error observed:
```text
0x80029C4A  TYPE_E_CANTLOADLIBRARY
Error loading type library / DLL
```
is particularly revealing. NOTE the error does not capture the name of the missing DLL -
one has to write custom code to find out.
It usually means that COM has found a type-library registration  -
```text
    Hive: HKEY_LOCAL_MACHINE\SOFTWARE\CLASSES\CLSID\{00000100-0000-0010-8000-00AA006D2EA4}
Name                           Property
----                           --------
InprocServer32                 (default)      : C:\Program Files\Common
                               Files\Microsoft Shared\DAO\dao360.dll
                               Assembly       : dao, Version=10.0.4504.0,
                               Culture=neutral,
                                                PublicKeyToken=31bf3856ad364e35
                               Class          : dao.DBEngineClass
                               RuntimeVersion : v1.0.3705
                               ThreadingModel : Apartment
```
or similar (each managed assembly, naturally has own CSSID, runtime version and token ) - there are RTM releases 10....15 and differences between 32-and 64-bit installlations.
but cannot load the corresponding type library or one of its dependencies.
In other words, Access can be successfully instantiated, while a subsequent operation fails because a different component in the Access object model cannot be resolved.
other popular statement which attempt to engage DAO are `Database.Execute` and `CreateQueryDef`.
use and `$docmd.runSQL(CREATE VIEW)`
Access.Application COM activation does not guarantee successful DAO object-model activation. Methods such as CurrentDb() cross an additional COM interoperability boundary, involving DAO and its associated type-library and runtime registrations. Consequently, a working Access.Application instance can coexist with a failure to obtain a DAO.Database object.
also, the
Microsoft documents `CurrentProject` as exposing these collections:
|Object	|Collection|
|----|----|
|Forms	|AllForms|
|Reports	|AllReports|
|Macros	|AllMacros|
|Modules	|AllModules|
For queries, there is also `CurrentData.AllQueries`
### Fallback
|Object|	Extract?|	Reason|
|------|--------|-------|
|Queries	|Yes	|SQL, source tables, joins, criteria and expressions|
|Modules	|Yes	|VBA source, procedures, declarations|
|Macros	|Yes	|Actions, arguments, conditions and execution flow|
|Forms	|Optional	|Event bindings, control names, record sources, VBA references|
|Reports	|Probably not	|Primarily presentation and layout metadata|
### Troublshooting Old Nuget Errors
> NOTE: the earliers release on nuget is only 7/14/2026. The downnlevel __.Net Framework__ supported is __4.7.2__
Based on age of the product and the timeline of their nuget package releases the team is quite likely be [vibe coders](https://en.wikipedia.org/wiki/Vibe_coding)
attempt to rerun the __Restore Packages__ action in console:
```cmd
PATH=%PATH%;c:\Program Files (x86)\SharpDevelop\5.1\AddIns\Misc\PackageManagement
nuget.exe restore Program/packages.config  -PackagesDirectory ../packages  -Verbosity detailed
```
this will print the already known information in verbose variant:
```text
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='Microsoft.Bcl.AsyncInterfaces',Version='10.0.9')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='DocumentFormat.OpenXml',Version='3.5.1')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO',Version='3.6.2')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='DocumentFormat.OpenXml.Framework',Version='3.5.1')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO.Excel',Version='3.6.2')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Memory',Version='4.6.3')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO.Core',Version='3.6.2')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Threading.Tasks.Extensions',Version='4.6.3')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO',Version='3.6.2.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO.Excel',Version='3.6.2.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='DocumentFormat.OpenXml.Framework',Version='3.5.1.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Threading.Tasks.Extensions',Version='4.6.3.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='Microsoft.Bcl.AsyncInterfaces',Version='10.0.9.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='DocumentFormat.OpenXml',Version='3.5.1.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO.Core',Version='3.6.2.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Memory',Version='4.6.3.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1.0.0')
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO.Excel'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO.Core'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.5.1' of package 'DocumentFormat.OpenXml'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.5.1' of package 'DocumentFormat.OpenXml.Framework'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '10.0.9' of package 'Microsoft.Bcl.AsyncInterfaces'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '4.6.3' of package 'System.Memory'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '6.1.0' of package 'System.Runtime.CompilerServices.Unsafe'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '4.6.3' of package 'System.Threading.Tasks.Extensions'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
```
the intended layout is (truncated):
```text
├───documentformat.openxml.3.5.1
│   ├───lib
│   │   ├───net10.0
│   │   ├───net35
│   │   ├───net40
│   │   ├───net46
│   │   ├───net8.0
│   │   └───netstandard2.0
│   ├───package
│   │   └───services
│   │       └───metadata
│   │           └───core-properties
│   └───_rels
├───documentformat.openxml.framework.3.5.1
│   └───lib
│       └───net46
├───microsoft.bcl.asyncinterfaces.10.0.9
│   └───lib
│       └───net462
├───microsoft.bcl.asyncinterfaces.11.0.0
│   └───lib
│       └───net462
├───NUnit.2.6.4
│   └───lib
├───OfficeIMO.3.6.2
│   └───lib
│       └───net472
├───OfficeIMO.Access.3.6.2
│   └───lib
│       └───net472
├───OfficeIMO.Core.3.6.2
│   └───lib
│       └───net472
├───OfficeIMO.Excel.3.6.2
│   └───lib
│       └───net472
├───system.memory.4.6.3
│   └───lib
│       └───net462
├───system.runtime.compilerservices.unsafe.6.1.0
│   └───lib
│       └───net462
└───system.threading.tasks.extensions.4.6.3
    └───lib
        └───net462
```
Download the latest recommended nuget.exe (v8.0.0) directly from the NuGet Gallery [Downloads Page](https://www.nuget.org/downloads)  [link](https://dist.nuget.org/win-x86-commandline/v7.6.0/nuget.exe)
```cmd
%userprofile%\downloads\nuget.exe restore Program/packages.config  -PackagesDirectory ../packages  -Verbosity detailed
```
```text
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO.Core',Version='3.6.2')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO',Version='3.6.2')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='DocumentFormat.OpenXml',Version='3.5.1')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='DocumentFormat.OpenXml.Framework',Version='3.5.1')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='Microsoft.Bcl.AsyncInterfaces',Version='10.0.9')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Threading.Tasks.Extensions',Version='4.6.3')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Memory',Version='4.6.3')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO.Excel',Version='3.6.2')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO',Version='3.6.2.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='DocumentFormat.OpenXml.Framework',Version='3.5.1.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO.Core',Version='3.6.2.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='Microsoft.Bcl.AsyncInterfaces',Version='10.0.9.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='DocumentFormat.OpenXml',Version='3.5.1.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Threading.Tasks.Extensions',Version='4.6.3.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Memory',Version='4.6.3.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='OfficeIMO.Excel',Version='3.6.2.0')
GET https://www.myget.org/F/workflow/api/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1.0.0')
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO.Excel'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO.Core'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
```
need to supply `nuget-test.config`
```xml
<?xml version="1.0" encoding="utf-8"?>
<configuration>
  <packageSources>
    <clear />
    <add key="nuget.org"
         value="https://api.nuget.org/v3/index.json" />
  </packageSources>
</configuration>
```
```cmd
%userprofile%\downloads\nuget.exe restore Program/packages.config  -PackagesDirectory ../packages  -ConfigFile %CD%\nuget.config -Verbosity detailed
```
```text
GET https://api.nuget.org/v3/index.json/Packages(Id='DocumentFormat.OpenXml.Framework',Version='3.5.1')
GET https://api.nuget.org/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='OfficeIMO.Excel',Version='3.6.2')
GET https://api.nuget.org/v3/index.json/Packages(Id='DocumentFormat.OpenXml',Version='3.5.1')
GET https://api.nuget.org/v3/index.json/Packages(Id='Microsoft.Bcl.AsyncInterfaces',Version='10.0.9')
GET https://api.nuget.org/v3/index.json/Packages(Id='OfficeIMO',Version='3.6.2')
GET https://api.nuget.org/v3/index.json/Packages(Id='System.Memory',Version='4.6.3')
GET https://api.nuget.org/v3/index.json/Packages(Id='OfficeIMO.Core',Version='3.6.2')
GET https://api.nuget.org/v3/index.json/Packages(Id='OfficeIMO.Core',Version='3.6.2.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='Microsoft.Bcl.AsyncInterfaces',Version='10.0.9.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='OfficeIMO',Version='3.6.2.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='System.Threading.Tasks.Extensions',Version='4.6.3')
GET https://api.nuget.org/v3/index.json/Packages(Id='System.Threading.Tasks.Extensions',Version='4.6.3.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='OfficeIMO.Excel',Version='3.6.2.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='DocumentFormat.OpenXml',Version='3.5.1.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='System.Memory',Version='4.6.3.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='DocumentFormat.OpenXml.Framework',Version='3.5.1.0')
GET https://api.nuget.org/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1')
GET https://api.nuget.org/v3/index.json/Packages(Id='System.Runtime.CompilerServices.Unsafe',Version='6.1.0.0')
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO.Excel'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.6.2' of package 'OfficeIMO.Core'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.5.1' of package 'DocumentFormat.OpenXml'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '3.5.1' of package 'DocumentFormat.OpenXml.Framework'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '10.0.9' of package 'Microsoft.Bcl.AsyncInterfaces'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '4.6.3' of package 'System.Memory'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '6.1.0' of package 'System.Runtime.CompilerServices.Unsafe'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
System.InvalidOperationException: Unable to find version '4.6.3' of package 'System.Threading.Tasks.Extensions'.
   at NuGet.PackageHelper.ResolvePackage(IPackageRepository repository, String packageId, SemanticVersion version)
   at NuGet.Commands.RestoreCommand.RestorePackage(IFileSystem packagesFolderFileSystem, String packageId, SemanticVersion version, Boolean packageRestoreConsent, ConcurrentQueue`1 satellitePackages)
   at NuGet.Commands.RestoreCommand.<>c__DisplayClass5.<>c__DisplayClass7.<ExecuteInParallel>b__2()
   at System.Threading.Tasks.Task`1.InnerInvoke()
   at System.Threading.Tasks.Task.Execute()
```
- need to make protocol explicit in `nuget.config`:
```xml
<?xml version="1.0" encoding="utf-8"?>
<configuration>
  <packageSources>
    <clear />
    <add key="nuget.org"
         value="https://api.nuget.org/v3/index.json"
         protocolVersion="3" />
  </packageSources>
</configuration>
```
```
PATH=%PATH%;c:\Program Files (x86)\SharpDevelop\5.1\AddIns\Misc\PackageManagement
nuget.exe restore Program/packages.config -PackagesDirectory ../packages -ConfigFile %CD%\nuget.config -Verbosity detailed
```
```text
Installing 'DocumentFormat.OpenXml.Framework 3.5.1'.
Installing 'OfficeIMO.Core 3.6.2'.
Installing 'DocumentFormat.OpenXml 3.5.1'.
Installing 'Microsoft.Bcl.AsyncInterfaces 10.0.9'.
Installing 'OfficeIMO 3.6.2'.
Installing 'System.Memory 4.6.3'.
Installing 'OfficeIMO.Excel 3.6.2'.
Installing 'System.Runtime.CompilerServices.Unsafe 6.1.0'.
Successfully installed 'System.Runtime.CompilerServices.Unsafe 6.1.0'.
Successfully installed 'System.Memory 4.6.3'.
Installing 'System.Threading.Tasks.Extensions 4.6.3'.
Successfully installed 'Microsoft.Bcl.AsyncInterfaces 10.0.9'.
Successfully installed 'System.Threading.Tasks.Extensions 4.6.3'.
Successfully installed 'DocumentFormat.OpenXml.Framework 3.5.1'.
Successfully installed 'OfficeIMO 3.6.2'.
Successfully installed 'OfficeIMO.Excel 3.6.2'.
Successfully installed 'DocumentFormat.OpenXml 3.5.1'.
Successfully installed 'OfficeIMO.Core 3.6.2'.
```
```
nuget.exe restore Test\packages.config -PackagesDirectory ../packages -ConfigFile %CD%\nuget.config -Verbosity detailed
```
```text
Installing 'NUnit 2.6.4'.
Successfully installed 'NUnit 2.6.4'.
```
```cmd
cd ..\access
nuget.exe restore Program/packages.config -PackagesDirectory ../packages -ConfigFile %CD%\nuget.config -Verbosity detailed
```
```text
GET https://www.nuget.org/api/v2/Packages(Id='OfficeIMO.Access',Version='3.6.2')
Installing 'OfficeIMO.Access 3.6.2'.
GET https://www.nuget.org/api/v2/package/OfficeIMO.Access/3.6.2
Successfully installed 'OfficeIMO.Access 3.6.2'.
All packages listed in packages.config are already installed.
```
### Why automated extraction matters for RAG grounding
Despite its age, Microsoft Access can host surprisingly complex business applications. Even moderately sophisticated database elements can involve interdependent queries, relationships, forms, event handlers, VBA modules, macros and external COM/Office references.
Consequently, producing a faithful textual representation of an Access application is not a trivial file-conversion or documentation exercise. Manual extraction is technically demanding and carries a risk of overlooking dependencies or behavioural details that matter to the business process.
This creates two challenges for RAG grounding:
1. **Accuracy:** The extracted representation must preserve sufficient structural and behavioural context to provide reliable grounding, rather than merely collecting disconnected snippets of source code and database metadata.
2. **Maintainability:** The representation must remain aligned with its authoritative Access source as the application evolves. An accurate initial extraction is of limited value if keeping it current requires repeating an expensive manual or desktop-COM-dependent process.
Automated, repeatable extraction therefore offers value beyond convenience: it provides a practical foundation for maintaining traceable, refreshable and trustworthy RAG grounding resources.
### Standalone
examine the link - on some envieonment SD may land in programfiles - the proper is programfiles x86.
```cmd
C:\Program Files\SharpDevelop\5.1\bin\SharpDevelop.exe
```
run the nuget command to speed up assembly dependency collection:
```cmd
PATH=%PATH%;c:\Program Files (x86)\SharpDevelop\5.1\AddIns\Misc\PackageManagement
PATH=%PATH%;c:\Program Files\SharpDevelop\5.1\AddIns\Misc\PackageManagement
nuget.exe restore Program/packages.config  -PackagesDirectory ../packages  -Verbosity detailed
```
flatten the directories
```cmd
for /F %. in ('dir /b/s ..\packages\*dll^|findstr -i net4') do @copy %. x\%~nx.
```
extract compile command from msbuild.exe command
```cmd
msbuild access.sln /t:clean,build
```
log:
```text
CoreCompile:
  C:\Windows\Microsoft.NET\Framework\v4.0.30319\Csc.exe /noconfig /unsafe- /checked- /nowarn:1591,0169,0414,0168,1701,1702 /nostdlib+ /platform:x86 /errorreport:prompt /warn:4 /baseaddress:4194304 /define:DEBUG;TRACE /highentropyva+ /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\mscorlib.dll" /reference:c:\developer\sergueik\springboot_study\basic-officeimo\program\packages\OfficeIMO.Access.3.6.2\lib\net472\OfficeIMO.Access.dll /reference:c:\developer\sergueik\springboot_study\basic-officeimo\program\packages\OfficeIMO.Core.3.6.2\lib\net472\OfficeIMO.Core.dll /reference:c:\developer\sergueik\springboot_study\basic-officeimo\program\packages\OfficeIMO.3.6.2\lib\net472\OfficeIMO.dll /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Configuration.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Core.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Data.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\Facades\System.Linq.dll" /reference:c:\developer\sergueik\springboot_study\basic-officeimo\program\access\Utils\bin\Debug\Utils.dll /debug+ /debug:Full /filealign:512 /optimize- /out:obj\Debug\AccessVBAInspect.exe /subsystemversion:6.00 /target:exe /warnaserror- /utf8output Program.cs "C:\Users\kouzm\AppData\Local\Temp\.NETFramework,Version=v4.8.AssemblyAttributes.cs"
```
run the explicit compile command listing all minimal required dependencies (NOTE: may still reduce by one or two):
```cmd
csc.exe /noconfig /unsafe- /checked- /nowarn:1591,0169,0414,0168,1701,1702 /nostdlib+ /platform:x86 /errorreport:prompt /warn:4 /baseaddress:4194304 /define:DEBUG;TRACE /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\mscorlib.dll" /reference:x\OfficeIMO.Access.dll /reference:x\OfficeIMO.Core.dll /reference:x\OfficeIMO.dll /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Configuration.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Core.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Data.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\Facades\System.Linq.dll" /debug+ /debug:Full /filealign:512 /optimize- /out:AccessVBAInspect.exe /subsystemversion:6.00 /target:exe /warnaserror- /utf8output Program\Program.cs Utils\ParseArgs.cs Utils\Logger.cs
```
verify
```cmd
copy AccessVBAInspect.exe x
pushd x
.\AccessVBAInspect.exe --inputfile=basic.accdb --extract=Queries
```
```txt
Opened 1079 bytes: 16 streams
2 Queries:
Query: qdfNew
SELECT Id, FixtureName, FixtureValue
FROM [FixtureTable];
Query: ~sq_fForm1
SQL unavailable
```
To reveal the compiler command with `dotnet` tool a number of options exist:
```sh
dotnet build -bl:build.binlog
```
```sh
dotnet build -v:diag -clp:ShowCommandLine > build.log 2>&1
```
```sh
dotnet build -v:normal
```
a slightly more labor intensive:
```
dotnet build -v:diag > build.log 2>&1
```
then scan the `build.log` for

|keyword|
|---|
|`Csc`|
|`csc.dll`|
|`CommandLineArguments`|
|`Task "Csc"`|

to find compiler 

```sh
dotnet --info
where.exe csc.exe
where.exe csc.dll
```

Modify `Dockerfile.app`:
```docker
FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
WORKDIR /source
ARG APP=AccessVBAInspect
COPY example/${APP}/${APP}.csproj ./${APP}/${APP}.csproj
RUN dotnet restore ./${APP}/${APP}.csproj --runtime linux-musl-x64
COPY example ./
WORKDIR /source/${APP}
# do not 'tee' - too much output
RUN dotnet build -v:diag -clp:ShowCommandLine > /tmp/build.log 2>&1
# the log will be 5 MB
RUN dotnet build -c Release -o /app

# make a release build
RUN dotnet publish --no-self-contained --runtime linux-musl-x64 \
  --configuration Release --output /app/linux-musl-x64 \
  --no-restore
FROM mcr.microsoft.com/dotnet/runtime:8.0-alpine AS publish
WORKDIR /app
COPY --from=build /app .
COPY --from=build /tmp/build.log .


```
```
export IMAGE=test-access
export WORKDIR=$(pwd)
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE grep csc /app/build.log  > csc.log
```
```
wc csc.log
```
```text
    1   299 28999 csc.log
```    
in its initial version it is not very useful:
```
/usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" \
/noconfig /unsafe- /checked- /nowarn:1701,1702,1701,1702 /fullpaths /nostdlib+ /errorreport:prompt /warn:8 \
/define:TRACE;DEBUG;NET;NET8_0;NETCOREAPP;NET5_0_OR_GREATER;NET6_0_OR_GREATER;NET7_0_OR_GREATER;NET8_0_OR_GREATER;NETCOREAPP1_0_OR_GREATER;NETCOREAPP1_1_OR_GREATER;NETCOREAPP2_0_OR_GREATER;NETCOREAPP2_1_OR_GREATER;NETCOREAPP2_2_OR_GREATER;NETCOREAPP3_0_OR_GREATER;NETCOREAPP3_1_OR_GREATER \
/highentropyva+ /nullable:enable \  
/reference:/root/.nuget/packages/anglesharp.css/1.1.3/lib/net8.0/AngleSharp.Css.dll \
/reference:/root/.nuget/packages/anglesharp/1.8.3/lib/net8.0/AngleSharp.dll \
/reference:/root/.nuget/packages/dbaclientx.dbf/1.0.12/lib/net8.0/DbaClientX.Dbf.dll \
/reference:/root/.nuget/packages/documentformat.openxml/3.5.1/lib/net8.0/DocumentFormat.OpenXml.dll \
/reference:/root/.nuget/packages/documentformat.openxml.framework/3.5.1/lib/net8.0/DocumentFormat.OpenXml.Framework.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.CSharp.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.Core.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Primitives.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Registry.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/mscorlib.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/netstandard.dll \
/reference:/root/.nuget/packages/officeimo.access/3.6.2/lib/net8.0/OfficeIMO.Access.dll \
/reference:/root/.nuget/packages/officeimo.archives/3.6.2/lib/net8.0/OfficeIMO.Archives.dll \
/reference:/root/.nuget/packages/officeimo.asciidoc/3.6.2/lib/net8.0/OfficeIMO.AsciiDoc.dll \
/reference:/root/.nuget/packages/officeimo.asciidoc.markdown/3.6.2/lib/net8.0/OfficeIMO.AsciiDoc.Markdown.dll \
/reference:/root/.nuget/packages/officeimo.chm/3.6.2/lib/net8.0/OfficeIMO.Chm.dll \
/reference:/root/.nuget/packages/officeimo.core/3.6.2/lib/net8.0/OfficeIMO.Core.dll \
/reference:/root/.nuget/packages/officeimo.csv/3.6.2/lib/net8.0/OfficeIMO.CSV.dll \
/reference:/root/.nuget/packages/officeimo.data.conversions/3.6.2/lib/net8.0/OfficeIMO.Data.Conversions.dll \
/reference:/root/.nuget/packages/officeimo.data.conversions.excel/3.6.2/lib/net8.0/OfficeIMO.Data.Conversions.Excel.dll \
/reference:/root/.nuget/packages/officeimo.djvu/3.6.2/lib/net8.0/OfficeIMO.DjVu.dll \
/reference:/root/.nuget/packages/officeimo/3.6.2/lib/net8.0/OfficeIMO.dll \
/reference:/root/.nuget/packages/officeimo.docbook/3.6.2/lib/net8.0/OfficeIMO.DocBook.dll \
/reference:/root/.nuget/packages/officeimo.email/3.6.2/lib/net8.0/OfficeIMO.Email.dll \
/reference:/root/.nuget/packages/officeimo.email.html/3.6.2/lib/net8.0/OfficeIMO.Email.Html.dll \
/reference:/root/.nuget/packages/officeimo.email.image/3.6.2/lib/net8.0/OfficeIMO.Email.Image.dll \
/reference:/root/.nuget/packages/officeimo.epub/3.6.2/lib/net8.0/OfficeIMO.Epub.dll \
/reference:/root/.nuget/packages/officeimo.excel/3.6.2/lib/net8.0/OfficeIMO.Excel.dll \
/reference:/root/.nuget/packages/officeimo.excel.pdf/3.6.2/lib/net8.0/OfficeIMO.Excel.Pdf.dll \
/reference:/root/.nuget/packages/officeimo.html.anglesharp/3.6.2/lib/net8.0/OfficeIMO.Html.AngleSharp.dll \
/reference:/root/.nuget/packages/officeimo.html.core/3.6.2/lib/net8.0/OfficeIMO.Html.Core.dll \
/reference:/root/.nuget/packages/officeimo.html/3.6.2/lib/net8.0/OfficeIMO.Html.dll \
/reference:/root/.nuget/packages/officeimo.html.pdf/3.6.2/lib/net8.0/OfficeIMO.Html.Pdf.dll \
/reference:/root/.nuget/packages/officeimo.html.rtf/3.6.2/lib/net8.0/OfficeIMO.Html.Rtf.dll \
/reference:/root/.nuget/packages/officeimo.iwork/3.6.2/lib/net8.0/OfficeIMO.IWork.dll \
/reference:/root/.nuget/packages/officeimo.latex/3.6.2/lib/net8.0/OfficeIMO.Latex.dll \
/reference:/root/.nuget/packages/officeimo.latex.markdown/3.6.2/lib/net8.0/OfficeIMO.Latex.Markdown.dll \
/reference:/root/.nuget/packages/officeimo.markdown/3.6.2/lib/net8.0/OfficeIMO.Markdown.dll \
/reference:/root/.nuget/packages/officeimo.markdown.html/3.6.2/lib/net8.0/OfficeIMO.Markdown.Html.dll \
/reference:/root/.nuget/packages/officeimo.markdown.pdf/3.6.2/lib/net8.0/OfficeIMO.Markdown.Pdf.dll \
/reference:/root/.nuget/packages/officeimo.mhtml/3.6.2/lib/net8.0/OfficeIMO.Mhtml.dll \
/reference:/root/.nuget/packages/officeimo.ocr/3.6.2/lib/net8.0/OfficeIMO.Ocr.dll \
/reference:/root/.nuget/packages/officeimo.onenote/3.6.2/lib/net8.0/OfficeIMO.OneNote.dll \
/reference:/root/.nuget/packages/officeimo.onenote.markdown/3.6.2/lib/net8.0/OfficeIMO.OneNote.Markdown.dll \
/reference:/root/.nuget/packages/officeimo.opendocument/3.6.2/lib/net8.0/OfficeIMO.OpenDocument.dll \
/reference:/root/.nuget/packages/officeimo.opml/3.6.2/lib/net8.0/OfficeIMO.Opml.dll \
/reference:/root/.nuget/packages/officeimo.pdf/3.6.2/lib/net8.0/OfficeIMO.Pdf.dll \
/reference:/root/.nuget/packages/officeimo.pdf.excel/3.6.2/lib/net8.0/OfficeIMO.Pdf.Excel.dll \
/reference:/root/.nuget/packages/officeimo.pdf.ocr/3.6.2/lib/net8.0/OfficeIMO.Pdf.Ocr.dll \
/reference:/root/.nuget/packages/officeimo.pdf.powerpoint/3.6.2/lib/net8.0/OfficeIMO.Pdf.PowerPoint.dll \
/reference:/root/.nuget/packages/officeimo.pdf.word/3.6.2/lib/net8.0/OfficeIMO.Pdf.Word.dll \
/reference:/root/.nuget/packages/officeimo.powerpoint/3.6.2/lib/net8.0/OfficeIMO.PowerPoint.dll \
/reference:/root/.nuget/packages/officeimo.powerpoint.html/3.6.2/lib/net8.0/OfficeIMO.PowerPoint.Html.dll \
/reference:/root/.nuget/packages/officeimo.powerpoint.pdf/3.6.2/lib/net8.0/OfficeIMO.PowerPoint.Pdf.dll \
/reference:/root/.nuget/packages/officeimo.publisher/3.6.2/lib/net8.0/OfficeIMO.Publisher.dll \
/reference:/root/.nuget/packages/officeimo.reader.all/3.6.2/lib/net8.0/OfficeIMO.Reader.All.dll \
/reference:/root/.nuget/packages/officeimo.reader.asciidoc/3.6.2/lib/net8.0/OfficeIMO.Reader.AsciiDoc.dll \
/reference:/root/.nuget/packages/officeimo.reader.chm/3.6.2/lib/net8.0/OfficeIMO.Reader.Chm.dll \
/reference:/root/.nuget/packages/officeimo.reader.core/3.6.2/lib/net8.0/OfficeIMO.Reader.Core.dll \
/reference:/root/.nuget/packages/officeimo.reader.csv/3.6.2/lib/net8.0/OfficeIMO.Reader.Csv.dll \
/reference:/root/.nuget/packages/officeimo.reader.dbf/3.6.2/lib/net8.0/OfficeIMO.Reader.Dbf.dll \
/reference:/root/.nuget/packages/officeimo.reader.djvu/3.6.2/lib/net8.0/OfficeIMO.Reader.DjVu.dll \
/reference:/root/.nuget/packages/officeimo.reader.docbook/3.6.2/lib/net8.0/OfficeIMO.Reader.DocBook.dll \
/reference:/root/.nuget/packages/officeimo.reader.email/3.6.2/lib/net8.0/OfficeIMO.Reader.Email.dll \
/reference:/root/.nuget/packages/officeimo.reader.epub/3.6.2/lib/net8.0/OfficeIMO.Reader.Epub.dll \
/reference:/root/.nuget/packages/officeimo.reader.excel/3.6.2/lib/net8.0/OfficeIMO.Reader.Excel.dll \
/reference:/root/.nuget/packages/officeimo.reader.html/3.6.2/lib/net8.0/OfficeIMO.Reader.Html.dll \
/reference:/root/.nuget/packages/officeimo.reader.image/3.6.2/lib/net8.0/OfficeIMO.Reader.Image.dll \
/reference:/root/.nuget/packages/officeimo.reader.iwork/3.6.2/lib/net8.0/OfficeIMO.Reader.IWork.dll \
/reference:/root/.nuget/packages/officeimo.reader.json/3.6.2/lib/net8.0/OfficeIMO.Reader.Json.dll \
/reference:/root/.nuget/packages/officeimo.reader.latex/3.6.2/lib/net8.0/OfficeIMO.Reader.Latex.dll \
/reference:/root/.nuget/packages/officeimo.reader.markdown/3.6.2/lib/net8.0/OfficeIMO.Reader.Markdown.dll \
/reference:/root/.nuget/packages/officeimo.reader.notebook/3.6.2/lib/net8.0/OfficeIMO.Reader.Notebook.dll \
/reference:/root/.nuget/packages/officeimo.reader.onenote/3.6.2/lib/net8.0/OfficeIMO.Reader.OneNote.dll \
/reference:/root/.nuget/packages/officeimo.reader.opendocument/3.6.2/lib/net8.0/OfficeIMO.Reader.OpenDocument.dll \
/reference:/root/.nuget/packages/officeimo.reader.opml/3.6.2/lib/net8.0/OfficeIMO.Reader.Opml.dll \
/reference:/root/.nuget/packages/officeimo.reader.pdf/3.6.2/lib/net8.0/OfficeIMO.Reader.Pdf.dll \
/reference:/root/.nuget/packages/officeimo.reader.powerpoint/3.6.2/lib/net8.0/OfficeIMO.Reader.PowerPoint.dll \
/reference:/root/.nuget/packages/officeimo.reader.publisher/3.6.2/lib/net8.0/OfficeIMO.Reader.Publisher.dll \
/reference:/root/.nuget/packages/officeimo.reader.rtf/3.6.2/lib/net8.0/OfficeIMO.Reader.Rtf.dll \
/reference:/root/.nuget/packages/officeimo.reader.subtitles/3.6.2/lib/net8.0/OfficeIMO.Reader.Subtitles.dll \
/reference:/root/.nuget/packages/officeimo.reader.toml/3.6.2/lib/net8.0/OfficeIMO.Reader.Toml.dll \
/reference:/root/.nuget/packages/officeimo.reader.visio/3.6.2/lib/net8.0/OfficeIMO.Reader.Visio.dll \
/reference:/root/.nuget/packages/officeimo.reader.word/3.6.2/lib/net8.0/OfficeIMO.Reader.Word.dll \
/reference:/root/.nuget/packages/officeimo.reader.xml/3.6.2/lib/net8.0/OfficeIMO.Reader.Xml.dll \
/reference:/root/.nuget/packages/officeimo.reader.xps/3.6.2/lib/net8.0/OfficeIMO.Reader.Xps.dll \
/reference:/root/.nuget/packages/officeimo.reader.yaml/3.6.2/lib/net8.0/OfficeIMO.Reader.Yaml.dll \
/reference:/root/.nuget/packages/officeimo.reader.zip/3.6.2/lib/net8.0/OfficeIMO.Reader.Zip.dll \
/reference:/root/.nuget/packages/officeimo.rtf/3.6.2/lib/net8.0/OfficeIMO.Rtf.dll \
/reference:/root/.nuget/packages/officeimo.toml/3.6.2/lib/net8.0/OfficeIMO.Toml.dll \
/reference:/root/.nuget/packages/officeimo.visio/3.6.2/lib/net8.0/OfficeIMO.Visio.dll \
/reference:/root/.nuget/packages/officeimo.word/3.6.2/lib/net8.0/OfficeIMO.Word.dll \
/reference:/root/.nuget/packages/officeimo.word.html/3.6.2/lib/net8.0/OfficeIMO.Word.Html.dll \
/reference:/root/.nuget/packages/officeimo.word.markdown/3.6.2/lib/net8.0/OfficeIMO.Word.Markdown.dll \
/reference:/root/.nuget/packages/officeimo.word.pdf/3.6.2/lib/net8.0/OfficeIMO.Word.Pdf.dll \
/reference:/root/.nuget/packages/officeimo.xps/3.6.2/lib/net8.0/OfficeIMO.Xps.dll \
/reference:/root/.nuget/packages/officeimo.yaml/3.6.2/lib/net8.0/OfficeIMO.Yaml.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.AppContext.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Buffers.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Concurrent.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Immutable.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.NonGeneric.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Specialized.dll \
/reference:/root/.nuget/packages/system.commandline/2.0.0/lib/net8.0/System.CommandLine.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Annotations.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.DataAnnotations.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.EventBasedAsync.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Primitives.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.TypeConverter.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Configuration.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Console.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Core.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.Common.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.DataSetExtensions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Contracts.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Debug.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.DiagnosticSource.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.FileVersionInfo.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Process.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.StackTrace.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TextWriterTraceListener.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tools.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TraceSource.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tracing.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.Primitives.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Dynamic.Runtime.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Asn1.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Tar.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Calendars.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Extensions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.Brotli.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.FileSystem.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.ZipFile.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.AccessControl.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.DriveInfo.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Primitives.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Watcher.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.IsolatedStorage.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.MemoryMappedFiles.dll \
/reference:/root/.nuget/packages/system.io.packaging/10.0.8/lib/net8.0/System.IO.Packaging.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.AccessControl.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.UnmanagedMemoryStream.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Expressions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Parallel.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Queryable.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Memory.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.Json.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.HttpListener.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Mail.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NameResolution.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NetworkInformation.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Ping.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Primitives.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Quic.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Requests.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Security.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.ServicePoint.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Sockets.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebClient.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebHeaderCollection.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebProxy.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.Client.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.Vectors.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ObjectModel.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.DispatchProxy.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.ILGeneration.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.Lightweight.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Extensions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Metadata.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Primitives.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.TypeExtensions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Reader.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.ResourceManager.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Writer.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.Unsafe.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.VisualC.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Extensions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Handles.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.JavaScript.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.RuntimeInformation.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Intrinsics.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Loader.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Numerics.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Formatters.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Json.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Primitives.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Xml.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.AccessControl.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Claims.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Algorithms.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Cng.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Csp.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Encoding.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.OpenSsl.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Primitives.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.X509Certificates.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.Windows.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.SecureString.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceModel.Web.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceProcess.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.CodePages.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.Extensions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encodings.Web.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Json.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.RegularExpressions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Channels.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Overlapped.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Dataflow.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Extensions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Parallel.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Thread.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.ThreadPool.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Timer.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.Local.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ValueTuple.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.HttpUtility.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Windows.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Linq.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.ReaderWriter.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Serialization.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XDocument.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlDocument.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlSerializer.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.XDocument.dll \
/reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/WindowsBase.dll \
/debug+ /debug:portable /filealign:512 /optimize- \
/out:obj/Debug/net8.0/AccessVBAInspect.dll \
/refout:obj/Debug/net8.0/refint/AccessVBAInspect.dll \
/target:exe /warnaserror- /utf8output /deterministic+ /langversion:12.0 \
/analyzerconfig:obj/Debug/net8.0/AccessVBAInspect.GeneratedMSBuildEditorConfig.editorconfig \
/analyzerconfig:/usr/share/dotnet/sdk/8.0.428/Sdks/Microsoft.NET.Sdk/analyzers/build/config/analysislevel_8_default.globalconfig \
/analyzer:/usr/share/dotnet/sdk/8.0.428/Sdks/Microsoft.NET.Sdk/targets/../analyzers/Microsoft.CodeAnalysis.CSharp.NetAnalyzers.dll \
/analyzer:/usr/share/dotnet/sdk/8.0.428/Sdks/Microsoft.NET.Sdk/targets/../analyzers/Microsoft.CodeAnalysis.NetAnalyzers.dll \
/analyzer:/root/.nuget/packages/officeimo.toml/3.6.2 \
/analyzers/dotnet/cs/OfficeIMO.Toml.SourceGeneration.dll  \
/analyzer:/root/.nuget/packages/officeimo.yaml/3.6.2 \
/analyzers/dotnet/cs/OfficeIMO.Yaml.SourceGeneration.dll  \
/analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34 \
/analyzers/dotnet/cs/Microsoft.Interop.ComInterfaceGenerator.dll  \
/analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34 \
/analyzers/dotnet/cs/Microsoft.Interop.JavaScript.JSImportGenerator.dll  \
/analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34 \
/analyzers/dotnet/cs/Microsoft.Interop.LibraryImportGenerator.dll  \
/analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34 \
/analyzers/dotnet/cs/Microsoft.Interop.SourceGeneration.dll  \
/analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34 \
/analyzers/dotnet/cs/System.Text.Json.SourceGeneration.dll  \
/analyzer:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34 \
/analyzers/dotnet/cs/System.Text.RegularExpressions.Generator.dll  \
Program.cs \
obj/Debug/net8.0/AccessVBAInspect.GlobalUsings.g.cs \
"obj/Debug/net8.0/.NETCoreApp,Version=v8.0.AssemblyAttributes.cs" \
obj/Debug/net8.0/AccessVBAInspect.AssemblyInfo.cs 
/warnaserror+:NU1605,SYSLIB0011
```
### Reasoning

It exposes a fundamental difference between reconstructing a business capability and
preserving the accumulated knowledge embedded in an existing implementation.

Your senior is making a reasonable argument, but he is implicitly assuming that the business requirements can be extracted independently of the legacy implementation.

That assumption is precisely where things become interesting.
1. The dBASE generation was not necessarily primitive
The generation of small and medium businesses that built their back offices around dBASE was not simply storing customer records in a database.

They were implementing entire business systems:
- Accounting and financial reconciliation.
- Inventory and warehouse management.
- Customer and supplier relationships.
- Pricing rules and discount policies.
- Order processing and invoicing.
- Tax calculations.
- Exception handling and business-specific workflows.
And frequently all of this lived in one database, with FoxPro, Clipper, dBASE or Access providing the programming environment.


i presented my reasoning for extracting the legacy vb "code" to one of seniors. referencing that the code might be quite sophisticated - the whole generation of small and mid size businesses had their entire business back office and all - implemented in a single database - DBASE period. he replied that it is reasonable to express the "business tasks"  to LLM in business language then wait - not very long - for it to implement it on new platforms instead of hoping to find gold in "late gold rush" soil when little gold remained not already taken . i replied that hey look at audiophiles they value  thorens turn tables - they restore and  hunt used   but they never ever rebuild it from scratch
I think your Thorens analogy is considerably stronger than it might initially appear. It exposes a fundamental difference between reconstructing a business capability and preserving the accumulated knowledge embedded in an existing implementation.

Your senior is making a reasonable argument, but he is implicitly assuming that the business requirements can be extracted independently of the legacy implementation.

That assumption is precisely where things become interesting.
1. The dBASE generation was not necessarily primitive
The generation of small and medium businesses that built their back offices around dBASE was not simply storing customer records in a database.

They were implementing entire business systems:
- Accounting and financial reconciliation.
- Inventory and warehouse management.
- Customer and supplier relationships.
- Pricing rules and discount policies.
- Order processing and invoicing.
- Tax calculations.
- Exception handling and business-specific workflows.
And frequently all of this lived in one database, with FoxPro, Clipper, dBASE or Access providing the programming environment.

The resulting system might have been architecturally primitive by today's standards, but its business logic could be extraordinarily sophisticated.

More importantly, some of that sophistication was never documented anywhere except in the code.
2. The LLM argument has an interesting hidden assumption
Your senior's proposition is essentially:
1. Interview the business.
2. Express business tasks in natural language.
3. Ask an LLM to implement them on a modern platform.
4. Validate the resulting application.
This is a perfectly reasonable greenfield development strategy.

But legacy modernization is not necessarily greenfield development.

Consider an old invoicing application. The business user might describe it as:
Calculate the invoice, apply discounts, calculate taxes and produce the final amount.

An LLM can implement that in minutes.

But what about:
- Historical tax exceptions?
- Rounding accumulated at line-item versus invoice level?
- Special treatment of returned goods?
- Customer-specific contractual pricing?
- Corrections to previously issued invoices?
- Rules that apply only to transactions created before a particular date?
The business user might not even remember these rules. They may have been implemented twenty years ago and have been operating correctly ever since.

The absence of a business requirement in someone's memory does not mean the requirement never existed.
3. The Thorens analogy: restoration versus reinvention
9
Thorens is an excellent example.

An audiophile restoring a vintage Thorens is not necessarily claiming that the original engineering is superior to every modern design.

The attraction is that the original object embodies:
- Engineering decisions accumulated over time.
- A particular mechanical architecture.
- Materials and construction techniques.
- A known, observable operating behavior.
- A historical design that can be inspected, repaired and appreciated.
The restoration is not an attempt to rediscover the original engineering from a verbal description of what a turntable should do.

And your point is even more interesting: audiophiles do not generally regard a modern 3D-printed imitation as an equivalent replacement merely because it reproduces the same nominal functionality.
4. There is a third strategy between the two positions
I would actually avoid presenting this as a choice between extracting every line of legacy code and asking an LLM to rebuild everything.

There is a more defensible approach:
Legacy implementation as an evidence source
Legacy database and code

Stored procedures, forms, modules, queries, relationships
Code extraction

Recover executable logic and dependencies
Behavioral analysis

Discover implicit rules and edge cases
Verified business knowledge

Documented rules, test cases, exceptions and dependencies
LLM-assisted modernization

Reimplementation on the selected modern platform
The extraction itself doesn't have to produce reusable modern code. It produces evidence.

That distinction is important.

Even if 80% of the extracted code turns out to be obsolete, the remaining 20% might contain the most valuable business knowledge in the entire application.
5. The argument I would take back to your senior
I would phrase it this way:
I agree that asking an LLM to implement business requirements on a modern platform is a viable approach. However, I would distinguish between requirements that the business can articulate today and business rules that are already embedded in the existing implementation.

The legacy code is not necessarily valuable because we intend to preserve it. It is valuable because it provides an independent source of evidence about how the business actually operates, including exceptions that may no longer be remembered or documented.

We should not assume that everything worth recovering is still available through a business interview.

And perhaps the most important sentence:

An LLM can generate a new implementation of known requirements. It cannot reliably reconstruct requirements that nobody knows they forgot.

That, I think, is the strongest version of your Thorens argument.

You are not advocating preservation for preservation's sake. You are advocating against destroying an evidence source before determining whether it contains something irreplaceable.
For that legacy modernization debate, here’s an AI-native sprint option.
Ad
Ad options
Learn more

i will not say it in public but  it is obvious that in areas like Florida with highly speculative market and crediting rules there still exist businesses which sole Foundation is "one tricky query" proving borrower is the veteran or something similar. and it is uncertain the LLM will invent it . A lot of law matters is about precise / inpresice phrasing. in the business'es main app it is written in plain english
Yes. And I think you have just introduced an even more compelling argument: sometimes the entire competitive advantage of a small business is encoded in a remarkably small piece of logic.

Imagine a Florida mortgage broker, title company, insurance intermediary, or specialist lender. Its main application might look almost embarrassingly simple by modern software standards.

Yet one query might determine whether a borrower qualifies for a particular program.

For example:
- Is the borrower eligible under a particular veteran-related provision?
- Does the property qualify under a particular geographic exception?
- Does the applicant satisfy a specific historical or contractual condition?
- Is a particular combination of ownership, occupancy and financing status sufficient?
The interesting part is that the rule might be implemented in SQL, VBA, or even a saved query with a descriptive name.

And the actual implementation might be something like:
SELECT ...
FROM Borrowers
WHERE ...
  AND ...
  AND ...
But the meaning of those predicates might represent years of accumulated interpretation of contractual language, regulatory requirements and operational experience.
The legal-language problem
Your observation about precise and imprecise wording is particularly important.

In law and financial operations, these expressions are not interchangeable:
- "must be a veteran"
- "must have served"
- "must be eligible for veteran benefits"
- "must have qualifying service"
- "must be the original borrower"
Each can describe a different population.

An LLM can generate plausible interpretations of those phrases. That is not the same as establishing which interpretation the business has historically implemented and relied upon.

There is also a particularly dangerous asymmetry:

A generated implementation can look entirely reasonable while silently changing the eligibility boundary.

That is much harder to detect than a compiler error.
The small-business survival advantage
There is another aspect worth considering.

A business doesn't necessarily need a sophisticated application to have a sophisticated business model.

Sometimes its competitive advantage is precisely that it has discovered a narrow, underserved segment and developed a repeatable way to process it.

The application may contain only a few dozen queries and several VBA modules. But those queries encode the operational knowledge that allows the business to exist.

This is why I would distinguish three different assets:
Asset	What it preserves
Database	Historical business facts
Queries and code	Operational rules and interpretations
Business interviews	People's current understanding of the rules
None is a complete substitute for the others.

And there is one more subtle point: a legacy query is evidence of how the business operated, not automatically proof that its interpretation was legally correct. Modernization must preserve the distinction between historical behavior and independently validated compliance requirements.
I would actually summarize your entire position with this:

The purpose of legacy code extraction is not necessarily to save the code. It is to avoid throwing away business knowledge merely because nobody thought it was important enough to document.

Your Thorens analogy fits beautifully here. The value of the old object isn't determined by how many new objects can be manufactured to perform the same nominal function. Sometimes the valuable thing is the accumulated knowledge embodied in the original.

#### Building

```sh
 cp /root/.nuget/packages/anglesharp.css/1.1.3/lib/net8.0/AngleSharp.Css.dll  .
 cp /root/.nuget/packages/anglesharp/1.8.3/lib/net8.0/AngleSharp.dll  .
 cp /root/.nuget/packages/dbaclientx.dbf/1.0.12/lib/net8.0/DbaClientX.Dbf.dll  .
 cp /root/.nuget/packages/documentformat.openxml/3.5.1/lib/net8.0/DocumentFormat.OpenXml.dll  .
 cp /root/.nuget/packages/documentformat.openxml.framework/3.5.1/lib/net8.0/DocumentFormat.OpenXml.Framework.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.CSharp.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.Core.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Primitives.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Registry.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/mscorlib.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/netstandard.dll  .
 cp /root/.nuget/packages/officeimo.access/3.6.2/lib/net8.0/OfficeIMO.Access.dll  .
 cp /root/.nuget/packages/officeimo.core/3.6.2/lib/net8.0/OfficeIMO.Core.dll  .
 cp /root/.nuget/packages/officeimo/3.6.2/lib/net8.0/OfficeIMO.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.AppContext.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Buffers.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Concurrent.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Immutable.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.NonGeneric.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Specialized.dll  .
 cp /root/.nuget/packages/system.commandline/2.0.0/lib/net8.0/System.CommandLine.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Annotations.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.DataAnnotations.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.EventBasedAsync.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Primitives.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.TypeConverter.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Configuration.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Console.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Core.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.Common.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.DataSetExtensions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Contracts.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Debug.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.DiagnosticSource.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.FileVersionInfo.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Process.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.StackTrace.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TextWriterTraceListener.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tools.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TraceSource.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tracing.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.Primitives.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Dynamic.Runtime.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Asn1.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Tar.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Calendars.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Extensions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.Brotli.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.FileSystem.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.ZipFile.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.AccessControl.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.DriveInfo.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Primitives.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Watcher.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.IsolatedStorage.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.MemoryMappedFiles.dll  .
 cp /root/.nuget/packages/system.io.packaging/10.0.8/lib/net8.0/System.IO.Packaging.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.AccessControl.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.UnmanagedMemoryStream.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Expressions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Parallel.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Queryable.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Memory.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.Json.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.HttpListener.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Mail.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NameResolution.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NetworkInformation.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Ping.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Primitives.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Quic.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Requests.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Security.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.ServicePoint.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Sockets.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebClient.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebHeaderCollection.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebProxy.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.Client.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.Vectors.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ObjectModel.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.DispatchProxy.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.ILGeneration.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.Lightweight.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Extensions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Metadata.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Primitives.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.TypeExtensions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Reader.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.ResourceManager.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Writer.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.Unsafe.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.VisualC.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Extensions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Handles.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.JavaScript.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.RuntimeInformation.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Intrinsics.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Loader.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Numerics.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Formatters.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Json.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Primitives.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Xml.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.AccessControl.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Claims.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Algorithms.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Cng.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Csp.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Encoding.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.OpenSsl.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Primitives.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.X509Certificates.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.Windows.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.SecureString.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceModel.Web.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceProcess.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.CodePages.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.Extensions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encodings.Web.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Json.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.RegularExpressions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Channels.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Overlapped.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Dataflow.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Extensions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Parallel.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Thread.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.ThreadPool.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Timer.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.Local.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ValueTuple.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.HttpUtility.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Windows.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Linq.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.ReaderWriter.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Serialization.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XDocument.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlDocument.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlSerializer.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.XDocument.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/WindowsBase.dll .

/usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /unsafe- /checked- /nowarn:1701,1702,1701,1702 /fullpaths /nostdlib+ /errorreport:prompt /warn:8 /define:TRACE;DEBUG;NET;NET8_0 /highentropyva+ /nullable:enable /reference:AngleSharp.Css.dll /reference:AngleSharp.dll /reference:mscorlib.dll /reference:netstandard.dll /reference:OfficeIMO.Access.dll /reference:OfficeIMO.Core.dll /reference:OfficeIMO.dll /reference:System.Collections.dll /reference:System.Collections.Specialized.dll /reference:System.CommandLine.dll /reference:System.ComponentModel.Annotations.dll /reference:System.ComponentModel.DataAnnotations.dll /reference:System.ComponentModel.dll /reference:System.Configuration.dll /reference:System.Console.dll /reference:System.Core.dll /reference:System.Data.Common.dll /reference:System.Data.DataSetExtensions.dll /reference:System.Data.dll /reference:System.Diagnostics.Debug.dll /reference:System.dll /reference:System.Globalization.dll /reference:System.IO.dll /reference:System.IO.FileSystem.dll /reference:System.Linq.dll /reference:System.Linq.Expressions.dll /reference:System.Reflection.dll /reference:System.Runtime.dll /reference:System.Runtime.Loader.dll /reference:System.Security.dll /reference:System.Security.Principal.dll /reference:System.Text.Encoding.dll /reference:System.Text.RegularExpressions.dll /reference:System.Windows.dll /reference:System.Xml.dll /reference:System.Xml.Linq.dll /reference:WindowsBase.dll /debug+ /debug:portable /filealign:512 /optimize- /out:AccessVBAInspect.dll /target:exe /warnaserror- /utf8output /langversion:12.0 Program.cs

/usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /unsafe- /checked- /nowarn:1701,1702,1701,1702 /fullpaths /nostdlib+ /errorreport:prompt /warn:8 /define:TRACE;DEBUG;NET;NET8_0 /highentropyva+ /nullable:enable /reference:AngleSharp.Css.dll /reference:AngleSharp.dll /reference:/root/.nuget/packages/dbaclientx.dbf/1.0.12/lib/net8.0/DbaClientX.Dbf.dll /reference:/root/.nuget/packages/documentformat.openxml/3.5.1/lib/net8.0/DocumentFormat.OpenXml.dll /reference:/root/.nuget/packages/documentformat.openxml.framework/3.5.1/lib/net8.0/DocumentFormat.OpenXml.Framework.dll /reference:Microsoft.CSharp.dll /reference:Microsoft.VisualBasic.Core.dll /reference:Microsoft.VisualBasic.dll /reference:Microsoft.Win32.Primitives.dll /reference:Microsoft.Win32.Registry.dll /reference:mscorlib.dll /reference:netstandard.dll /reference:/root/.nuget/packages/officeimo.access/3.6.2/lib/net8.0/OfficeIMO.Access.dll /reference:/root/.nuget/packages/officeimo.core/3.6.2/lib/net8.0/OfficeIMO.Core.dll /reference:/root/.nuget/packages/officeimo/3.6.2/lib/net8.0/OfficeIMO.dll /reference:System.AppContext.dll /reference:System.Buffers.dll /reference:System.Collections.Concurrent.dll /reference:System.Collections.dll /reference:System.Collections.Immutable.dll /reference:System.Collections.NonGeneric.dll /reference:System.Collections.Specialized.dll /reference:/root/.nuget/packages/system.commandline/2.0.0/lib/net8.0/System.CommandLine.dll /reference:System.ComponentModel.Annotations.dll /reference:System.ComponentModel.DataAnnotations.dll /reference:System.ComponentModel.dll /reference:System.ComponentModel.EventBasedAsync.dll /reference:System.ComponentModel.Primitives.dll /reference:System.ComponentModel.TypeConverter.dll /reference:System.Configuration.dll /reference:System.Console.dll /reference:System.Core.dll /reference:System.Data.Common.dll /reference:System.Data.DataSetExtensions.dll /reference:System.Data.dll /reference:System.Diagnostics.Contracts.dll /reference:System.Diagnostics.Debug.dll /reference:System.Diagnostics.DiagnosticSource.dll /reference:System.Diagnostics.FileVersionInfo.dll /reference:System.Diagnostics.Process.dll /reference:System.Diagnostics.StackTrace.dll /reference:System.Diagnostics.TextWriterTraceListener.dll /reference:System.Diagnostics.Tools.dll /reference:System.Diagnostics.TraceSource.dll /reference:System.Diagnostics.Tracing.dll /reference:System.dll /reference:System.Drawing.dll /reference:System.Drawing.Primitives.dll /reference:System.Dynamic.Runtime.dll /reference:System.Formats.Asn1.dll /reference:System.Formats.Tar.dll /reference:System.Globalization.Calendars.dll /reference:System.Globalization.dll /reference:System.Globalization.Extensions.dll /reference:System.IO.Compression.Brotli.dll /reference:System.IO.Compression.dll /reference:System.IO.Compression.FileSystem.dll /reference:System.IO.Compression.ZipFile.dll /reference:System.IO.dll /reference:System.IO.FileSystem.AccessControl.dll /reference:System.IO.FileSystem.dll /reference:System.IO.FileSystem.DriveInfo.dll /reference:System.IO.FileSystem.Primitives.dll /reference:System.IO.FileSystem.Watcher.dll /reference:System.IO.IsolatedStorage.dll /reference:System.IO.MemoryMappedFiles.dll /reference:/root/.nuget/packages/system.io.packaging/10.0.8/lib/net8.0/System.IO.Packaging.dll /reference:System.IO.Pipes.AccessControl.dll /reference:System.IO.Pipes.dll /reference:System.IO.UnmanagedMemoryStream.dll /reference:System.Linq.dll /reference:System.Linq.Expressions.dll /reference:System.Linq.Parallel.dll /reference:System.Linq.Queryable.dll /reference:System.Memory.dll /reference:System.Net.dll /reference:System.Net.Http.dll /reference:System.Net.Http.Json.dll /reference:System.Net.HttpListener.dll /reference:System.Net.Mail.dll /reference:System.Net.NameResolution.dll /reference:System.Net.NetworkInformation.dll /reference:System.Net.Ping.dll /reference:System.Net.Primitives.dll /reference:System.Net.Quic.dll /reference:System.Net.Requests.dll /reference:System.Net.Security.dll /reference:System.Net.ServicePoint.dll /reference:System.Net.Sockets.dll /reference:System.Net.WebClient.dll /reference:System.Net.WebHeaderCollection.dll /reference:System.Net.WebProxy.dll /reference:System.Net.WebSockets.Client.dll /reference:System.Net.WebSockets.dll /reference:System.Numerics.dll /reference:System.Numerics.Vectors.dll /reference:System.ObjectModel.dll /reference:System.Reflection.DispatchProxy.dll /reference:System.Reflection.dll /reference:System.Reflection.Emit.dll /reference:System.Reflection.Emit.ILGeneration.dll /reference:System.Reflection.Emit.Lightweight.dll /reference:System.Reflection.Extensions.dll /reference:System.Reflection.Metadata.dll /reference:System.Reflection.Primitives.dll /reference:System.Reflection.TypeExtensions.dll /reference:System.Resources.Reader.dll /reference:System.Resources.ResourceManager.dll /reference:System.Resources.Writer.dll /reference:System.Runtime.CompilerServices.Unsafe.dll /reference:System.Runtime.CompilerServices.VisualC.dll /reference:System.Runtime.dll /reference:System.Runtime.Extensions.dll /reference:System.Runtime.Handles.dll /reference:System.Runtime.InteropServices.dll /reference:System.Runtime.InteropServices.JavaScript.dll /reference:System.Runtime.InteropServices.RuntimeInformation.dll /reference:System.Runtime.Intrinsics.dll /reference:System.Runtime.Loader.dll /reference:System.Runtime.Numerics.dll /reference:System.Runtime.Serialization.dll /reference:System.Runtime.Serialization.Formatters.dll /reference:System.Runtime.Serialization.Json.dll /reference:System.Runtime.Serialization.Primitives.dll /reference:System.Runtime.Serialization.Xml.dll /reference:System.Security.AccessControl.dll /reference:System.Security.Claims.dll /reference:System.Security.Cryptography.Algorithms.dll /reference:System.Security.Cryptography.Cng.dll /reference:System.Security.Cryptography.Csp.dll /reference:System.Security.Cryptography.dll /reference:System.Security.Cryptography.Encoding.dll /reference:System.Security.Cryptography.OpenSsl.dll /reference:System.Security.Cryptography.Primitives.dll /reference:System.Security.Cryptography.X509Certificates.dll /reference:System.Security.dll /reference:System.Security.Principal.dll /reference:System.Security.Principal.Windows.dll /reference:System.Security.SecureString.dll /reference:System.ServiceModel.Web.dll /reference:System.ServiceProcess.dll /reference:System.Text.Encoding.CodePages.dll /reference:System.Text.Encoding.dll /reference:System.Text.Encoding.Extensions.dll /reference:System.Text.Encodings.Web.dll /reference:System.Text.Json.dll /reference:System.Text.RegularExpressions.dll /reference:System.Threading.Channels.dll /reference:System.Threading.dll /reference:System.Threading.Overlapped.dll /reference:System.Threading.Tasks.Dataflow.dll /reference:System.Threading.Tasks.dll /reference:System.Threading.Tasks.Extensions.dll /reference:System.Threading.Tasks.Parallel.dll /reference:System.Threading.Thread.dll /reference:System.Threading.ThreadPool.dll /reference:System.Threading.Timer.dll /reference:System.Transactions.dll /reference:System.Transactions.Local.dll /reference:System.ValueTuple.dll /reference:System.Web.dll /reference:System.Web.HttpUtility.dll /reference:System.Windows.dll /reference:System.Xml.dll /reference:System.Xml.Linq.dll /reference:System.Xml.ReaderWriter.dll /reference:System.Xml.Serialization.dll /reference:System.Xml.XDocument.dll /reference:System.Xml.XmlDocument.dll /reference:System.Xml.XmlSerializer.dll /reference:System.Xml.XPath.dll /reference:System.Xml.XPath.XDocument.dll /reference:WindowsBase.dll /debug+ /debug:portable /filealign:512 /optimize- /out:obj/Debug/net8.0/AccessVBAInspect.dll /refout:obj/Debug/net8.0/refint/AccessVBAInspect.dll /target:exe /warnaserror- /utf8output /deterministic+ /langversion:12.0 Program.cs


/usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /unsafe- /checked- /nowarn:1701,1702,1701,1702 /fullpaths /nostdlib+ /errorreport:prompt /warn:8 /define:TRACE;DEBUG;NET;NET8_0 /highentropyva+ /nullable:enable /reference:/root/.nuget/packages/anglesharp.css/1.1.3/lib/net8.0/AngleSharp.Css.dll /reference:/root/.nuget/packages/anglesharp/1.8.3/lib/net8.0/AngleSharp.dll /reference:/root/.nuget/packages/dbaclientx.dbf/1.0.12/lib/net8.0/DbaClientX.Dbf.dll /reference:/root/.nuget/packages/documentformat.openxml/3.5.1/lib/net8.0/DocumentFormat.OpenXml.dll /reference:/root/.nuget/packages/documentformat.openxml.framework/3.5.1/lib/net8.0/DocumentFormat.OpenXml.Framework.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.CSharp.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Registry.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/mscorlib.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/netstandard.dll /reference:/root/.nuget/packages/officeimo.access/3.6.2/lib/net8.0/OfficeIMO.Access.dll /reference:/root/.nuget/packages/officeimo.core/3.6.2/lib/net8.0/OfficeIMO.Core.dll /reference:/root/.nuget/packages/officeimo/3.6.2/lib/net8.0/OfficeIMO.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.AppContext.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Buffers.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Concurrent.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Immutable.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.NonGeneric.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Specialized.dll /reference:/root/.nuget/packages/system.commandline/2.0.0/lib/net8.0/System.CommandLine.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Annotations.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.DataAnnotations.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.EventBasedAsync.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.TypeConverter.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Configuration.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Console.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.Common.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.DataSetExtensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Contracts.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Debug.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.DiagnosticSource.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.FileVersionInfo.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Process.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.StackTrace.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TextWriterTraceListener.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tools.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TraceSource.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tracing.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Dynamic.Runtime.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Asn1.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Tar.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Calendars.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.Brotli.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.FileSystem.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.ZipFile.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.DriveInfo.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Watcher.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.IsolatedStorage.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.MemoryMappedFiles.dll /reference:/root/.nuget/packages/system.io.packaging/10.0.8/lib/net8.0/System.IO.Packaging.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.UnmanagedMemoryStream.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Expressions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Parallel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Queryable.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Memory.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.HttpListener.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Mail.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NameResolution.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NetworkInformation.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Ping.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Quic.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Requests.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Security.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.ServicePoint.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Sockets.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebClient.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebHeaderCollection.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebProxy.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.Client.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.Vectors.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ObjectModel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.DispatchProxy.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.ILGeneration.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.Lightweight.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Metadata.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.TypeExtensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Reader.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.ResourceManager.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Writer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.Unsafe.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.VisualC.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Handles.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.JavaScript.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.RuntimeInformation.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Intrinsics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Loader.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Numerics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Formatters.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Claims.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Algorithms.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Cng.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Csp.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Encoding.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.OpenSsl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.X509Certificates.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.Windows.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.SecureString.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceModel.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceProcess.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.CodePages.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encodings.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.RegularExpressions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Channels.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Overlapped.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Dataflow.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Parallel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Thread.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.ThreadPool.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Timer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.Local.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ValueTuple.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.HttpUtility.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Windows.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Linq.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.ReaderWriter.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Serialization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlSerializer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.XDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/WindowsBase.dll /debug+ /debug:portable /filealign:512 /optimize- /out:obj/Debug/net8.0/AccessVBAInspect.dll /refout:obj/Debug/net8.0/refint/AccessVBAInspect.dll /target:exe /warnaserror- /utf8output /deterministic+ /langversion:12.0 Program.cs
/usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /unsafe- /checked- /nowarn:1701,1702,1701,1702 /fullpaths /nostdlib+ /errorreport:prompt /warn:8 /define:TRACE;DEBUG;NET;NET8_0 /highentropyva+ /nullable:enable /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.CSharp.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.VisualBasic.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.Win32.Registry.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/mscorlib.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/netstandard.dll /reference:/root/.nuget/packages/officeimo.access/3.6.2/lib/net8.0/OfficeIMO.Access.dll /reference:/root/.nuget/packages/officeimo.archives/3.6.2/lib/net8.0/OfficeIMO.Archives.dll /reference:/root/.nuget/packages/officeimo.asciidoc/3.6.2/lib/net8.0/OfficeIMO.AsciiDoc.dll /reference:/root/.nuget/packages/officeimo.asciidoc.markdown/3.6.2/lib/net8.0/OfficeIMO.AsciiDoc.Markdown.dll /reference:/root/.nuget/packages/officeimo.chm/3.6.2/lib/net8.0/OfficeIMO.Chm.dll /reference:/root/.nuget/packages/officeimo.core/3.6.2/lib/net8.0/OfficeIMO.Core.dll /reference:/root/.nuget/packages/officeimo.csv/3.6.2/lib/net8.0/OfficeIMO.CSV.dll /reference:/root/.nuget/packages/officeimo.data.conversions/3.6.2/lib/net8.0/OfficeIMO.Data.Conversions.dll /reference:/root/.nuget/packages/officeimo.data.conversions.excel/3.6.2/lib/net8.0/OfficeIMO.Data.Conversions.Excel.dll /reference:/root/.nuget/packages/officeimo.djvu/3.6.2/lib/net8.0/OfficeIMO.DjVu.dll /reference:/root/.nuget/packages/officeimo/3.6.2/lib/net8.0/OfficeIMO.dll /reference:/root/.nuget/packages/officeimo.docbook/3.6.2/lib/net8.0/OfficeIMO.DocBook.dll /reference:/root/.nuget/packages/officeimo.email/3.6.2/lib/net8.0/OfficeIMO.Email.dll /reference:/root/.nuget/packages/officeimo.email.html/3.6.2/lib/net8.0/OfficeIMO.Email.Html.dll /reference:/root/.nuget/packages/officeimo.email.image/3.6.2/lib/net8.0/OfficeIMO.Email.Image.dll /reference:/root/.nuget/packages/officeimo.epub/3.6.2/lib/net8.0/OfficeIMO.Epub.dll /reference:/root/.nuget/packages/officeimo.excel/3.6.2/lib/net8.0/OfficeIMO.Excel.dll /reference:/root/.nuget/packages/officeimo.excel.pdf/3.6.2/lib/net8.0/OfficeIMO.Excel.Pdf.dll /reference:/root/.nuget/packages/officeimo.html.anglesharp/3.6.2/lib/net8.0/OfficeIMO.Html.AngleSharp.dll /reference:/root/.nuget/packages/officeimo.html.core/3.6.2/lib/net8.0/OfficeIMO.Html.Core.dll /reference:/root/.nuget/packages/officeimo.html/3.6.2/lib/net8.0/OfficeIMO.Html.dll /reference:/root/.nuget/packages/officeimo.html.pdf/3.6.2/lib/net8.0/OfficeIMO.Html.Pdf.dll /reference:/root/.nuget/packages/officeimo.html.rtf/3.6.2/lib/net8.0/OfficeIMO.Html.Rtf.dll /reference:/root/.nuget/packages/officeimo.iwork/3.6.2/lib/net8.0/OfficeIMO.IWork.dll /reference:/root/.nuget/packages/officeimo.latex/3.6.2/lib/net8.0/OfficeIMO.Latex.dll /reference:/root/.nuget/packages/officeimo.latex.markdown/3.6.2/lib/net8.0/OfficeIMO.Latex.Markdown.dll /reference:/root/.nuget/packages/officeimo.markdown/3.6.2/lib/net8.0/OfficeIMO.Markdown.dll /reference:/root/.nuget/packages/officeimo.markdown.html/3.6.2/lib/net8.0/OfficeIMO.Markdown.Html.dll /reference:/root/.nuget/packages/officeimo.markdown.pdf/3.6.2/lib/net8.0/OfficeIMO.Markdown.Pdf.dll /reference:/root/.nuget/packages/officeimo.mhtml/3.6.2/lib/net8.0/OfficeIMO.Mhtml.dll /reference:/root/.nuget/packages/officeimo.ocr/3.6.2/lib/net8.0/OfficeIMO.Ocr.dll /reference:/root/.nuget/packages/officeimo.onenote/3.6.2/lib/net8.0/OfficeIMO.OneNote.dll /reference:/root/.nuget/packages/officeimo.onenote.markdown/3.6.2/lib/net8.0/OfficeIMO.OneNote.Markdown.dll /reference:/root/.nuget/packages/officeimo.opendocument/3.6.2/lib/net8.0/OfficeIMO.OpenDocument.dll /reference:/root/.nuget/packages/officeimo.opml/3.6.2/lib/net8.0/OfficeIMO.Opml.dll /reference:/root/.nuget/packages/officeimo.pdf/3.6.2/lib/net8.0/OfficeIMO.Pdf.dll /reference:/root/.nuget/packages/officeimo.pdf.excel/3.6.2/lib/net8.0/OfficeIMO.Pdf.Excel.dll /reference:/root/.nuget/packages/officeimo.pdf.ocr/3.6.2/lib/net8.0/OfficeIMO.Pdf.Ocr.dll /reference:/root/.nuget/packages/officeimo.pdf.powerpoint/3.6.2/lib/net8.0/OfficeIMO.Pdf.PowerPoint.dll /reference:/root/.nuget/packages/officeimo.pdf.word/3.6.2/lib/net8.0/OfficeIMO.Pdf.Word.dll /reference:/root/.nuget/packages/officeimo.powerpoint/3.6.2/lib/net8.0/OfficeIMO.PowerPoint.dll /reference:/root/.nuget/packages/officeimo.powerpoint.html/3.6.2/lib/net8.0/OfficeIMO.PowerPoint.Html.dll /reference:/root/.nuget/packages/officeimo.powerpoint.pdf/3.6.2/lib/net8.0/OfficeIMO.PowerPoint.Pdf.dll /reference:/root/.nuget/packages/officeimo.publisher/3.6.2/lib/net8.0/OfficeIMO.Publisher.dll /reference:/root/.nuget/packages/officeimo.reader.all/3.6.2/lib/net8.0/OfficeIMO.Reader.All.dll /reference:/root/.nuget/packages/officeimo.reader.asciidoc/3.6.2/lib/net8.0/OfficeIMO.Reader.AsciiDoc.dll /reference:/root/.nuget/packages/officeimo.reader.chm/3.6.2/lib/net8.0/OfficeIMO.Reader.Chm.dll /reference:/root/.nuget/packages/officeimo.reader.core/3.6.2/lib/net8.0/OfficeIMO.Reader.Core.dll /reference:/root/.nuget/packages/officeimo.reader.csv/3.6.2/lib/net8.0/OfficeIMO.Reader.Csv.dll /reference:/root/.nuget/packages/officeimo.reader.dbf/3.6.2/lib/net8.0/OfficeIMO.Reader.Dbf.dll /reference:/root/.nuget/packages/officeimo.reader.djvu/3.6.2/lib/net8.0/OfficeIMO.Reader.DjVu.dll /reference:/root/.nuget/packages/officeimo.reader.docbook/3.6.2/lib/net8.0/OfficeIMO.Reader.DocBook.dll /reference:/root/.nuget/packages/officeimo.reader.email/3.6.2/lib/net8.0/OfficeIMO.Reader.Email.dll /reference:/root/.nuget/packages/officeimo.reader.epub/3.6.2/lib/net8.0/OfficeIMO.Reader.Epub.dll /reference:/root/.nuget/packages/officeimo.reader.excel/3.6.2/lib/net8.0/OfficeIMO.Reader.Excel.dll /reference:/root/.nuget/packages/officeimo.reader.html/3.6.2/lib/net8.0/OfficeIMO.Reader.Html.dll /reference:/root/.nuget/packages/officeimo.reader.image/3.6.2/lib/net8.0/OfficeIMO.Reader.Image.dll /reference:/root/.nuget/packages/officeimo.reader.iwork/3.6.2/lib/net8.0/OfficeIMO.Reader.IWork.dll /reference:/root/.nuget/packages/officeimo.reader.json/3.6.2/lib/net8.0/OfficeIMO.Reader.Json.dll /reference:/root/.nuget/packages/officeimo.reader.latex/3.6.2/lib/net8.0/OfficeIMO.Reader.Latex.dll /reference:/root/.nuget/packages/officeimo.reader.markdown/3.6.2/lib/net8.0/OfficeIMO.Reader.Markdown.dll /reference:/root/.nuget/packages/officeimo.reader.notebook/3.6.2/lib/net8.0/OfficeIMO.Reader.Notebook.dll /reference:/root/.nuget/packages/officeimo.reader.onenote/3.6.2/lib/net8.0/OfficeIMO.Reader.OneNote.dll /reference:/root/.nuget/packages/officeimo.reader.opendocument/3.6.2/lib/net8.0/OfficeIMO.Reader.OpenDocument.dll /reference:/root/.nuget/packages/officeimo.reader.opml/3.6.2/lib/net8.0/OfficeIMO.Reader.Opml.dll /reference:/root/.nuget/packages/officeimo.reader.pdf/3.6.2/lib/net8.0/OfficeIMO.Reader.Pdf.dll /reference:/root/.nuget/packages/officeimo.reader.powerpoint/3.6.2/lib/net8.0/OfficeIMO.Reader.PowerPoint.dll /reference:/root/.nuget/packages/officeimo.reader.publisher/3.6.2/lib/net8.0/OfficeIMO.Reader.Publisher.dll /reference:/root/.nuget/packages/officeimo.reader.rtf/3.6.2/lib/net8.0/OfficeIMO.Reader.Rtf.dll /reference:/root/.nuget/packages/officeimo.reader.subtitles/3.6.2/lib/net8.0/OfficeIMO.Reader.Subtitles.dll /reference:/root/.nuget/packages/officeimo.reader.toml/3.6.2/lib/net8.0/OfficeIMO.Reader.Toml.dll /reference:/root/.nuget/packages/officeimo.reader.visio/3.6.2/lib/net8.0/OfficeIMO.Reader.Visio.dll /reference:/root/.nuget/packages/officeimo.reader.word/3.6.2/lib/net8.0/OfficeIMO.Reader.Word.dll /reference:/root/.nuget/packages/officeimo.reader.xml/3.6.2/lib/net8.0/OfficeIMO.Reader.Xml.dll /reference:/root/.nuget/packages/officeimo.reader.xps/3.6.2/lib/net8.0/OfficeIMO.Reader.Xps.dll /reference:/root/.nuget/packages/officeimo.reader.yaml/3.6.2/lib/net8.0/OfficeIMO.Reader.Yaml.dll /reference:/root/.nuget/packages/officeimo.reader.zip/3.6.2/lib/net8.0/OfficeIMO.Reader.Zip.dll /reference:/root/.nuget/packages/officeimo.rtf/3.6.2/lib/net8.0/OfficeIMO.Rtf.dll /reference:/root/.nuget/packages/officeimo.toml/3.6.2/lib/net8.0/OfficeIMO.Toml.dll /reference:/root/.nuget/packages/officeimo.visio/3.6.2/lib/net8.0/OfficeIMO.Visio.dll /reference:/root/.nuget/packages/officeimo.word/3.6.2/lib/net8.0/OfficeIMO.Word.dll /reference:/root/.nuget/packages/officeimo.word.html/3.6.2/lib/net8.0/OfficeIMO.Word.Html.dll /reference:/root/.nuget/packages/officeimo.word.markdown/3.6.2/lib/net8.0/OfficeIMO.Word.Markdown.dll /reference:/root/.nuget/packages/officeimo.word.pdf/3.6.2/lib/net8.0/OfficeIMO.Word.Pdf.dll /reference:/root/.nuget/packages/officeimo.xps/3.6.2/lib/net8.0/OfficeIMO.Xps.dll /reference:/root/.nuget/packages/officeimo.yaml/3.6.2/lib/net8.0/OfficeIMO.Yaml.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.AppContext.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Buffers.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Concurrent.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Immutable.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.NonGeneric.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.Specialized.dll /reference:/root/.nuget/packages/system.commandline/2.0.0/lib/net8.0/System.CommandLine.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Annotations.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.DataAnnotations.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.EventBasedAsync.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.TypeConverter.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Configuration.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Console.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Core.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.Common.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.DataSetExtensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Contracts.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Debug.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.DiagnosticSource.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.FileVersionInfo.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Process.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.StackTrace.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TextWriterTraceListener.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tools.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.TraceSource.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Tracing.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Drawing.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Dynamic.Runtime.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Asn1.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Formats.Tar.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Calendars.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Globalization.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.Brotli.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.FileSystem.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Compression.ZipFile.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.DriveInfo.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.Watcher.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.IsolatedStorage.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.MemoryMappedFiles.dll /reference:/root/.nuget/packages/system.io.packaging/10.0.8/lib/net8.0/System.IO.Packaging.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.Pipes.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.UnmanagedMemoryStream.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Expressions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Parallel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.Queryable.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Memory.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Http.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.HttpListener.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Mail.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NameResolution.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.NetworkInformation.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Ping.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Quic.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Requests.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Security.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.ServicePoint.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.Sockets.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebClient.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebHeaderCollection.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebProxy.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.Client.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Net.WebSockets.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Numerics.Vectors.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ObjectModel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.DispatchProxy.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.ILGeneration.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Emit.Lightweight.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Metadata.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.TypeExtensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Reader.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.ResourceManager.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Resources.Writer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.Unsafe.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.CompilerServices.VisualC.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Handles.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.JavaScript.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.InteropServices.RuntimeInformation.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Intrinsics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Loader.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Numerics.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Formatters.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.Serialization.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.AccessControl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Claims.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Algorithms.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Cng.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Csp.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Encoding.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.OpenSsl.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.Primitives.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Cryptography.X509Certificates.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.Principal.Windows.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Security.SecureString.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceModel.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ServiceProcess.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.CodePages.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encoding.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Encodings.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.Json.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Text.RegularExpressions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Channels.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Overlapped.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Dataflow.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Extensions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Tasks.Parallel.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Thread.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.ThreadPool.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Threading.Timer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Transactions.Local.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ValueTuple.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Web.HttpUtility.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Windows.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Linq.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.ReaderWriter.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.Serialization.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XmlSerializer.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Xml.XPath.XDocument.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/WindowsBase.dll /debug+ /debug:portable /filealign:512 /optimize- /out:obj/Debug/net8.0/AccessVBAInspect.dll /refout:obj/Debug/net8.0/refint/AccessVBAInspect.dll /target:exe /warnaserror- /utf8output /deterministic+ /langversion:12.0 Program.cs

/usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /unsafe- /checked- /nowarn:1701,1702,1701,1702 /reference:System.Linq.dll /reference:OfficeIMO.dll /reference:OfficeIMO.Core.dll  /reference:OfficeIMO.Access.dll /reference:System.CommandLine.dll /reference:System.dll /reference:System.IO.FileSystem.dll /reference:System.Dynamic.Runtime.dll /reference:/usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/Microsoft.CSharp.dll Program.cs


```
> NOTE: In .NET 8.0, System.IO.FileInfo is defined in System.IO.FileSystem.dll (and type-forwarded/exposed through System.Runtime.dll
### See Also:
  * https://evotec.xyz/blog/officeimo-free-cross-platform-microsoft-word-net-library/
  * https://github.com/VerifyTests/Verify.OfficeIMO
  * [Microsoft Access Examples](https://github.com/Access-projects/Access-examples) - examples of VBA, queries, macros, forms, reports and ribbon XML in an Microsoft Access database file
  * former [VBA support on Microsoft Q&A](https://github.com/OfficeDev/VBA-content) (NOTE: Sorry, in the browser, github by defult truncates the `access/VBA/access-VBA/articles` [directory](https://github.com/OfficeDev/VBA-content/tree/master/VBA/Access-VBA/articles) listing to 1,000 files. 3,735 entries were omitted from the directory)
  * new [location](https://github.com/MicrosoftDocs/VBA-Docs)
----
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
