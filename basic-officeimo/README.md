### Info

demo of the scenario [Inspect application objects and VBA](https://github.com/EvotecIT/OfficeIMO/tree/master/OfficeIMO.Access#inspect-application-objects-and-vba)
and https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Core/Documents/Vba/OfficeVbaProject.cs
and https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Visio, https://github.com/EvotecIT/OfficeIMO/blob/master/OfficeIMO.Visio.Tests
backed by [EvitectIT/OfficeIMO](https://github.com/EvotecIT/OfficeIMO)

## Background information and choice of strategy

The proposed solution uses a limited number of OfficeIMO assemblies to extract structured content from Office documents for downstream RAG and grounding purposes.

OfficeIMO is an established, multifunctional open-source project covering Office document generation, manipulation, and extraction. Its capabilities include Excel workbooks (including legacy VBA-enabled documents), Access databases, and Visio diagrams, among other formats. In particular, its Visio functionality addresses document structures for which there may be no straightforward equivalent.

The required assemblies are publicly available and have also been identified in the enterprise Nexus repository. However, their presence in Nexus does not establish their provenance or constitute approval for their use in this particular application or data-processing workflow.

### Implementation approaches and runtime coverage

Several small supporting projects have been created to explore different integration and deployment scenarios:

- **Legacy .NET Framework 4.x:** command-line and Windows Forms applications, covering traditional Windows execution environments and compatibility with older enterprise tooling.
- **Wine / Windows environment:** exploration of running the legacy applications under Wine as well as in a full Windows virtual machine, including both genuine and simulated legacy deployment scenarios.
- **Modern .NET 8.0:** command-line implementation for standalone execution and ASP.NET implementation providing an RPC/HTTP web-facing interface.

These implementations help distinguish document-extraction functionality from its hosting and integration model. They also provide a basis for evaluating compatibility with existing Windows environments, containerized execution, and service-oriented integration.

### Reuse versus internal implementation

An alternative would be to fork the existing project or implement equivalent functionality internally. Both approaches are legitimate enterprise strategies. Banks routinely maintain internal forks of open-source technologies, including infrastructure automation platforms such as Puppet and Ansible, when independent control over security, compatibility, release management, or product behavior is required.

However, maintaining a fork introduces continuing responsibilities: security remediation, dependency management, regression testing, upstream change reconciliation, and compatibility maintenance. Reimplementing the functionality would additionally require reproducing accumulated document-format handling and compatibility work.

In the absence of a demonstrated requirement for independent control, consuming the upstream implementation is considered the more proportionate initial strategy. An internally maintained fork remains an option should subsequent architectural, security, or operational requirements justify it.

### Preliminary proof of concept

A collection of publicly available, relatively complex Office document samples has been assembled to evaluate the library beyond basic document-processing scenarios. The samples cover different Office formats and less conventional structures, including VBA-enabled Excel workbooks, Access databases, and Visio diagrams.

The objective is to establish technical feasibility and assess whether the extracted information is suitable for the intended downstream processing.

Successful processing of these samples provides preliminary evidence of technical applicability. It does not, by itself, establish that the samples are representative of enterprise-owned documents or guarantee compatibility with all enterprise-specific document structures. Validation against appropriately authorized enterprise samples remains a separate step.

### Approval boundaries

Three separate considerations must not be conflated:

1. **Technical feasibility:** whether the selected library can process the required document formats and structures.
2. **Technology approval:** whether the specific assemblies, transitive dependencies, licensing, security posture, and proposed usage are acceptable under enterprise standards.
3. **Data-use authorization:** whether enterprise-owned documents and extracted content may be processed for RAG and grounding, particularly when a third-party vendor service or project is involved.

Approval or availability of a software dependency does not automatically authorize the processing or transmission of enterprise information through a vendor-associated service.

Accordingly, no enterprise-owned documents should be submitted to the proposed external workflow until the applicable technology, information-security, and data-use approvals have been obtained.

### Implementation approaches and runtime coverage

Several supporting projects have been created and are maintained to explore different integration and deployment scenarios:

- **Legacy .NET Framework 4.x:** command-line and Windows Forms applications, covering traditional Windows execution environments and compatibility with older enterprise tooling.
- **Wine / Windows environment:** exploration of running the legacy applications under Wine as well as in a full Windows virtual machine, including genuine and simulated legacy deployment scenarios.
- **Modern .NET 8.0:** command-line implementation for standalone execution and ASP.NET implementation providing an RPC/HTTP web-facing interface.
- **Disposable Docker CLI:** a containerized, single-execution command-line deployment model, suitable for isolated extraction runs.

The Windows CLI, Windows Forms, and disposable Docker CLI implementations remain maintained. They have comparatively heavier environmental prerequisites, however, and are therefore complemented by the lightweight, continuously available development-cycle cluster and its ASP.NET service interface.

These implementations help distinguish document-extraction functionality from its hosting and integration model. They provide alternative execution paths for traditional Windows environments, isolated container execution, and service-oriented integration.

> The availability of a dependency in an enterprise repository should not be confused with authorization for its use in a particular application or data-processing workflow. Having a driver's license, finding a neighbor's car with its keys in the ignition, and intending to return it in good condition do not collectively constitute permission to drive away in that car.

#### Notebook

### Warning: Microsoft Office / Access availability

On a generic Windows laptop, Microsoft Office may appear to be installed and its applications may even be associated with `.mdb` / `.accdb` files. However, an attempt to open an Access database (intentional or accidental, for example through Windows file association) may trigger an Office License Agreement dialog.

The application may require explicit acceptance of the license agreement before interactive use can proceed.

![Capture License Agreement Accept or Close](screenshots/capture-license-agreement.png)

**Do not assume that the presence of Office binaries, registry entries, or file associations implies a fully provisioned and operational Microsoft Access installation.**

For automated extraction, prefer the programmatic Access/DAO or file-inspection path rather than relying on launching the Access desktop application.


```code

flowchart TB
Source@{shape: doc, label: "Source"}
Assemblies@{shape: docs, label: "Nuget<br/>Assemblies"}
Dockerfile1@{shape: doc, label: "Dockerfile"}
Dockerfile2@{shape: doc, label: "Multi-step<br/>Dockerfile"}

Application>"Windows<br/>Application"]
Container1@{ shape: cloud, label: "Container" }

Container2@{ shape: cloud, label: "Container" }
Wine(["🍷 Wine"])
VS_Classic2[["Visual Studio<br/>Classic"]]
VS_Classic1[["Visual Studio<br/>Classic"]]
VS_dotnet[["Visual Studio<br/>.Net"]]

subgraph SUBGRAPH1["🖥 Desktop"]
VS_Classic2 -- " Package "--> Application
end
subgraph TB SUBGRAPH2["☁ Cloud"]
Dockerfile1--> Container1
Dockerfile1 --- Wine

Dockerfile2 -- " build"--> Dockerfile2 --"publish"--> Container2
Dockerfile2 ---- VS_dotnet

end

Source --- VS_Classic1 -- Compile -->Assemblies
Application --> Dockerfile1
Assemblies --> Dockerfile2
Assemblies --> VS_Classic2
```

```mermaid


flowchart TB
Source@{shape: doc, label: "Source"}
Assemblies@{shape: docs, label: "Nuget<br/>Assemblies"}
Dockerfile1@{shape: doc, label: "Dockerfile"}
Dockerfile2@{shape: doc, label: "Multi-step<br/>Dockerfile"}

Application>"Windows<br/>Application"]
Container1@{ shape: cloud, label: "Container" }

Container2@{ shape: cloud, label: "Container" }
Wine(["🍷 Wine"])
VS_Classic2[["Visual Studio<br/>Classic"]]
VS_Classic1[["Visual Studio<br/>Classic"]]
VS_dotnet[["Visual Studio<br/>.Net"]]

subgraph SUBGRAPH1["🖥 Desktop"]
VS_Classic2 -- " Package "--> Application
end
subgraph TB SUBGRAPH2["☁ Cloud"]
Dockerfile1--> Container1
Dockerfile1 --- Wine

Dockerfile2 -- " build"--> Dockerfile2 --"publish"--> Container2
Dockerfile2 ---- VS_dotnet

end

Source --- VS_Classic1 -- Compile -->Assemblies
Application --> Dockerfile1
Assemblies --> Dockerfile2
Assemblies --> VS_Classic2
```

### Kindergarden Explanation

old-school Access/VBA application or a Visual Studio solution.

- There is a relatively identifiable collection of components.
- Each instrument (module, class, form, library) has its own function.
- You can listen to an instrument independently.
- You can replace one musician, remove an instrument, or rearrange the composition.
- The overall result may become better or worse, but the individual components remain conceptually identifiable.

A violin does not stop being a violin when removed from the orchestra. A singer can perform the melody alone. A guitarist can play the same composition without the other musicians

Vision is like Tokyo Subway.

Visiting one Tokyo Metro station, or riding one line, does not give adequate experience of the Tokyo Metro transportation system.
None of train station, ticker, elevator - individually, constitutes subway.

- A station is not particularly meaningful in isolation.
- Its value comes from its connections to other stations.
- Removing a station or connection can affect routes far beyond that location.
- Some components may be completely unfamiliar to an individual passenger, yet essential to the overall network.
- The network's value is emergent: it comes from connectivity rather than the intrinsic value of individual components.

dimension	Standalone application	Network-oriented platform
Primary building block	Module / class	Node / connection
Meaning	Often locally identifiable	Often relational
Modification	Replace or refactor a component	May affect distant components
Complexity	Composition	Connectivity
Failure impact	Often localized	Potentially systemic
Understanding	Inspect components	Understand the network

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
```
```cmd
AccessVBAInspect.exe
```
```text
Missing argument: extract
Usage: AccessVBAInspect -extract=[Modules] -inputfile=<filename>
```
```cmd
AccessVBAInspect.exe -inputfile=AccessVBAInspect.pdb -extract=Modules
```
```text
Source file AccessVBAInspect.pdb not access database
```
> NOTE: earlier versions:

```
Unhandled Exception: System.IO.InvalidDataException: Not a recognized Access database header.
```
```cmd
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

![capture access 2000 MDB Query designer](screenshots/capture-access-mdb-ide.png)

• Northwind Traders (Northwind.MDB). You can download the classic Microsoft Access 97/2000 .mdb version directly from the GitHub SQLProvider repository. It includes populated tables, relational queries, forms, reports, startup macros, and VBA code modules. NOTE: `Northwind.MDB`  is too big to store a local copy

• Microsoft Access Examples Repository. The Access-projects GitHub repository provides downloadable sample files specifically built to demonstrate VBA modules, DDL/select queries, AutoKeys macros, custom ribbons, and forms. NOTE:  the playground file `Access_Example_VBA.accdb`
is AccessDB, and also over 3 MB big - presumably contains a lot of data.



```cmd
.\AccessVBAInspect.exe -inputfile=sample2.mdb -extract=Modules,Tables,Queries
```
```text
Opened 1248 bytes: 25 streams
5 Modules:
Attribute VB_Name = "Northwind Help Function"
Option Compare Database
Option Explicit

Private Declare Function WinHelp Lib "user32.dll" Alias "WinHelpA" (ByVal hWnd As Long, ByVal _
lpHelpFile As String, ByVal wCommand As Long, ByVal dwData As Long) As Long
 Function ShowHelpAPI() As Boolean

    ' This procedure is used by the Show Me button on the NorthwindCustomMenuBar.
    ' It uses the WinHelp API function so that the Show Me Help button will provide
    ' help regardless of the current state of the object. Make sure that Nwind80.hlp
    ' is in the same directory as Northwind.mdb.

    Dim hWnd As Long, strHelpFile As String, lngContext As Long
    Dim lngRetVal As Long, obj As Object
...
Office: *\G{2DF8D04C-5BFA-101B-BDE5-00AA0044DE52}#2.0#0#C:\Program Files\Common Files\Microsoft Shared\OFFICE15\MSO.DLL#Microsoft Office 15.0 Object Library
DAO: *\G{00025E01-0000-0000-C000-000000000046}#5.0#0#C:\Program Files\Common Files\Microsoft Shared\DAO\dao360.dll#Microsoft DAO 3.5 Object Library
stdole: *\G{00020430-0000-0000-C000-000000000046}#2.0#0#C:\Windows\System32\stdole2.tlb#OLE Automation
VBIDE: *\G{0002E157-0000-0000-C000-000000000046}#5.3#0#C:\Program Files\Common Files\Microsoft Shared\VBA\VBA6\VBE6EXT.OLB#Microsoft Visual Basic for Applications Extensibility 5.3
no Tables
8 Queries:
Query: Alphabetical List of Products
SQL unavailable
Query: Catalog
SQL unavailable
Query: Customers and Suppliers by City
SELECT City, CompanyName, ContactName, "Customers" AS [Relationship]
FROM Customers
UNION
SELECT City, CompanyName, ContactName, "Suppliers"
FROM Suppliers
ORDER BY City, CompanyName;
Query: Orders Qry
SQL unavailable
Query: Products by Category
SQL unavailable
Query: Sales Totals by Amount
SQL unavailable
Query: Summary of Sales by Quarter
SQL unavailable
Query: Summary of Sales by Year
SQL unavailable
```

### Build Console Appication

```sh
curl -skLo ~/Downloads/OfficeIMO.Access.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Access.3.6.2.nupkg
curl -skLo ~/Downloads/OfficeIMO.Core.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Core.3.6.2.nupkg
curl -skLo ~/Downloads/system.commandline.2.0.0.nupkg https://globalcdn.nuget.org/packages/system.commandline.2.0.0.nupkg?packageVersion=2.0.0
curl -skLo ~/Downloads/system.io.packaging.10.0.8.nupkg https://globalcdn.nuget.org/packages/system.io.packaging.10.0.10.nupkg?packageVersion=10.0.10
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
unzip -u ~/Downloads/OfficeIMO.Core.3.6.2.nupkg lib/net472/OfficeIMO.Core.dll -d ../packages/OfficeIMO.Core.3.6.2
unzip -u ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg lib/net472/OfficeIMO.Excel.dll -d ../packages/OfficeIMO.Excel.3.6.2
find ../packages -type f
```
```
../packages/NUnit.2.6.4/lib/nunit.framework.dll
../packages/NUnit.2.6.4/lib/nunit.framework.xml
../packages/NUnit.2.6.4/license.txt
../packages/NUnit.2.6.4/NUnit.2.6.4.nupkg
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
```
in dotnet nuget cache folder `/root/.nuget/packages`, repeated for other *target platforms*: `net10.0`,  `net472`, `netstandard2.0`,  and locales,
total of 400/700 files - see `list1.txt`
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
in the `run` container the dotnet application and "vital" dependencies combined is *"only"* 210 files (see `list2.txt`)
likewise on `mcr.microsoft.com/dotnet/runtime:8.0`, see `list4.txt`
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
```
docker run --rm --name $IMAGE -it -w /data -v $(pwd):/data $IMAGE /app/ExcelVBAInspect macro-enabled_workbook1.xlsm --extract Modules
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
PATH=%PATH%;c:\Program Files\SharpDevelop\5.1\AddIns\Misc\PackageManagement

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
Installing 'System.Memory 4.6.3'.
Installing 'OfficeIMO.Excel 3.6.2'.
Installing 'System.Runtime.CompilerServices.Unsafe 6.1.0'.
Successfully installed 'System.Runtime.CompilerServices.Unsafe 6.1.0'.
Successfully installed 'System.Memory 4.6.3'.
Installing 'System.Threading.Tasks.Extensions 4.6.3'.
Successfully installed 'Microsoft.Bcl.AsyncInterfaces 10.0.9'.
Successfully installed 'System.Threading.Tasks.Extensions 4.6.3'.
Successfully installed 'DocumentFormat.OpenXml.Framework 3.5.1'.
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
  C:\Windows\Microsoft.NET\Framework\v4.0.30319\Csc.exe /noconfig /unsafe- /checked- /nowarn:1591,0169,0414,0168,1701,1702 /nostdlib+ /platform:x86 /errorreport:prompt /warn:4 /baseaddress:4194304 /define:DEBUG;TRACE /highentropyva+ /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\mscorlib.dll" /reference:c:\developer\sergueik\springboot_study\basic-officeimo\program\packages\OfficeIMO.Access.3.6.2\lib\net472\OfficeIMO.Access.dll /reference:c:\developer\sergueik\springboot_study\basic-officeimo\program\packages\OfficeIMO.Core.3.6.2\lib\net472\OfficeIMO.Core.dll /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Configuration.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Core.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.Data.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\System.dll" /reference:"C:\Program Files (x86)\Reference Assemblies\Microsoft\Framework\.NETFramework\v4.8\Facades\System.Linq.dll" /reference:c:\developer\sergueik\springboot_study\basic-officeimo\program\access\Utils\bin\Debug\Utils.dll /debug+ /debug:Full /filealign:512 /optimize- /out:obj\Debug\AccessVBAInspect.exe /subsystemversion:6.00 /target:exe /warnaserror- /utf8output Program.cs "C:\Users\kouzm\AppData\Local\Temp\.NETFramework,Version=v4.8.AssemblyAttributes.cs"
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

Constructing a narrowly scoped application from empirically established runtime requirements, rather than accepting the vendor's entire package dependency graph as the application's runtime specification

### Narrowly Scoped Application Construction and Runtime Dependency Control

The project constructs a narrowly scoped application and deploys it using a custom, multi-stage Docker build.

Rather than relying exclusively on vendor NuGet package metadata and its transitive dependency graph to determine the final runtime footprint, the build process examines the compiler's stock `csc` invocation and its `/reference:` set, then independently establishes the minimum set of assemblies required by the application's actual functionality.

This includes removing unrelated assemblies (such as `OfficeIMO.EPUB.Markdown.dll` and similar modules), eliminating unnecessary framework references (such as `Windows.Registry.dll`), and validating the resulting assembly set through empirical build and runtime testing.

The resulting deployment reduces compiler references from more than 256 to just 16, with further reduction potentially possible.

The custom runtime image is reduced from approximately 250 MB to less than 90 MB, compared with multi-gigabyte general-purpose Docker Wine/Alpine or Debian-based environments.

The outcome is a deliberately constrained application runtime, with dependencies selected on demonstrated necessity rather than inherited package metadata alone.


### Build Container

```sh
docker pull mcr.microsoft.com/dotnet/sdk:8.0-alpine
docker pull mcr.microsoft.com/dotnet/runtime:8.0-alpine
```
```sh
export IMAGE=build-access
docker build --build-arg APP=AccessVBAInspect -f Dockerfile.build -t $IMAGE .
```
```sh
export IMAGE=build-access
export WORKDIR=$(pwd)
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE sh
```

in the container experiment construct a command to build `AccessVB` with resonably small number of dependencies
by copying the relevant ones locally (to be able to kepe the commanline short)
```sh
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/mscorlib.dll  .
 cp /root/.nuget/packages/officeimo.access/3.6.2/lib/net8.0/OfficeIMO.Access.dll  .
 cp /root/.nuget/packages/officeimo.core/3.6.2/lib/net8.0/OfficeIMO.Core.dll  .
 cp /root/.nuget/packages/officeimo/3.6.2/lib/net8.0/OfficeIMO.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.dll  .
 cp /root/.nuget/packages/system.commandline/2.0.0/lib/net8.0/System.CommandLine.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Configuration.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Console.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Debug.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.dll  .
 cp /root/.nuget/packages/system.io.packaging/10.0.8/lib/net8.0/System.IO.Packaging.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.dll  .
 cp /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.dll  .
```
```sh
/usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /nowarn:1701,1702,1701,1702 /nostdlib+ /errorreport:prompt /warn:8 /reference:OfficeIMO.Access.dll /reference:OfficeIMO.Core.dll /reference:OfficeIMO.dll /reference:System.Collections.dll /reference:System.CommandLine.dll /reference:System.Configuration.dll /reference:System.Console.dll /reference:System.Data.dll /reference:System.Diagnostics.Debug.dll /reference:System.dll /reference:System.IO.dll /reference:System.IO.FileSystem.dll /reference:System.Linq.dll /reference:System.Reflection.dll /reference:System.Runtime.dll /debug+ /debug:portable /filealign:512 /optimize- /out:AccessVBAInspect.dll /target:exe /warnaserror- /utf8output /langversion:12.0 Program.cs
```
> NOTE: In __.Net__ __8.0__, `System.IO.FileInfo` is defined in `System.IO.FileSystem.dll` and type-forwarded/exposed through `System.Runtime.dll`
```sh
curl -skLo ~/Downloads/OfficeIMO.Access.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Access.3.6.2.nupkg
curl -skLo ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Excel.3.6.2.nupkg
curl -skLo ~/Downloads/OfficeIMO.Visio.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Visio.3.6.2.nupkg
curl -skLo ~/Downloads/OfficeIMO.Core.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Core.3.6.2.nupkg
curl -skLo ~/Downloads/system.commandline.2.0.0.nupkg https://globalcdn.nuget.org/packages/system.commandline.2.0.0.nupkg?packageVersion=2.0.0
curl -skLo ~/Downloads/system.io.packaging.10.0.8.nupkg https://globalcdn.nuget.org/packages/system.io.packaging.10.0.10.nupkg?packageVersion=10.0.10
```
```sh
unzip -jq ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg lib/net8.0/OfficeIMO.Excel.dll
unzip -jq ~/Downloads/OfficeIMO.Access.3.6.2.nupkg lib/net8.0/OfficeIMO.Access.dll
unzip -jq ~/Downloads/OfficeIMO.Visio.3.6.2.nupkg lib/net8.0/OfficeIMO.Visio.dll
unzip -jq ~/Downloads/OfficeIMO.Core.3.6.2.nupkg lib/net8.0/OfficeIMO.Core.dll
unzip -jq ~/Downloads/system.commandline.2.0.0.nupkg lib/net8.0/System.CommandLine.dll
unzip -jq ~/Downloads/system.io.packaging.10.0.8.nupkg lib/net8.0/System.IO.Packaging.dll
```
```sh
export IMAGE=build-access
docker build --build-arg APP=AccessVBAInspect -f Dockerfile.build -t $IMAGE .
```

```sh
export IMAGE=build-access
export WORKDIR=$(pwd)
docker build --build-arg APP=AccessVBAInspect -f Dockerfile.build-access -t $IMAGE .
```
```text
Step 1/10 : FROM mcr.microsoft.com/dotnet/sdk:8.0-alpine AS build
 ---> 5e56dd94b4c2
Step 2/10 : WORKDIR /source
 ---> Using cache
 ---> 030120880d27
Step 3/10 : ARG APP=AccessVBAInspect
 ---> Using cache
 ---> d511d0b5820f
Step 4/10 : COPY example/${APP}/${APP}.csproj ./${APP}/${APP}.csproj
 ---> Using cache
 ---> 1394fb885cee
Step 5/10 : COPY example/${APP}/Program.cs ./
 ---> Using cache
 ---> c314f271a705
Step 6/10 : RUN cd /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0 && cp mscorlib.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Collections.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.ComponentModel.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Configuration.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Console.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Data.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Diagnostics.Debug.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.IO.FileSystem.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Linq.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Reflection.dll   /usr/share/dotnet/packs/Microsoft.NETCore.App.Ref/8.0.34/ref/net8.0/System.Runtime.dll /source
 ---> Running in 605cac4b88c2
Removing intermediate container 605cac4b88c2
 ---> f93ebb44bd6f
Step 7/10 : ADD OfficeIMO.Access.dll OfficeIMO.Core.dll OfficeIMO.dll System.CommandLine.dll System.IO.Packaging.dll ./
 ---> ebb1f0ec6ff8
Step 8/10 : RUN /usr/share/dotnet/dotnet exec "/usr/share/dotnet/sdk/8.0.428/Roslyn/bincore/csc.dll" /noconfig /nowarn:1701,1702,1701,1702 /nostdlib+ /errorreport:prompt /warn:8 /reference:OfficeIMO.Access.dll /reference:OfficeIMO.Core.dll /reference:OfficeIMO.dll /reference:System.Collections.dll /reference:System.CommandLine.dll /reference:System.Configuration.dll /reference:System.Console.dll /reference:System.Data.dll /reference:System.Diagnostics.Debug.dll /reference:System.dll /reference:System.IO.dll /reference:System.IO.FileSystem.dll /reference:System.Linq.dll /reference:System.IO.Packaging.dll /reference:System.Reflection.dll /reference:System.Runtime.dll /debug+ /debug:portable /filealign:512 /optimize- /out:AccessVBAInspect.dll /target:exe /warnaserror- /utf8output /langversion:12.0 Program.cs
 ---> Running in 4fff2ee82b83
Microsoft (R) Visual C# Compiler version 4.11.0-3.25569.22 (3fb752d4)
Copyright (C) Microsoft Corporation. All rights reserved.

Removing intermediate container 4fff2ee82b83
 ---> a3cfb8bd37f0
Step 9/10 : RUN echo '{ "runtimeOptions": { "tfm": "net8.0", "framework": { "name": "Microsoft.NETCore.App", "version": "8.0.0" } } }' > AccessVBAInspect.runtimeconfig.json
 ---> Running in 0a197a2d3582
Removing intermediate container 0a197a2d3582
 ---> 80a9ae9b934e
Step 10/10 : ENTRYPOINT ["dotnet", "/source/AccessVBAInspect.dll"]
 ---> Running in a3c32fbfd4e8
Removing intermediate container a3c32fbfd4e8
 ---> 1bdbeaf21611
Successfully built 1bdbeaf21611
Successfully tagged build-access:latest

```

```sh
docker images $IMAGE
```
```text

REPOSITORY     TAG       IMAGE ID       CREATED              SIZE
build-access   latest    370a0c17de3b   About a minute ago   95.2MB
```
```sh
export IMAGE=build-access
export WORKDIR=$(pwd)
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE -help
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

Status: Success

```
```sh
docker run --rm --name $IMAGE -it -w /data -v ${WORKDIR}:/data $IMAGE --extract Queries --extract Modules basic.accdb
```
```text
AccessVBAInspect Exctacting: Queries,Modules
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

Queries:
Query: qdfNew
SELECT Id, FixtureName, FixtureValue
FROM [FixtureTable];
Query: ~sq_fForm1
SQL unavailable
Status: Success

```

```sh
curl -skLo ~/Downloads/OfficeIMO.Core.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Core.3.6.2.nupkg
curl -skLo ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg https://github.com/EvotecIT/OfficeIMO/releases/download/OfficeIMO-v3.6.2/OfficeIMO.Excel.3.6.2.nupkg
curl -skLo ~/Downloads/system.commandline.2.0.0.nupkg https://globalcdn.nuget.org/packages/system.commandline.2.0.0.nupkg?packageVersion=2.0.0
curl -skLo ~/Downloads/system.io.packaging.10.0.8.nupkg https://globalcdn.nuget.org/packages/system.io.packaging.10.0.10.nupkg?packageVersion=10.0.10
curl -skLo ~/Downloads/documentformat.openxml.framework.3.5.1.nupkg https://globalcdn.nuget.org/packages/documentformat.openxml.framework.3.5.1.nupkg?packageVersion=3.5.1
curl -skLo ~/Downloads/documentformat.openxml.3.5.1.nupkg https://globalcdn.nuget.org/packages/documentformat.openxml.3.5.1.nupkg?packageVersion=3.5.1
```

```sh
unzip -jq ~/Downloads/OfficeIMO.Core.3.6.2.nupkg lib/net8.0/OfficeIMO.Core.dll
unzip -jq ~/Downloads/OfficeIMO.Excel.3.6.2.nupkg lib/net8.0/OfficeIMO.Excel.dll
unzip -jq ~/Downloads/system.commandline.2.0.0.nupkg lib/net8.0/System.CommandLine.dll
unzip -jq ~/Downloads/system.io.packaging.10.0.8.nupkg lib/net8.0/System.IO.Packaging.dll
unzip -jq ~/Downloads/documentformat.openxml.3.5.1.nupkg lib/net8.0/DocumentFormat.OpenXml.dll
unzip -jq ~/Downloads/documentformat.openxml.framework.3.5.1.nupkg lib/net8.0/DocumentFormat.OpenXml.Framework.dll
```

```sh
export IMAGE=build-excel
export WORKDIR=$(pwd)
docker build --build-arg APP=ExcelVBAInspect -f Dockerfile.build-excel -t $IMAGE .
```


> TODO: examine versions of `System.IO.Packaging.dll`

### Visio Processing

There is a big number of deep examination [tests](https://github.com/EvotecIT/OfficeIMO/tree/master/Sources/OfficeIMO.Visio.Tests) for `OfficeIMO.Visio`:


```text
Visio.ArcGeometryContracts.cs
Visio.ArcMasterScaling.cs
Visio.ArchitectureDiagramBuilder.cs
Visio.AssetPagesOnly.cs
Visio.AssetSamples.cs
Visio.BackgroundPages.cs
Visio.BacklogP1.cs
Visio.BasicDocument.cs
Visio.BlockDiagramBuilder.cs
Visio.BuiltinMasterAliases.cs
Visio.Callouts.cs
Visio.Cancellation.cs
Visio.CircleAndTriangleGeometry.cs
Visio.Comments.cs
Visio.ConnectionPoints.cs
Visio.ConnectorArrows.cs
Visio.ConnectorDynamicMaster.cs
Visio.ConnectorLabels.Rendering.cs
Visio.ConnectorTextFrames.cs
Visio.Connectors.cs
Visio.Containers.cs
Visio.DependencyDiagramBuilder.cs
Visio.DesktopValidation.cs
Visio.DiagramPageBackground.cs
Visio.DocumentSettings.cs
Visio.DocumentStructure.cs
Visio.DocumentValidation.cs
Visio.Drawing.Backgrounds.cs
Visio.Drawing.Geometry.cs
Visio.Drawing.OptionsSnapshot.cs
Visio.Drawing.PdfFailureEvidence.cs
Visio.Drawing.PdfFidelity.cs
Visio.Drawing.Projection.cs
Visio.Drawing.ReviewRegressions.cs
Visio.DrawingScale.Rendering.cs
Visio.Duplication.Formulas.cs
Visio.Duplication.cs
Visio.EllipseAndDiamondGeometry.cs
Visio.FlowchartBuilder.cs
Visio.Fluent.cs
Visio.ForeignImage.Backgrounds.cs
Visio.ForeignImage.Codecs.cs
Visio.ForeignImage.DrawingScale.cs
Visio.ForeignImage.Pdf.cs
Visio.ForeignImage.Rendering.cs
Visio.FreeConnectors.cs
Visio.GeneratedChildPrimitives.cs
Visio.GeometricMasterCatalog.cs
Visio.GeometryResizeValidation.cs
Visio.GeometrySectionContracts.cs
Visio.GraphDiagramBuilder.cs
Visio.GraphDiagramDensity.cs
Visio.GraphDiagramTitleLayout.cs
Visio.GroupShapes.cs
Visio.HiddenData.cs
Visio.Hyperlinks.EffectiveMasters.cs
Visio.Hyperlinks.RowNames.cs
Visio.Hyperlinks.cs
Visio.ImageExport.Clipping.cs
Visio.ImageExport.TextShaping.cs
Visio.ImageExport.cs
Visio.InspectionSnapshot.cs
Visio.Justify.Rendering.cs
Visio.Layers.Rendering.cs
Visio.Layers.cs
Visio.Layout.cs
Visio.LegacyBinary.Bounds.cs
Visio.LegacyBinary.cs
Visio.LegacyXml.CellMetadata.cs
Visio.LegacyXml.ForeignData.cs
Visio.LegacyXml.HyperlinkProducers.cs
Visio.LegacyXml.Hyperlinks.cs
Visio.LegacyXml.Layers.cs
Visio.LegacyXml.Producers.cs
Visio.LegacyXml.cs
Visio.LineWeight.cs
Visio.Load.cs
Visio.LoadFidelity.cs
Visio.LoadRelId.cs
Visio.LoadSecurity.cs
Visio.MalformedPackages.cs
Visio.MasterEditing.cs
Visio.MasterEdits.cs
Visio.MasterFontOwnership.cs
Visio.MasterGeometry.cs
Visio.MasterInstances.cs
Visio.MasterRegistry.cs
Visio.MasterReplacement.Preservation.cs
Visio.MasterReplacement.cs
Visio.MasterShapeSize.cs
Visio.MasterTextResources.cs
Visio.MasterTextStyle.Serialization.cs
Visio.Masters.cs
Visio.MastersParity.cs
Visio.Metadata.cs
Visio.MultiPage.cs
Visio.NativeCellMetadata.Assignments.cs
Visio.NativeCellMetadata.Cloning.cs
Visio.NativeCellMetadata.ImportMerging.cs
Visio.NativeCellMetadata.StyleIdentities.cs
Visio.NativeFontWire.cs
Visio.NativeMasterFallback.cs
Visio.NativeReflection.Rendering.cs
Visio.NativeStyleReferencePreservation.cs
Visio.NetworkDiagramBuilder.cs
Visio.NetworkTopologyDiagramBuilder.cs
Visio.OpenPathFill.cs
Visio.OrgChartDiagramBuilder.cs
Visio.PackageCreation.cs
Visio.PackageMetadataContracts.cs
Visio.PageHelpers.cs
Visio.PageInstances.cs
Visio.PageScale.cs
Visio.PageSettings.cs
Visio.PageSheet.NativeUnits.cs
Visio.Pdf.ApiConsistency.cs
Visio.PhysicalLengths.cs
Visio.PngExport.cs
Visio.PowerPointVisioRoadmap.cs
Visio.PremiumVisualBaseline.cs
Visio.Protection.cs
Visio.Quality.cs
Visio.Queries.cs
Visio.RasterRotation.cs
Visio.RectangleGeometry.cs
Visio.ReflectedDiagramCoordinates.cs
Visio.Regression.cs
Visio.RichText.Bullets.Producer.cs
Visio.RichText.Bullets.cs
Visio.RichText.InheritanceBoundaries.cs
Visio.RichText.ParagraphFallbacks.cs
Visio.RichText.Paragraphs.cs
Visio.RichText.Rendering.cs
Visio.RichText.StyleInheritance.cs
Visio.Routing.cs
Visio.RoutingAtomicity.cs
Visio.SaveApi.cs
Visio.Security.AllSeverityBatch12.cs
Visio.Security.AllSeverityBatch13.cs
Visio.Security.AllSeverityBatch14.cs
Visio.Security.AllSeverityBatch15.cs
Visio.Security.AllSeverityBatch17.cs
Visio.Security.AllSeverityBatch20.cs
Visio.Security.AllSeverityBatch21.cs
Visio.SequenceDiagramBuilder.cs
Visio.ShapeAndConnectorStyles.cs
Visio.ShapeBounds.cs
Visio.ShapeData.ErrorPreservation.cs
Visio.ShapeData.cs
Visio.ShapeDataAndText.cs
Visio.ShapeDataSchema.Preservation.cs
Visio.ShapeLayout.cs
Visio.ShapeProperties.cs
Visio.ShapeResize.cs
Visio.ShapeSheetSections.Preservation.cs
Visio.ShowcaseSummary.cs
Visio.Signatures.cs
Visio.SourceProducerCorpus.cs
Visio.StencilMigration.Artifacts.cs
Visio.StencilMigration.DomainPresets.cs
Visio.StencilMigration.cs
Visio.StencilProfile.cs
Visio.Stencils.cs
Visio.StreamLoadCopies.cs
Visio.Streams.cs
Visio.StyleSheets.cs
Visio.Styles.cs
Visio.Svg.ImageTransforms.cs
Visio.Svg.NonPaintingDefinitions.cs
Visio.SvgExport.cs
Visio.SvgPreviewGraphicsQuality.cs
Visio.SwimlaneDiagramBuilder.cs
Visio.TextBackground.cs
Visio.TextFrame.Placement.cs
Visio.TextSectionOwnership.cs
Visio.TextSize.cs
Visio.TextStylePreservation.cs
Visio.TextStyles.cs
Visio.Theme.cs
Visio.TimelineDiagramBuilder.cs
Visio.Validation.cs
Visio.VsdxPackageValidatorTests.cs
VisioDesktopBaselineValidator.cs
VisioGeometryTests.cs

```

and fixtures
```text
angularjs-concepts.vdx
angularjs-simple-scope.vdx
clickhouse-distributed-insert.vdx
clickhouse-replication.vdx
nxbre-chocolatebox.vdx
nxbre-ie3.vsx
pronom-visio2002.vsx
pronom-visio2002.vtx
shorewall-netfilter.vdx
vdxtosvg-basicshapes.vdx
```

#### Mermaid Shapes

The official reference is [Mermaid Flowchart Syntax](https://mermaid.js.org/syntax/flowchart.html)


##### Classic syntax: complete shape catalog


Traditional notation, including the less frequently used variants:

|Shape|Expression|Meaning|
|-----|----------|-------|
|Rectangle|`Shape["Text"]`|Process|
|Rounded rectangle|`Shape("Text")`|Rounded process|
|Stadium|`Shape(["Text"])`|Terminal|
|Circle|`Shape(("Text"))`|Circle|
|Double circle|`Shape((("Text")))`|Double circle|
|Subroutine|`Shape[["Text"]]`|Predefined process|
|Cylinder|`Shape[("Text")]`|Database|
|Diamond|`Shape{"Text"}`|Decision|
|Hexagon|`Shape{{"Text"}}`|Preparation|
|Parallelogram|`Shape[/"Text"/]`|Input/output|
|Parallelogram (alternate)|`Shape[\"Text"\]`|Alternate input/output|
|Trapezoid|`Shape[/"Text"\]`|Trapezoid|
|Trapezoid (alternate)|`Shape[\"Text"/]`|Inverted trapezoid|
|Asymmetric|`Shape>"Text"]`|Asymmetric node|

Notice that some popular shapes e.g. `A{[Text]}` is not a valid substitute for the ordinary rectangle or diamond notation.



##### Expanded syntax: Mermaid 11.3+

This is where things get much more interesting for Visio conversion.

Instead of encoding geometry in punctuation, Mermaid assigns a named shape:

```code
flowchart TB
    A@{ shape: rect, label: "Process" }
    B@{ shape: diam, label: "Decision" }
    C@{ shape: cyl, label: "Database" }
    D@{ shape: doc, label: "Document" }
    E@{ shape: cloud, label: "Cloud" }
```
```mermaid
flowchart TB
    A@{ shape: rect, label: "Process" }
    B@{ shape: diam, label: "Decision" }
    C@{ shape: cyl, label: "Database" }
    D@{ shape: doc, label: "Document" }
    E@{ shape: cloud, label: "Cloud" }
```


The current official documentation lists the following shapes and aliases.
This is a much better catalog for a general-purpose converter.



|Mermaid Shape|Canonical name|Common aliases|
|-------------|--------------|--------------|
|Bang|bang|—|
|Browser|browser|—|
|Bucket|bucket|—|
|Card|notch-rect|card, notched-rectangle|
|Cloud|cloud|—|
|Collate / hourglass|hourglass|collate|
|Communication link|bolt|com-link, lightning-bolt|
|Comment|brace|brace-l, comment|
|Comment right|brace-r|—|
|Comment both sides|braces|—|
|Console|console|—|
|Parallelogram right|lean-r|in-out, lean-right|
|Parallelogram left|lean-l|out-in, lean-left|
|Data store|datastore|data-store|
|Database|cyl|cylinder, database, db|
|Decision|diam|decision, diamond, question|
|Delay|delay|half-rounded-rectangle|
|Horizontal cylinder|h-cyl|das, horizontal-cylinder|
|Disk storage|lin-cyl|disk, lined-cylinder|
|Display|curv-trap|curved-trapezoid, display|
|Divided process|div-rect|div-proc, divided-process, divided-rectangle|
|Document|doc|document|
|Event|rounded|event|
|Extract|tri|extract, triangle|
|Folder|folder|directory|
|Fork / join|fork|join|
|Internal storage|win-pane|internal-storage, window-pane|
|Junction|f-circ|filled-circle, junction|
|Lined document|lin-doc|lined-document|
|Lined process|lin-rect|lin-proc, lined-process, shaded-process|
|Loop limit|notch-pent|loop-limit, notched-pentagon|
|Manual file|flip-tri|flipped-triangle, manual-file|
|Manual input|sl-rect|manual-input, sloped-rectangle|
|Manual operation|trap-t|manual, inv-trapezoid, trapezoid-top|
|Multiple documents|docs|documents, st-doc, stacked-document|
|Multiple processes|st-rect|processes, procs, stacked-rectangle|
|Odd|odd|—|
|Paper tape|flag|paper-tape|
|Person|person|—|
|Preparation|hex|hexagon, prepare|
|Priority action|trap-b|priority, trapezoid, trapezoid-bottom|
|Process|rect|proc, process, rectangle|
|Start|circle|circ|
|Small start|sm-circ|small-circle, start|
|Stop|dbl-circ|double-circle|
|Stop (framed circle)|fr-circ|framed-circle, stop|
|Stored data|bow-rect|bow-tie-rectangle, stored-data|
|Subprocess|fr-rect|subproc, subprocess, subroutine|
|Summary|cross-circ|crossed-circle, summary|
|Tagged document|tag-doc|tagged-document|
|Tagged process|tag-rect|tag-proc, tagged-process, tagged-rectangle|
|Terminal|stadium|pill, terminal|
|Text block|text|—|


Notice that this catalog is no longer limited to the familiar flowchart symbols. It includes data-storage, document, manual-operation, and annotation shapes.

* An audiophile might admire a vintage Dual or Thorens turntable, but would hardly consider a 3D-printed replica an equivalent. It might reproduce the look, but not the feel.

* There is a more telling historical example: Microsoft Excel deliberately preserved Lotus 1-2-3 compatibility quirks, including the fictitious February 29, 1900 and the `/` command key. These were not elegant business requirements; they were behavioral details discovered by studying the predecessor.

**The lesson:** Reverse-engineering preserves knowledge that nobody thought to document as a business requirement. Replacing an original implementation with an AI-generated interpretation of a supposedly clear functional description risks reproducing the intended appearance while losing the actual behavior.

Also
Excel did not win simply by offering a better spreadsheet. It lowered the cost of switching by preserving the user's accumulated habits.

There is an important distinction:
- Lotus 1-2-3 users had learned a particular interaction model, including keyboard commands and conventions.
- Excel introduced a different interface and capabilities, but retained selected familiar behaviors.
- Even the infamous 1900 leap-year bug became part of compatibility rather than something Microsoft could simply correct without consequences.
The strategic argument is that zero retraining was worth preserving even historically incorrect behavior.

A functional specification describes what a system should do. Its accumulated behavior reveals what the business cannot afford to lose.

Microsoft's own Microsoft early spreadsheet predecessor, Multiplan, used R1C1 addressing rather than the A1 convention which was familiar to VisiCalc and Lotus users. Microsoft chose compatibility with Lotus's established conventions where it mattered commercially

### Visio structural extraction proof of concept

Demonstrates OfficeIMO.Visio reading a VSDX document and exposing its page, shape, master and connector information through C#.

The extracted structural information is sufficient to reconstruct the original process topology as Mermaid, without relying on image recognition or visual diagram conversion.

**Source Visio → C# structural extraction → Mermaid reconstruction.**

![capture visio diagram](screenshots/capture-visio-diagram.png)

```text
Page: "VBackground-1"
Shapes: 1
Connectors: 0
Shapes:
Id: 2: Name: "Center Gradient" Master Name: "Center Gradient" Text: ""
Page: "Page-1"
Shapes: 7
Connectors: 7
Shapes:
Id: 4: Name: "Start/End" Master Name: "Start/End" Text: "Start"
Id: 5: Name: "Data" Master Name: "Data" Text: "Data"
Id: 6: Name: "Decision" Master Name: "Decision" Text: "Decision"
Id: 7: Name: "Process" Master Name: "Process" Text: "Process"
Id: 8: Name: "Process.5" Master Name: "Process" Text: "Process"
Id: 9: Name: "Process.7" Master Name: "Process" Text: "Process"
Id: 10: Name: "Start/End.8" Master Name: "Start/End" Text: "Stop"
Connectors:
Id: 2 From: "Start/End" To: "Data"   EndArrow: 4
Id: 3 From: "Data" To: "Decision" Label: "Evaluate"  EndArrow: 4
Id: 11 From: "Decision" To: "Process.5" Label: "No"  EndArrow: 4
Id: 12 From: "Process.5" To: "Process.7"   EndArrow: 4
Id: 13 From: "Process.7" To: "Start/End.8"   EndArrow: 4
Id: 14 From: "Process" To: "Start/End.8"   EndArrow: 4
Id: 15 From: "Decision" To: "Process" Label: "Yes"  EndArrow: 4
```
the following Mermaid is not manually transcribed from the Visio screenshot.
It is a graph representation reconstructed from the structural information exposed by OfficeIMO.Visio.

```code

flowchart TB

Start((("Start/End")))
End(("Start/End.8"))
Decision{Decision}
Data[/Data/]
P5["Process 5"]
P6[Process]
P7["Process 7"]

Start-->Data--> Decision
Decision -->P5
Decision -->P6

P5-->P7
P7-->End
P6-->End
```
```mermaid

flowchart TB

Start((("Start/End")))
End(("Start/End.8"))
Decision{Decision}
Data[/Data/]
P5["Process 5"]
P6[Process]
P7["Process 7"]

Start--> Data -- Evaluate --> Decision
Decision -- No -->P5
Decision -- Yes -->P6

P5-->P7
P7-->End
P6-->End
```
![capture visio mermaid](screenshots/capture-visio-mermaid.png)

```sh
export IMAGE=test-visio
docker run --rm --name $IMAGE -it -w /data -v $(pwd):/data $IMAGE
```

```text
Description:
  Examine Visio file. Extract Shapes and Connectors

Usage:
  VisioMermaidGen <files>... [options]

Arguments:
  <files>  files to examine

Options:
  --shape <shape>  Shape to convert. A fragment of name is sufficient
  --page <page>    Page to convert. A fragment of name is sufficient
  -d, --dump       Dump the XML of the selected page of the first file in the
                   file list. Needs page name option
  --deep           Print additional debugging information about the shapes on
                   the page to help construct connectors when none explicitly
                   discovered
  -?, -h, --help   Show help and usage information
  --version        Show version information

Status: Success
```
```sh
export IMAGE=test-visio
docker build --build-arg APP=VisioMermaidGen -f Dockerfile.build-visio -t $IMAGE .
```
```sh
cp ../fixtures/sample.vsdx  ~/Data/
pushd  ~/Data/
export IMAGE=test-visio
docker run --rm --name $IMAGE -it -w /data -v $(pwd):/data $IMAGE sample.vsdx
```
```text
Pages: "VBackground-1","Page-1" (2 pages)
Status: Success
```
```sh
docker run --rm --name $IMAGE -it -w /data -v $(pwd):/data $IMAGE sample.vsdx  --page Page-1
```
```text
Pages: 1
Page: "Page-1"
Shapes: 7
Connectors: 7
Shapes:
Id: 4: Name: "Start/End" Master Name: "Start/End" Text: "Start"
Id: 5: Name: "Data" Master Name: "Data" Text: "Data"
Id: 6: Name: "Decision" Master Name: "Decision" Text: "Decision"
Id: 7: Name: "Process" Master Name: "Process" Text: "Process"
Id: 8: Name: "Process.5" Master Name: "Process" Text: "Process"
Id: 9: Name: "Process.7" Master Name: "Process" Text: "Process"
Id: 10: Name: "Start/End.8" Master Name: "Start/End" Text: "Stop"
Connectors:
Id: 2 From: "Start/End" To: "Data"  BeginArrow:  EndArrow: 4
Id: 3 From: "Data" To: "Decision" Label: "Evaluate" BeginArrow:  EndArrow: 4
Id: 11 From: "Decision" To: "Process.5" Label: "No" BeginArrow:  EndArrow: 4
Id: 12 From: "Process.5" To: "Process.7"  BeginArrow:  EndArrow: 4
Id: 13 From: "Process.7" To: "Start/End.8"  BeginArrow:  EndArrow: 4
Id: 14 From: "Process" To: "Start/End.8"  BeginArrow:  EndArrow: 4
Id: 15 From: "Decision" To: "Process" Label: "Yes" BeginArrow:  EndArrow: 4
flowchart TB
S4(("Start"))
S5[/"Data"/]
S6{"Decision"}
S7[["Process"]]
S8[["Process"]]
S9[["Process"]]
S10(("Stop"))

S4 --> S5
S5 -- "Evaluate" --> S6
S6 -- "No" --> S8
S8 --> S9
S9 --> S10
S7 --> S10
S6 -- "Yes" --> S7

Status: Success
```

`OfficeIMO.Visio` class exposes an fluent, strongly typed object model layered over Visio's underlying document model.


|Term|Describes|
|----|---------|
|Object model|Hierarchy of __pages__, __shapes__, __connectors__, __cells__, etc.|
|Fluent API|Chained method/property calls used to navigate or configure objects|
|Domain-specific language (DSL)|A higher-level vocabulary for expressing operations|
|Object graph traversal|Following relationships between custom objects|
|Builder pattern|Constructing objects through chained configuration calls|
|Adapter/facade|Hiding the underlying complexity behind a simpler interface|

The options are: progressive, interactive object-graph exploration style:

```text
VisioInspect.exe diagram.vsdx --page:2 --shape:8
```

to select which shape on which page to show and list the available pages when no arguments are supplied.

```cmd
VisioMermaidGen.exe -help
```
```text
Usage: VisioMermaidGen [-page=<page>] [-shape=<shape>] -inputfile=<filename>
```
```cmd
VisioMermaidGen.exe -inputfile=sample.vsdx
```
```text
Pages: "VBackground-1","Page-1" (2 pages)
```
```cmd

VisioMermaidGen.exe -inputfile=sample.vsdx -page=Page1
```
```text
No page: "Page1"
```
```cmd

VisioMermaidGen.exe -inputfile=sample.vsdx -page=Page-1
```
```text
Page: "Page-1"
Shapes: 7
Connectors: 7
Shapes:
Id: 4: Name: "Start/End" Master Name: "Start/End" Text: "Start"
Id: 5: Name: "Data" Master Name: "Data" Text: "Data"
Id: 6: Name: "Decision" Master Name: "Decision" Text: "Decision"
Id: 7: Name: "Process" Master Name: "Process" Text: "Process"
Id: 8: Name: "Process.5" Master Name: "Process" Text: "Process"
Id: 9: Name: "Process.7" Master Name: "Process" Text: "Process"
Id: 10: Name: "Start/End.8" Master Name: "Start/End" Text: "Stop"
Connectors:
Id: 2 From: "Start/End" To: "Data"   EndArrow: 4
Id: 3 From: "Data" To: "Decision" Label: "Evaluate"  EndArrow: 4
Id: 11 From: "Decision" To: "Process.5" Label: "No"  EndArrow: 4
Id: 12 From: "Process.5" To: "Process.7"   EndArrow: 4
Id: 13 From: "Process.7" To: "Start/End.8"   EndArrow: 4
Id: 14 From: "Process" To: "Start/End.8"   EndArrow: 4
Id: 15 From: "Decision" To: "Process" Label: "Yes"  EndArrow: 4

```
```cmd
VisioMermaidGen.exe -inputfile=sample.vsdx -page=Page-1 -shape=Decision
```
```text
Shapes:
Id: 6: Name: "Decision" Master Name: "Decision" Text: "Decision"
```
The future option not impemented yet: `--dump`.


that is already demonstrated


> NOTE: some Visio diagrams notably swimline, comtain a number of decodative notes which relationship with the flowchart is not reconstructed:

![Capture swimline visio](screenshots/capture-visio-example3.png)

```cmd	
VisioMermaidGen.exe -inputfile=example3.vsdx -page=Page-1
```
```code
flowchart TB
S31["CFF Container"]
S34["Swimlane List"]
S35["Swimlane"]
S38["Swimlane.9"]
S41["Swimlane.15"]
S44["Phase List"]
S45["Separator"]
S48(("Start"))
S50(("End"))
S51[["Process"]]
S52[["Process"]]
S53[["Process"]]
S54{"Decision"}
S55[["Process"]]
S61["Document"]

S48 --> S53
S53 --> S54
S54 -- "No" --> S52
S52 --> S51
S54 -- "Yes" --> S61
S61 --> S55
S55 --> S50
S51 --> S50

```
```mermaid
flowchart TB
S31["CFF Container"]
S34["Swimlane List"]
S35["Swimlane"]
S38["Swimlane.9"]
S41["Swimlane.15"]
S44["Phase List"]
S45["Separator"]
S48(("Start"))
S50(("End"))
S51[["Process"]]
S52[["Process"]]
S53[["Process"]]
S54{"Decision"}
S55[["Process"]]
S61["Document"]

S48 --> S53
S53 --> S54
S54 -- "No" --> S52
S52 --> S51
S54 -- "Yes" --> S61
S61 --> S55
S55 --> S50
S51 --> S50
```

![Capture swimline mermaid rendering](screenshots/capture-mermaid-example3.png)

There exists the [mermaid swimline](https://mermaid.js.org/syntax/swimlanes.html) shape implemented through `subgraph`:
```code
flowchart TB


 subgraph "Function 1"
    S48(("Start"))
    S50(("End"))

  end
  subgraph "Function 2"
S51[["Process"]]
S52[["Process"]]
S53[["Process"]]
  end
  subgraph "Function 3"
S54{"Decision"}
S55[["Process"]]

S61@{ shape: doc, label: "Document" }
  end


S48 --> S53
S53 --> S54
S54 -- "No" --> S52
S52 --> S51
S54 -- "Yes" --> S61
S61 --> S55
S55 --> S50
S51 --> S50
```
```mermaid
flowchart TB


 subgraph "Function 1"
    S48(("Start"))
    S50(("End"))

  end
  subgraph "Function 2"
S51[["Process"]]
S52[["Process"]]
S53[["Process"]]
  end
  subgraph "Function 3"
S54{"Decision"}
S55[["Process"]]

S61@{ shape: doc, label: "Document" }
  end


S48 --> S53
S53 --> S54
S54 -- "No" --> S52
S52 --> S51
S54 -- "Yes" --> S61
S61 --> S55
S55 --> S50
S51 --> S50

```

```sh
export IMAGE=test-visio
docker run --rm --name $IMAGE -it -w /data -v $(pwd):/data $IMAGE example3.vsdx --dump --page "Page-1" 2>&1| tee result.xml
```

`result.xml` (truncated):

```xml
<PageContents xmlns="http://schemas.microsoft.com/office/visio/2012/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" xml:space="preserve">
  <Shapes>
    <Shape ID="38" NameU="Swimlane.9" IsCustomNameU="1" Name="Swimlane.9" IsCustomName="1" Type="Group" Master="6" UniqueID="{E465CF47-005A-4C07-A5D6-3CC12E44794B}">
      <Cell N="PinX" V="5.846456692912119" />
      <Cell N="PinY" V="6.71990093980188" />
      <Cell N="Width" V="10.90551181102363" />
      <Cell N="Height" V="1.235077470154939" />
      <Cell N="LocPinX" V="5.452755905511815" F="Inh" />
      <Cell N="LocPinY" V="0.6175387350774695" F="Inh" />
      <Cell N="FillForegnd" V="#418ab3" F="Inh" />
      <Cell N="FillBkgnd" V="#4d4d4d" F="Inh" />
      <Cell N="Relationships" V="0" F="SUM(DEPENDSON(5,Sheet.34!SheetRef()),DEPENDSON(1,Sheet.65!SheetRef(),Sheet.51!SheetRef(),Sheet.50!SheetRef(),Sheet.48!SheetRef()))" />
      <Section N="User">
        <Row N="msvSDContainerMargin">
          <Cell N="Value" V="0.2952755905511811" U="MM" F="Sheet.31!User.visMargins" />
        </Row>
        ...
      </Section>
      <Shapes>
        <Shape ID="39" Type="Shape" MasterShape="6" UniqueID="{B1CF05DA-5136-4740-BEB8-B0C54D1C71F7}">
          <Cell N="PinX" V="5.452755905511815" F="Inh" />
          <Cell N="PinY" V="0.6175387350774695" F="Inh" />
          <Cell N="Width" V="10.90551181102363" F="Inh" />
          <Cell N="Height" V="1.235077470154939" F="Inh" />
          <Cell N="LocPinX" V="5.452755905511815" F="Inh" />
          <Cell N="LocPinY" V="0.6175387350774695" F="Inh" />
          <Cell N="FillForegnd" V="#418ab3" F="Inh" />
          <Cell N="FillBkgnd" V="#4d4d4d" F="Inh" />
          <Cell N="LineColor" V="#254f65" F="Inh" />
          <Section N="User">
            <Row N="visAltText">
              <Cell N="Value" V="" U="STR" />
              <Cell N="Prompt" V="" F="No Formula" />
            </Row>
          </Section>
          <Section N="Geometry" IX="0">
            <Row T="LineTo" IX="2">
              <Cell N="X" V="10.90551181102363" F="Inh" />
            </Row>
            <Row T="LineTo" IX="3">
              <Cell N="X" V="10.90551181102363" F="Inh" />
              <Cell N="Y" V="1.235077470154939" F="Inh" />
            </Row>
            <Row T="LineTo" IX="4">
              <Cell N="Y" V="1.235077470154939" F="Inh" />
            </Row>
          </Section>
        </Shape>
      ...
  </Shapes>
  <Connects>
    <Connect FromSheet="65" FromCell="EndX" FromPart="12" ToSheet="50" ToCell="PinX" ToPart="3" />
    <Connect FromSheet="65" FromCell="BeginX" FromPart="9" ToSheet="51" ToCell="PinX" ToPart="3" />
    <Connect FromSheet="64" FromCell="EndX" FromPart="12" ToSheet="50" ToCell="PinX" ToPart="3" />
    <Connect FromSheet="64" FromCell="BeginX" FromPart="9" ToSheet="55" ToCell="PinX" ToPart="3" />
    <Connect FromSheet="63" FromCell="EndX" FromPart="12" ToSheet="55" ToCell="PinX" ToPart="3" />
    ...
  </Connects>
</PageContents>

```
but its generation from Visio is not implemented yet.

Visio swimlane investigation — example3.vsdx / Page-1
=====================================================

OBJECTIVE
---------
Determine how to translate Visio cross-functional flowchart structure
into Mermaid subgraphs.

Keep two different concerns separate:

1. Execution topology:
   Process nodes, decisions, connectors, connector labels.

2. Organizational topology:
   Swimlanes, lane names, lane ordering, possibly phases.

The Mermaid subgraphs should represent lane membership.
The Mermaid arrows should represent execution flow.

IMPORTANT XML FINDINGS
---------------------

A. Lane membership is already encoded semantically.

Process shapes contain a Property section with a Function row.
Its Value identifies the lane:

    Function 1
    Function 2
    Function 3

The corresponding formula refers to:

    CONTAINERSHEETREF(1,"Swimlane")!User.VISHEADINGTEXT

This is much better evidence than attempting to determine lane
membership from the X/Y coordinates of each process shape.

B. Actual node-to-lane assignments from the dump:

    Shape ID    Shape       Property.Function
    --------    ----------  -----------------
    48          Start       Function 1
    50          End         Function 1
    51          Process     Function 1
    52          Process     Function 3
    53          Process     Function 2
    54          Decision    Function 3
    55          Process     Function 2
    61          Document    Function 3

NOTE:
The original hand-made Mermaid draft assigned shapes 51, 52 and 53
differently. That draft was illustrative. Verify the intended result
against the actual Visio page before treating it as authoritative.

C. Swimlane shapes

The dump contains lane-related shapes, including:

    Swimlane
    Swimlane.9
    Swimlane.15

Their User.visHeadingText values should provide the displayed lane
names. User.visNavOrder is worth investigating for lane ordering.

There are also structural/container shapes:

    CFF Container
    Swimlane List
    Phase List
    Separator

Do not automatically serialize these as ordinary flowchart nodes.
They are Visio's diagram scaffolding, not necessarily business-process
steps.

D. Connector topology

The Connects section provides explicit connector endpoints.
The extracted connections are:

    Connector ID    From    To    Label
    -------------   ----    --    -----
    56              48      53
    57              53      54
    59              54      52    No
    60              52      51
    62              54      61    Yes
    63              61      55
    64              55      50
    65              51      50

Use Connects as an explicit source for endpoint relationships.
Connector text supplies labels such as Yes and No.

IMPLEMENTATION APPROACH
-----------------------

1. Discover swimlane definitions:
   - Identify actual Swimlane shapes.
   - Read User.visHeadingText.
   - Investigate User.visNavOrder.
   - Preserve the Visio lane identity.

2. Classify process nodes:
   - Read Property.Function.
   - Associate each process node with its lane.
   - Keep the original shape ID as the stable node identifier.

3. Extract connectors:
   - Use the Connects section for From/To relationships.
   - Preserve connector labels.
   - Avoid creating edges for structural/container shapes.

4. Serialize:
   - Emit flowchart TB.
   - Emit one Mermaid subgraph per swimlane.
   - Put each process node in its assigned subgraph.
   - Emit edges using the existing node identifiers.

MODEL DESIGN
------------

Keep the existing Flowchart.Nodes and Flowchart.Edges.

Potential additions:

    Flowchart
        Swimlanes

    Swimlane
        Id
        Name
        NavOrder

    Node
        SwimlaneId

Avoid making the Mermaid serializer responsible for interpreting
Visio XML. The extraction layer should produce a model that already
knows which lane owns each node.

IMPORTANT LIMITATION
-------------------

Mermaid subgraphs can express lane membership, but they do not
necessarily reproduce Visio's exact two-dimensional swimlane layout.
Visio phases/separators may require a separate representation.

Do not introduce geometric containment as the first solution:
the Property.Function relationship already supplies semantic
membership information.

NEXT INVESTIGATION
------------------

Inspect the XML for:
- User.visHeadingText on each Swimlane.
- User.visNavOrder and its relationship to visual lane ordering.
- Whether Phase List / Separator contains meaningful phase metadata.
- Whether Property.Function values consistently match the
  User.visHeadingText values of the actual lane shapes.

Keep the original XML dump as the evidence for these decisions.

![Capture swimline mermaid rendering](screenshots/capture-mermaid-example3a.png)


# OfficeIMO Visio API: Swimlane Reconstruction as an Abstraction Exercise

## Objective

Demonstrate the practical value of OfficeIMO's Visio object model by reconstructing a cross-functional flowchart (swimlane diagram) and assessing how much of the original structure can be recovered.

The exercise is more meaningful than simply demonstrating that the API provides convenient access to pages, shapes, and connectors. It demonstrates both successful reconstruction and the ability to measure what remains unfinished.

## 1. OfficeIMO as a lightweight domain-specific abstraction

OfficeIMO provides a navigable object model for common Visio relationships:

| Visio relationship | Object-model abstraction |
|---|---|
| Page → Shapes | `Page.Shapes` |
| Page → Connectors | `Page.Connectors` |
| Connector → Begin shape | `Connector.Begin` |
| Connector → End shape | `Connector.End` |

This is not a fully fluent DSL in the sense of Gatling or the Java/Scala ecosystem. Nevertheless, it is much closer to a domain-specific language than direct XML navigation.

The consumer expresses *what relationship to inspect*, rather than *how to traverse the serialized representation to discover it*.

## 2. The XML alternative

Reconstructing the same relationships through raw XML requires explicit work:

1. Locate the page by name.
2. Find the shapes belonging to that page.
3. Locate connector records.
4. Resolve connector references to their source and destination shapes.
5. Extract labels and other relevant properties.
6. Perform additional lookups to establish relationships.

Even a seemingly simple question—

"Does shape `bar` belong to page `foo`, and what are its connected shapes?"

—requires representation-specific traversal and reference resolution.

The XML exercise therefore illustrates the cost of working directly against the serialized document structure.

## 3. Swimlane reconstruction: a more substantial demonstration

The cross-functional flowchart exercise provides a realistic use case.

The reconstruction has two independent dimensions:

- **Process topology:** Nodes, decisions, connectors, and execution flow.
- **Organizational topology:** Swimlanes, lane names, lane ordering, and potentially phases.

OfficeIMO makes it practical to discover the basic document structure and progressively reconstruct these relationships.

The XML dump remains useful for investigating additional Visio-specific metadata, such as:

- `Property.Function`
- `User.visHeadingText`
- `User.visNavOrder`

These properties can help establish which process nodes belong to which swimlanes and how the lanes should be ordered.

## 4. Positive reconstruction and negative reconstruction

An important benefit of an object model is that it supports both successful reconstruction and meaningful diagnostics about incomplete reconstruction.

For example:

### Visio page reconstruction diagnostics

**Page:** `Page-1`

**Collected and resolved:**

- [x] Page identified
- [x] Shapes enumerated
- [x] Connectors enumerated
- [x] Connector begin/end relationships resolved
- [x] Swimlane definitions identified
- [x] Process nodes associated with swimlanes

**Remaining work:**

- [ ] Verify swimlane ordering
- [ ] Interpret phase/separator metadata
- [ ] Reconstruct exact visual layout
- [ ] Serialize the complete Mermaid representation

**Current result:**

- Process topology reconstructed.
- Organizational topology partially reconstructed.
- Visual fidelity not yet established.

This is effectively a reconstruction progress report.

It distinguishes between elements successfully discovered, relationships successfully resolved, metadata interpreted, and output still requiring work.

## 5. The cider analogy

The distinction can be expressed through a simple analogy:

> We collected the apples, peeled them, and removed the seeds. Producing cider is still unfinished work.

This is a useful way to describe partial progress: the completed stages are explicit, and the remaining work is identifiable.

With OfficeIMO, the consumer can report meaningful intermediate results because the object model already exposes recognizable domain concepts.

With raw XML, the consumer must first implement much of the traversal and reference-resolution infrastructure. Until that machinery exists, it can be difficult even to state clearly how far the reconstruction has progressed.

## 6. The central lesson for OfficeIMO

An object model provides more than shorter access to document elements. It also provides a natural vocabulary for describing reconstruction completeness.

The benefits are:

1. **Simpler navigation:** Common relationships are directly accessible.
2. **Less representation-specific code:** Consumers do not need to reproduce XML traversal and reference resolution.
3. **Progress visibility:** Reconstruction can be divided into identifiable stages.
4. **Meaningful diagnostics:** Successfully recovered information can be distinguished from unresolved or unsupported information.
5. **Selective XML inspection:** Raw XML remains available as an escape hatch when the object model does not yet expose a particular piece of metadata.

## Conclusion

The swimlane reconstruction exercise is a stronger demonstration of OfficeIMO's value than a synthetic example involving only page and shape enumeration.

The successful Mermaid reconstruction demonstrates what the abstraction enables.

The reconstruction diagnostics demonstrate what the abstraction makes measurable.

The XML dump provides a complementary mechanism for investigating metadata that the current public API may not expose conveniently.

**The object model is therefore not merely a convenience wrapper around XML. It is an abstraction that makes document structure, relationships, and reconstruction progress understandable to its consumers.**


| Visio information | Available in iterator | Mermaid mapping |
|---|---|---|
| Start/End | Master Name | `((...))` |
| Decision | Master Name | `{...}` |
| Data | Master Name | `[/.../]` |
| Process | Master Name | `[...]` |
| Shape text | Text | Node caption |
| Connector endpoints | From / To | `-->` |
| Connector label | Label | `-->|...|` |

One particularly useful detail: your Process.5 and Process.7 names are instance identities, not shape types. You can preserve their uniqueness internally while using readable captions in Mermaid.
3. The important qualification
There are two different levels of fidelity:
1. Structural fidelity: preserve nodes, connections, labels, and direction.
2. Visual fidelity: preserve positions, dimensions, routing, grouping, colors, fonts, and other graphical properties.

Property	Example	Meaning
Id	8	Instance identifier
NameU	Process.5	Instance name
MasterNameU	Process	Shape kind
Text	Process	Visible caption

#### Sequence Challenge



the payment sequence diagram is popular in banking repositories for a fairly obvious reason: it is the closest thing to a miniature, universally recognizable banking integration architecture.

A typical payment flow gives you several architectural participants:
- Customer / Channel
- API Gateway
- Authentication / Authorization
- Payment Service
- Fraud Detection
- Core Banking / Ledger
- External Payment Network
- Notification Service
And several interesting interactions:
1. Initiate payment.
2. Authenticate and authorize.
3. Check available funds.
4. Perform fraud screening.
5. Submit payment.
6. Receive acceptance or rejection.
7. Update transaction status.
8. Notify the customer.

Sample Visio Sequence Diagram: Download a ready-to-edit .vsdx sequence diagram file `ALL SEQUENCE DIAGRAM 1.0.vsdx`
directly from the [NguyenVietToan/introduction-to-software-technology](https://github.com/NguyenVietToan/introduction-to-software-technology/blob/master/ALL%20SEQUENCE%20DIAGRAM%201.0.vsdx repository.
![capture visio sequence 1](screenshots/capture-visio-sequence1.png)


```cmd
VisioMermaidGen.exe -inputfile=sequence.vsdx  -page="Page-1"
```
```text
Page: "Page-1"
Shapes: 12
Connectors: 0
Shapes:
Id: "1" Name: "" Master Name: "" Text: ""  Type: "Guide" ConnectionPoints: 0
Id: "2" Name: "Object lifeline" Master Name: "Object lifeline" Text: "LOGIN FORM"  Type: "Group" ConnectionPoints: 40
Id: "7" Name: "Activation" Master Name: "Activation" Text: ""  Type: "Shape" ConnectionPoints: 43
Id: "8" Name: "Return Message.44" Master Name: "Return Message.44" Text: "RESPONE()"  Type: "Shape" ConnectionPoints: 0
Id: "9" Name: "Actor lifeline" Master Name: "Actor lifeline" Text: "EMPLOYEE"  Type: "Group" ConnectionPoints: 39
Id: "14" Name: "Actor lifeline.251" Master Name: "Actor lifeline" Text: "DATABASE"  Type: "Group" ConnectionPoints: 39
Id: "19" Name: "Message.256" Master Name: "Message.41" Text: "LOGIN()"  Type: "Shape" ConnectionPoints: 0
Id: "20" Name: "Message.258" Master Name: "Message.41" Text: "CHECK_ACCOUNT()"  Type: "Shape" ConnectionPoints: 0
Id: "21" Name: "Self Message.261" Master Name: "Self Message.43" Text: "CHECK()"  Type: "Shape" ConnectionPoints: 0
Id: "22" Name: "Activation.262" Master Name: "Activation" Text: ""  Type: "Shape" ConnectionPoints: 40
Id: "23" Name: "Activation.1041" Master Name: "Activation" Text: ""  Type: "Shape" ConnectionPoints: 40
Id: "24" Name: "Return Message.1042" Master Name: "Return Message.44" Text: "NOTIFICATION()"  Type: "Shape" ConnectionPoints: 0
flowchart TB
S1["S1"]
S2["LOGIN FORM"]
S7["Activation"]
S8["RESPONE()"]
S9["EMPLOYEE"]
S14["DATABASE"]
S19["LOGIN()"]
S20["CHECK_ACCOUNT()"]
S21["CHECK()"]
S22["Activation.262"]
S23["Activation.1041"]
S24["NOTIFICATION()"]
```

```cmd
VisioMermaidGen.exe -inputfile=sequence.vsdx  -page="Page-1" -dump 2>&1 1>nul| tee a.xml
```

```powershell
$x = [xml](get-content -raw a.xml)
$x.PageContents.Connects.Connect|select-object -first 1|select-object -expandproperty outerxml
```
```xml
<Connect FromSheet="7" FromCell="BeginX" FromPart="9" ToSheet="2" ToCell="Connections.X9" ToPart="108" xmlns="http://schemas.microsoft.com/office/visio/2012/main" />
```
The other example, from
[basic helicopter game](https://github.com/DJCrossman/helicopter/raw/refs/heads/master/UML%20Sequence%20Diagram.vsdx) - illustrated same issue:

![capture visio sequence 2](screenshots/capture-visio-sequence2.png)


```cmd
VisioMermaidGen.exe -inputfile=sequence2.vsdx -page="Page-1"
```
```text
Page: "Page-1"
Shapes: 4
Connectors: 0
Shapes:
Id: "1" Name: "Object lifeline" Master Name: "Object lifeline" Text: "Game"  Type: "Group" ConnectionPoints: 0
Id: "6" Name: "Actor lifeline" Master Name: "Actor lifeline" Text: ""  Type: "Group" ConnectionPoints: 0
Id: "11" Name: "Message" Master Name: "Message" Text: ""  Type: "Shape" ConnectionPoints: 0
Id: "12" Name: "Return Message" Master Name: "Return Message" Text: ""  Type: "Shape" ConnectionPoints: 0
flowchart TB
S1["Game"]
S6["Actor lifeline"]
S11["Message"]
S12["Return Message"]
```
```cmd
VisioMermaidGen.exe -inputfile=sequence2.vsdx  -page="Page-1" -dump 2>&1 1>nul| tee sequence2.xml
```
```powershell
$x = [xml](get-content -raw sequence2.xml)
$x.PageContents.Connects.Connect|select-object -first 1|select-object -expandproperty outerxml
```

```xml
<Connect FromSheet="12" FromCell="EndX" FromPart="12" ToSheet="6" ToCell="Connections.X5" ToPart="104" xmlns="http://schemas.microsoft.com/office/visio/2012/main" />
```
```powershell
Add-Type -Path '.\OfficeIMO.Visio.dll'
[OfficeIMO.Visio.VisioShape].GetProperties()|Select-Object Name, PropertyType
```
```text
Name                                   PropertyType
----                                   ------------
Id                                     System.String
Name                                   System.String
NameU                                  System.String
Type                                   System.String
Master                                 OfficeIMO.Visio.VisioMaster
MasterShapeId                          System.String
MasterShape                            OfficeIMO.Visio.VisioShape
MasterNameU                            System.String
LineWeight                             System.Double
Angle                                  System.Double
Text                                   System.String
TextStyle                              OfficeIMO.Visio.VisioTextStyle
LineColor                              OfficeIMO.OfficeColor
FillColor                              OfficeIMO.OfficeColor
LinePattern                            System.Int32
FillPattern                            System.Int32
Parent                                 OfficeIMO.Visio.VisioShape
Children                               System.Collections.Generic.IList`1[Of...
ConnectionPoints                       System.Collections.Generic.IList`1[Of...
LayerNames                             System.Collections.Generic.ISet`1[Sys...
Hyperlinks                             System.Collections.Generic.IList`1[Of...
UserCells                              System.Collections.Generic.IList`1[Of...
ShapeData                              System.Collections.Generic.IList`1[Of...
Protection                             OfficeIMO.Visio.VisioShapeProtection
PlacementStyle                         System.Nullable`1[OfficeIMO.Visio.Vis...
PlacementFlip                          System.Nullable`1[OfficeIMO.Visio.Vis...
PlowCode                               System.Nullable`1[OfficeIMO.Visio.Vis...
AllowPlacementOnTop                    System.Nullable`1[System.Boolean]
AllowHorizontalConnectorRoutingThrough System.Nullable`1[System.Boolean]
AllowVerticalConnectorRoutingThrough   System.Nullable`1[System.Boolean]
CanSplitShapes                         System.Nullable`1[System.Boolean]
CanBeSplit                             System.Nullable`1[System.Boolean]
ContainerMemberIds                     System.Collections.Generic.IList`1[Sy...
ContainerOwnerIds                      System.Collections.Generic.IList`1[Sy...
IsContainer                            System.Boolean
IsCallout                              System.Boolean
IsBackgroundSurface                    System.Boolean
IsDiagramAdornment                     System.Boolean
CalloutTargetId                        System.String
Data                                   System.Collections.Generic.Dictionary...
Width                                  OfficeIMO.OfficeLength
Height                                 OfficeIMO.OfficeLength
PinX                                   OfficeIMO.OfficeLength
PinY                                   OfficeIMO.OfficeLength
LocPinX                                OfficeIMO.OfficeLength
LocPinY                                OfficeIMO.OfficeLength

```
```powershell
[OfficeIMO.Visio.VisioConnector].GetProperties() | Select-Object Name, PropertyTyp
```
```text
Name                    PropertyType
----                    ------------
Id                      System.String
From                    OfficeIMO.Visio.VisioShape
To                      OfficeIMO.Visio.VisioShape
FromConnectionPoint     OfficeIMO.Visio.VisioConnectionPoint
ToConnectionPoint       OfficeIMO.Visio.VisioConnectionPoint
Kind                    OfficeIMO.Visio.ConnectorKind
BeginArrow              System.Nullable`1[OfficeIMO.Visio.EndArrow]
EndArrow                System.Nullable`1[OfficeIMO.Visio.EndArrow]
Label                   System.String
LabelPlacement          OfficeIMO.Visio.VisioConnectorLabelPlacement
TextStyle               OfficeIMO.Visio.VisioTextStyle
Waypoints               System.Collections.Generic.IList`1[OfficeIMO.Visio.V...
LayerNames              System.Collections.Generic.ISet`1[System.String]
Hyperlinks              System.Collections.Generic.IList`1[OfficeIMO.Visio.V...
ShapeData               System.Collections.Generic.IList`1[OfficeIMO.Visio.V...
Data                    System.Collections.Generic.Dictionary`2[System.Strin...
Protection              OfficeIMO.Visio.VisioProtection
RouteStyle              System.Nullable`1[OfficeIMO.Visio.VisioPageRouteStyle]
RouteAppearance         System.Nullable`1[OfficeIMO.Visio.VisioLineRouteExte...
LineJumpStyle           System.Nullable`1[OfficeIMO.Visio.VisioLineJumpStyle]
LineJumpCode            System.Nullable`1[OfficeIMO.Visio.VisioConnectorLine...
HorizontalJumpDirection System.Nullable`1[OfficeIMO.Visio.VisioHorizontalLin...
VerticalJumpDirection   System.Nullable`1[OfficeIMO.Visio.VisioVerticalLineJ...
RerouteBehavior         System.Nullable`1[OfficeIMO.Visio.VisioConnectorRero...
LineColor               OfficeIMO.OfficeColor
LineWeight              System.Double
LinePattern             System.Int32
StartPoint              OfficeIMO.Drawing.OfficePoint
EndPoint                OfficeIMO.Drawing.OfficePoint

```

The sequence diagram is not represented as a conventional collection of Visio connectors.

Instead:
- Lifelines are groups.
- Messages are ordinary shapes.
- Message endpoints have connection relationships in the Visio page XML.
- page.Connectors does not expose those relationships as VisioConnector objects.


One needs to explore further:

```c#
					foreach (VisioShape shape in shapes) {
							var node = new Node(shape);
							try {
								if (String.IsNullOrEmpty(node.NameU))
									flowchart.AddNode(node, node.Text);
								else
									flowchart.AddNode(node);
							} catch (ArgumentNullException e) {
								Logger.Log(String.Format("Ignoring exception : {0}", e.Message));
								errors++;
							} catch (ArgumentException e) {
								Logger.Log(String.Format("Ignoring exception : {0}", e.Message));
							}

							// Node: custom DTO
							Logger.Log(String.Format(
								"Node: Id: \"{0}\" Name: \"{1}\" Master Name: \"{2}\" Text: \"{3}\"",
								node.Id, node.NameU, node.MasterNameU,
								(node.Text ?? "").Trim()));

							// Shape: OfficeIMO API
							Logger.Log(String.Format(
								"Shape: Id: \"{0}\" Type: \"{1}\" ConnectionPoints: {2} Children: {3} Parent: {4}",
								shape.Id,
								shape.Type,
								shape.ConnectionPoints.Count,
								shape.Children.Count,
								shape.Parent != null ? shape.Parent.Id : "null"));

							// Inspect immediate children of groups
							foreach (VisioShape child in shape.Children) {
								Logger.Log(String.Format(
									"  Child: Id: \"{0}\" NameU: \"{1}\" Master: \"{2}\" Type: \"{3}\" Text: \"{4}\" ConnectionPoints: {5} Children: {6}",
									child.Id,
									child.NameU,
									child.MasterNameU,
									child.Type,
									(child.Text ?? "").Trim(),
									child.ConnectionPoints.Count,
									child.Children.Count));
							}
						}

```
```cmd
VisioMermaidGen.exe -inputfile=sequence2.vsdx -page="Page-1" -deep
```
```text
Page: "Page-1"
Shapes: 4
Connectors: 0
Shapes:
Node: Id: "1" Name: "Object lifeline" Master Name: "Object lifeline" Text: "Game"
Shape: Id: "1" Type: "Group" ConnectionPoints: 0 Children: 4 Parent: null
  Child: Id: "2" NameU: "Object lifeline" Master: "Object lifeline" Type: "Shape" Text: "" ConnectionPoints: 0 Children: 0
  Child: Id: "3" NameU: "Object lifeline" Master: "Object lifeline" Type: "Shape" Text: "" ConnectionPoints: 0 Children: 0
  Child: Id: "4" NameU: "Object lifeline" Master: "Object lifeline" Type: "Shape" Text: "" ConnectionPoints: 0 Children: 0
  Child: Id: "5" NameU: "Object lifeline" Master: "Object lifeline" Type: "Shape" Text: "" ConnectionPoints: 0 Children: 0
Node: Id: "6" Name: "Actor lifeline" Master Name: "Actor lifeline" Text: ""
Shape: Id: "6" Type: "Group" ConnectionPoints: 0 Children: 4 Parent: null
  Child: Id: "7" NameU: "Actor lifeline" Master: "Actor lifeline" Type: "Shape" Text: "" ConnectionPoints: 0 Children: 0
  Child: Id: "8" NameU: "Actor lifeline" Master: "Actor lifeline" Type: "Shape" Text: "" ConnectionPoints: 0 Children: 0
  Child: Id: "9" NameU: "Actor lifeline" Master: "Actor lifeline" Type: "Shape" Text: "" ConnectionPoints: 0 Children: 0
  Child: Id: "10" NameU: "Actor lifeline" Master: "Actor lifeline" Type: "Shape" Text: "" ConnectionPoints: 0 Children: 0
Node: Id: "11" Name: "Message" Master Name: "Message" Text: ""
Shape: Id: "11" Type: "Shape" ConnectionPoints: 0 Children: 0 Parent: null
Node: Id: "12" Name: "Return Message" Master Name: "Return Message" Text: ""
Shape: Id: "12" Type: "Shape" ConnectionPoints: 0 Children: 0 Parent: null
flowchart TB
S1["Game"]
S6["Actor lifeline"]
S11["Message"]
S12["Return Message"]
```

audience does not necessarily need another dry chronology of Excel, Visio, Access, dBASE and FoxPro. They need:
- 90% recognizable historical facts.
- 10% theatrical exaggeration, suspense, irony and carefully placed ambiguity.
- A little puzzle that makes the audience reconsider what they thought they knew

|Historical example|What actually created the advantage|
|------------------|-----------------------------------|
|Excel|A strong application that helped pull users into Windows|
|Visio|A product deliberately designed to exploit Windows adoption|
|Access|A usable application amplified by Microsoft's platform and distribution|
|OfficeIMO Visio|Semantic interpretation that turns file contents into meaningful diagram structures|


DRUM ROLL.

"It is not the dress that made the woman; it is the woman that made the dress."

And now, ladies and gentlemen, let us look at the software industry.

Microsoft Excel first appeared on the Macintosh, before Windows had established itself as the dominant desktop environment. Microsoft was willing to put its spreadsheet on somebody else's platform.

Then Windows arrived as a commercial opportunity. Excel became one of the reasons to acquire Windows. And when Windows was still too unfamiliar to many customers, Microsoft supplied the Windows runtime with Excel.

"Just for you?"

"For you."

"Only for me?"

"Only for you."

"You promise?"

"I promise."



And the customer received Excel, Windows, and a reason to become part of the Microsoft ecosystem.

CUT TO VISIO.

Visio's founders saw the corporate adoption of Windows coming. They did not merely happen to produce a Windows application. They deliberately chose diagramming as a product category that would benefit from the emerging graphical desktop.

Visio grew into a substantial independent software business before Microsoft acquired it.

Here the evidence is unusually explicit: the founder himself described the strategy of riding the Windows adoption wave.

Now consider Access.

dBASE had helped establish the desktop database market. Borland acquired Ashton-Tate and dBASE. Paradox was a formidable competitor. FoxPro was technically respected.

But the battlefield changed.

Windows was no longer just another environment to support. It was becoming the environment in which business software was expected to live.

Microsoft acquired Fox Software, introduced Access, and used its enormous platform advantage to establish a commanding position in the Windows desktop database market.

FoxPro survived for years, eventually becoming Visual FoxPro. dBASE and Paradox continued to exist in various forms. But the center of gravity had moved.


the one who pleases you the best way - is you ,  yourself.
The best way to make people like you is to like yourself.

#### Acknowledging the vendor: the interpreter deserves credit

Before discussing the remaining gaps, a word of appreciation is warranted.

**Kudos to the OfficeIMO vendor: it works remarkably well with ordinary Visio flowchart diagrams.**

This is not a trivial achievement. Reading the underlying document structure and reconstructing meaningful shapes and relationships is considerably more valuable than merely extracting XML fragments.

However, two diagram categories expose interesting boundaries of the current abstraction.

##### 1. Sequence diagrams: when a connector is not a connector

Sequence diagrams introduce a different challenge.

What Visio visually presents as interactions between participants, lifelines, activation regions and messages does not necessarily correspond to the conventional connector objects exposed by the OfficeIMO abstraction.

Some of the apparent connections are represented through specialized or synthetic Visio structures.

Consequently, a diagram that looks perfectly connected to the human observer may produce an OfficeIMO object model in which those relationships are not represented as ordinary connectors.

This is not necessarily a defect in OfficeIMO. It may be a boundary between its current abstraction and the underlying Visio representation.

The next exercise is therefore not simply to extract more connectors, but to understand how Visio represents sequence-diagram semantics and how much of that representation OfficeIMO already exposes.

##### 2. Swimlanes: the background is part of the diagram's meaning

Swimlane diagrams introduce another complication.

The background contains structural regions, subdivisions and sometimes nested containers. Their visual arrangement establishes the organizational dimensions of the process.

The difficulty is that the background's chessboard-like structure and the foreground flow are not necessarily represented as one straightforward hierarchy.

One may need to traverse sideways through the document structure to associate the foreground activities with the appropriate lanes and subdivisions.

In other words, the diagram's meaning is distributed across more than its visible foreground shapes and conventional connectors.

##### The distinction

These experiments suggest three increasingly demanding reconstruction exercises:

1. **Flowchart:** reconstruct nodes and edges.
2. **Sequence diagram:** reconstruct participants, lifelines and message semantics, including synthetic relationships.
3. **Swimlane diagram:** reconstruct the process together with its spatial and organizational classification.

The important observation is that success at the first level should not be dismissed because the second and third levels require additional work.

Nor should success at the first level be mistaken for proof that all Visio diagram families have been semantically reconstructed.

The objective is not to criticize an abstraction for not yet covering every corner of Visio. It is to establish precisely where the abstraction works, where it needs extension, and where the underlying Visio model requires additional interpretation.


protecting a working baseline while experimenting with more complicated reconstruction algorithms.


one deliberately small number of properties in the custom `Node` object:

![capture node members](screenshots/capture-node-member.png)

compared to original `Shape`:

![capture shape members](screenshots/capture-shape-member.png)

There are actually three different engineering concerns here:
1. Flowchart: relatively straightforward extraction. Shapes become nodes, connectors become edges. The existing flattened DTO is sufficient for much of the work.
2. Swimlane: requires semantic reconstruction. A Visio page's visual organization, containers, lanes and membership must be interpreted rather than merely enumerated.
3. Sequence diagram: requires a different reconstruction strategy altogether. Lifelines, activation bars, messages and ordering have to be inferred from Visio-specific structures.


### Sequence diagram extraction: current findings

The initial OfficeIMO extraction of two public Visio UML sequence-diagram samples exposes an important limitation.

The lifelines are represented as grouped shapes, each containing four child shapes. Message and return-message elements are exposed as ordinary top-level shapes. However, `VisioPage.Connectors` is empty in both samples, so the current flowchart-oriented extraction produces nodes but no relationships.

This does not establish that the relationship information is absent from the document. The XML dump contains page-level `Connect` records linking message-shape endpoints to lifeline connection points. The next step is to determine whether OfficeIMO exposes these relationships through another API or whether the relevant metadata is not currently surfaced.

For now, this is a diagnostic checkpoint, not a failed conversion or a claim that sequence-diagram reconstruction is impossible. The extraction boundary has been identified; reconstruction remains future work.
### Note

|dimension|Java|JavaScript|
|Elementary|Elementary-school straightforw|College-level sophisticated|
|complexty|Explicit complexity | implicit complexity |
|Compilation|Compiled to bytecode|Traditionally interpreted<br/>JIT-compiled nowadays|
|Stability|Strongly typed, comparatively predictable|Dynamically typed, flexible|
|Age|Old (1995)|Young (1995)|

SPREAD (an acronym for Systems Programming, Research, Engineering, And Development)
Well, if __James Gosling__ had been at the SPREAD presentation, I would say, um...

> *"Oh, wise men."*

And if __Brendan Eich__ had been there...

> *"Idiots."*


### See Also:
  * https://github.com/TopLocalAI/vsdx-sample-files/tree/main/samples - basic samples, no sequences
  * https://github.com/DJCrossman/helicopter/raw/refs/heads/master/UML%20Sequence%20Diagram.vsdx
  * https://evotec.xyz/blog/officeimo-free-cross-platform-microsoft-word-net-library/
  * https://github.com/VerifyTests/Verify.OfficeIMO
  * [Microsoft Access Examples](https://github.com/Access-projects/Access-examples) - examples of VBA, queries, macros, forms, reports and ribbon XML in an Microsoft Access database file
  * former [VBA support on Microsoft Q&A](https://github.com/OfficeDev/VBA-content) (NOTE: Sorry, in the browser, github by defult truncates the `access/VBA/access-VBA/articles` [directory](https://github.com/OfficeDev/VBA-content/tree/master/VBA/Access-VBA/articles) listing to 1,000 files. 3,735 entries were omitted from the directory)
  * new [location](https://github.com/MicrosoftDocs/VBA-Docs)
  * [upload files in ASP.NET Core](https://learn.microsoft.com/en-us/aspnet/core/mvc/models/file-uploads) - covers `CopyToAsunc` etc.
  * [ASP.NET Core fundamentals overview](https://learn.microsoft.com/en-us/aspnet/core/fundamentals/?view=aspnetcore-11.0&viewFallbackFrom=aspnetcore-8.0)

----
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
