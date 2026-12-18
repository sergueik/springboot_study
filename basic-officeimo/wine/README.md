### Info 

this is a work in progress
```
IMAGE=excel-wine
docker build -f Dockerfile -t $IMAGE .
```
```text
Step 1/21 : FROM i386/alpine:3.16
 ---> 293a552dcb55
Step 2/21 : USER root
 ---> Using cache
 ---> a902f91308e2
Step 3/21 : ARG WINE_VERSION=7.8-r0
 ---> Using cache
 ---> 340bcd120847
Step 4/21 : RUN apk add --no-cache wine=$WINE_VERSION curl ncurses-libs wget
 ---> Using cache
 ---> 9e43498c2d51
Step 5/21 : ARG TAG=20210206
 ---> Using cache
 ---> ee9231c6b817
Step 6/21 : RUN curl -skLo /usr/bin/winetricks https://raw.githubusercontent.com/Winetricks/winetricks/refs/tags/${TAG}/src/winetricks     && chmod +x /usr/bin/winetricks
 ---> Using cache
 ---> 7ff8ba414ded
Step 7/21 : USER root
 ---> Running in 56635fbb97c6
Removing intermediate container 56635fbb97c6
 ---> 31d87491a588
Step 8/21 : ARG UID=1000
 ---> Running in be9606aeaa25
Removing intermediate container be9606aeaa25
 ---> 9b1a15a90c91
Step 9/21 : ARG GID=1000
 ---> Running in 2bb5d1c0ead7
Removing intermediate container 2bb5d1c0ead7
 ---> 9c428f0349c0
Step 10/21 : ENV UID=${UID}
 ---> Running in c9b57c6726f0
Removing intermediate container c9b57c6726f0
 ---> 17c04899a775
Step 11/21 : ENV GID=${GID}
 ---> Running in c826d2464fe8
Removing intermediate container c826d2464fe8
 ---> 5b7240bc08be
Step 12/21 : ARG USER_NAME=wine
 ---> Running in e50695ebaa6e
Removing intermediate container e50695ebaa6e
 ---> 2feafc811526
Step 13/21 : ARG GROUP_NAME=wine
 ---> Running in 22db431ef372
Removing intermediate container 22db431ef372
 ---> d402d703ce04
Step 14/21 : RUN getent group $GROUP_NAME >/dev/null || addgroup -S $GROUP_NAME -g $GID
 ---> Running in f214a8083f4f
Removing intermediate container f214a8083f4f
 ---> d8b3f5951068
Step 15/21 : RUN getent passwd $UID || adduser -h /home/wine -u $UID -s /bin/sh -D -G $GROUP_NAME $USER_NAME --disabled-password --shell /bin/bash
 ---> Running in 1e77a328556b
Removing intermediate container 1e77a328556b
 ---> e92697b30d18
Step 16/21 : USER wine
 ---> Running in 2745a5d4c0bd
Removing intermediate container 2745a5d4c0bd
 ---> 457e095ac3e2
Step 17/21 : WORKDIR /home/wine
 ---> Running in 96213e00256e
Removing intermediate container 96213e00256e
 ---> dabe0e21aa57
Step 18/21 : RUN winetricks --force --unattended dotnet48 2>/dev/null
 ---> Running in 4cb188f283b4
warning: taskset/cpuset not available on your platform!
------------------------------------------------------
warning: You are running winetricks-20210206, latest upstream is winetricks-20260125!
------------------------------------------------------
------------------------------------------------------
warning: You should update using your distribution's package manager, --self-update, or manually.
------------------------------------------------------
Executing mkdir -p /home/wine
Using winetricks 20210206 - sha256sum: fca9fc58fa48951cecf67b8d42aa6b947f90307a08415d9403d2b8913e03a1d7 with wine-7.8 and WINEARCH=win32
Executing w_do_call dotnet48
Executing mkdir -p /home/wine
Executing load_dotnet48
------------------------------------------------------
warning: This package (dotnet48) is broken in wine-7.8. Broken since 5.18. See https://bugs.winehq.org/show_bug.cgi?id=49897 for more info. Use --force to try anyway.
------------------------------------------------------
------------------------------------------------------
warning: --force was used, so trying anyway. Caveat emptor.
------------------------------------------------------
Executing mkdir -p /home/wine/.cache/winetricks/dotnet48
Executing cd /home/wine/.cache/winetricks/dotnet48
Downloading https://download.visualstudio.microsoft.com/download/pr/7afca223-55d2-470a-8edc-6a1739ae3252/abd170b4b0ec15ad0222a809b761a036/ndp48-x86-x64-allos-enu.exe to /home/wine/.cache/winetricks/dotnet48
Executing cd /home/wine
Executing w_do_call remove_mono
Executing mkdir -p /home/wine
Executing load_remove_mono
------------------------------------------------------
warning: Mono does not appear to be installed.
------------------------------------------------------
Executing w_do_call dotnet40
Executing mkdir -p /home/wine
Executing load_dotnet40
------------------------------------------------------
warning: dotnet40 does not yet fully work or install on wine.  Caveat emptor.
------------------------------------------------------
Executing mkdir -p /home/wine/.cache/winetricks/dotnet40
Executing cd /home/wine/.cache/winetricks/dotnet40
Downloading https://download.microsoft.com/download/9/5/A/95A9616B-7A37-4AF6-BC36-D6EA96C8DAAE/dotNetFx40_Full_x86_x64.exe to /home/wine/.cache/winetricks/dotnet40
Executing cd /home/wine
Executing w_do_call remove_mono
Executing mkdir -p /home/wine
Executing load_remove_mono
------------------------------------------------------
warning: Mono does not appear to be installed.
------------------------------------------------------
Executing w_do_call winxp
Executing mkdir -p /home/wine
Executing load_winxp
Executing wine winecfg -v winxp
------------------------------------------------------
warning: Running /usr/bin/wineserver -w. This will hang until all wine processes in prefix=/home/wine/.wine terminate
------------------------------------------------------
Executing cd /home/wine/.cache/winetricks/dotnet40
Executing wine dotNetFx40_Full_x86_x64.exe /q /c:install.exe /q
...truncated...
Preparing: C:\81476871e497a68e3a14\netfx_Full.mzz...
exit status 194 - normal, user selected 'restart later'
Using native override for following DLLs: mscoree
Executing wine regedit /S C:\windows\Temp\override-dll.reg
Executing touch /home/wine/.wine/dosdevices/c:/windows/dotnet48.installed.workaround
Removing intermediate container 4cb188f283b4
 ---> 529ff8a8839f
Step 19/21 : ENV HOME=/home/wine WINEPREFIX=/home/wine/.wine WINEARCH=win32 PATH="/home/wine/bin:$PATH" WINEDEBUG=-all
 ---> Running in 120093779e7a
Removing intermediate container 120093779e7a
 ---> 5fe812b6cf01
Step 20/21 : RUN mkdir $WINEPREFIX/drive_c/temp
 ---> Running in eebf38f15e3a
Removing intermediate container eebf38f15e3a
 ---> 6becde5ab19e
Step 21/21 : CMD ["/bin/sh"]
 ---> Running in 1961ba288d31
Removing intermediate container 1961ba288d31
 ---> a17a0b0a1277
Successfully built a17a0b0a1277
Successfully tagged excel-wine:latest
```
```sh
docker images $IMAGE
```
```text
REPOSITORY          TAG                 IMAGE ID            CREATED             SIZE
excel-wine          latest              607e5e1b674b        21 seconds ago      1.9GB
```
```sh
NAME=excel-wine
IMAGE=excel-wine
docker run --rm -it --name $NAME -w /tmp $IMAGE sh
```
```sh
pushd program/access/Program/bin/Debug
cp ~/data/*.accdb  .
for F in $(ls -1 *.dll *.exe *.accdb  *.xlsm); do docker cp $F $NAME:/tmp; done
popd
pushd program/excel/Program/bin/Debug
cp ~/data/*xlsm  .
for F in $(ls -1 *.dll *.exe *.accdb  *.xlsm); do docker cp $F $NAME:/tmp; done

```
in container
```sh
wine ExcelVBAInspect.exe -inputfile=sample.xlsm  -extract=Modules
```
```text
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

    'list of sheet names headings should start from cells(1,1) of first sheet 
...truncated
    
Attribute VB_Name = "Sheet1"
Attribute VB_Base = "0{00020820-0000-0000-C000-000000000046}"
Attribute VB_GlobalNameSpace = False
Attribute VB_Creatable = False
Attribute VB_PredeclaredId = True
Attribute VB_Exposed = True
Attribute VB_TemplateDerived = False
Attribute VB_Customizable = True
Query: ~sq_dzzz510_Gas_Line_Pulls_rpt~sq_dsrp001_Organization_Logo_srp
SELECT LOGO_TB.*
FROM [LOGO_TB]
WHERE (((LOGO_TB.ORGN_LOGO_ID)=1));
Query: ~sq_dzzz510_Gas_Line_Pulls_rpt~sq_dsrp002_Organization_Logo_srp
SELECT LOGO_TB.*
FROM [LOGO_TB]
WHERE (((LOGO_TB.ORGN_LOGO_ID)=2));
...truncated
```

* repeat with Access

### Using Prebuilt
```sh
export IMAGE=chambm/wine-dotnet:wine7-net4.8-x64
docker pull $IMAGE
```
```sh
export NAME=wine7-net4.8
docker run -it --rm --name $NAME $IMAGE sh
```
```sh
export NAME=wine7-net4.8
for F in $(ls -1 *.dll *.exe *.accdb  *.xlsm); do docker cp $F $NAME:/tmp; done
```

```sh
cd /tmp
wine ExcelVBAInspect.exe -inputfile=sample.xlsm -extract=Modules
```

```text
024:err:environ:run_wineboot boot event wait timed out
004c:err:winediag:nodrv_CreateWindow Application tried to create a window, but no driver could be loaded.
004c:err:winediag:nodrv_CreateWindow Make sure that your X server is running and that $DISPLAY is set correctly.
004c:err:systray:initialize_systray Could not create tray window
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

...tuncated

```
> NOTE: image size:
```sh
docker images $IMAGE
```
```text
REPOSITORY           TAG                 IMAGE ID            CREATED             SIZE
chambm/wine-dotnet   wine7-net4.8-x64    15349f2730a0        4 years ago         4.99GB
```
### Cleanup

```sh
docker container prune -f
docker image prune -f
docker image rm $IMAGE
```
### See Also

  * [Wine HQ -.NET Framework](https://appdb.winehq.org/objectManager.php?sClass=version&iId=41505)

----


### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
