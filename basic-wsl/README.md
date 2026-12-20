### Background

Microsoft names the `\\wsl$` (and `\\wsl.localhost` also) network share to read and write Linux files over a virtualized transport in kernel driver
while safely honoring Linux file permissions and metadata

Microsoft reusing an existing Windows technology for a rather different purpose is justified.

The important distinction is that `\\wsl$` and `\\wsl.localhost` are not ordinary SMB shares UNC network paths they look like

WSL exposes Linux filesystems to Windows through a special filesystem integration mechanism. 
The Windows side presents this through the UNC namespace, with [WSL services](https://learn.microsoft.com/en-us/windows/wsl/opensource) providing access to the Linux distribution.

Consequently, the Windows error messages can be quite misleading:
- \\wsl$ is the older, established WSL UNC namespace.
- \\wsl.localhost is the newer namespace, introduced to provide a more explicit local-host designation.
- Neither should be interpreted as an ordinary network share requiring a conventional SMB username and password.


The CMD message about an invalid user or password is particularly amusing in this context:
it suggests that some part of Windows' network-path handling is interpreting the request through a mechanism designed for network authentication.

PowerShell's path not found is a different failure presentation. It doesn't necessarily mean that the underlying WSL filesystem is unavailable.

There is an even more interesting implementation detail. Microsoft's WSL source documentation explains the mechanism:
- A special redirector driver, `p9rdr.sys`, registers both `\\wsl$` and `\\wsl.localhost`. [Plan9 is a Linux process that hosts a plan9 filesystem server for WSL1 and WSL2 distribution](https://wsl.dev/technical-documentation/plan9/)
- It calls `wslservice.exe` to enumerate distributions.
- For a particular distribution, it communicates through COM with the WSL service to start the distribution and connect to its Plan 9 filesystem server. 

### Usage

#### Setup


```cmd
wsl.exe --distribution alpine
```
#### Run 

```powershell
. .\copy_file.ps1
```
```
copying 2 files
copying file: "Utils.dll"
copying file: "WSL Manager.exe"
verifying 2 files
Check the Utils.dll
Check the WSL Manager.exe
& C:\WINDOWS\system32\wsl.exe -d Alpine --cd /tmp --exec ls -1 "Utils.dll" 2>&1
Confirmed: Utils.dll
Utils.dll


    Directory: \\wsl$\Alpine\tmp


Mode                 LastWriteTime         Length Name
----                 -------------         ------ ----
------          9/5/2026   6:07 PM          48640 Utils.dll

& C:\WINDOWS\system32\wsl.exe -d Alpine --cd /tmp --exec ls -1 "WSL Manager.exe" 2>&1
Confirmed: WSL Manager.exe
WSL Manager.exe
------          9/5/2026   6:07 PM          96256 WSL Manager.exe

```
![capture Explorer directory](screenshots/capture-explorer.png)


if the file can exist on destination, a `rename` flag is supported

```powershell
. .\copy_file.ps1 -rename
```
```text
rename on collisions
copying 2 files
copying file: "Utils.dll"
copying file: "WSL Manager.exe"
verifying 2 files
Check the Utils.dll
Check the WSL Manager.exe
& C:\WINDOWS\system32\wsl.exe -d Alpine --exec find /tmp -name "Utils*.\dll" -print 2>&1
Confirmed: Utils*.\dll
/tmp/Utils - Copy.dll
/tmp/Utils.dll
& C:\WINDOWS\system32\wsl.exe -d Alpine --exec find /tmp -name "WSL Manager*.\exe" -print 2>&1
Confirmed: WSL Manager*.\exe
/tmp/WSL Manager.exe
/tmp/WSL Manager - Copy.exe
PS C:\developer\sergueik> . .\copy_file.ps1 -rename
rename on collisions
copying 2 files
copying file: "Utils.dll"
copying file: "WSL Manager.exe"
verifying 2 files
Check the Utils.dll
Check the WSL Manager.exe
& C:\WINDOWS\system32\wsl.exe -d Alpine --exec find /tmp -name "Utils*.dll" -print 2>&1
Confirmed: Utils*.dll
/tmp/Utils - Copy.dll
/tmp/Utils.dll


    Directory: \\wsl$\Alpine\tmp


Mode                 LastWriteTime         Length Name
----                 -------------         ------ ----
------          9/5/2026   6:07 PM          48640 Utils - Copy.dll
------          9/5/2026   6:07 PM          48640 Utils.dll
& C:\WINDOWS\system32\wsl.exe -d Alpine --exec find /tmp -name "WSL Manager*.exe" -print 2>&1
Confirmed: WSL Manager*.exe
/tmp/WSL Manager.exe
/tmp/WSL Manager - Copy.exe
------          9/5/2026   6:07 PM          96256 WSL Manager.exe
------          9/5/2026   6:07 PM          96256 WSL Manager - Copy.exe
```
![capture Explorer directory](screenshots/capture-explorer-rename.png)

#### TearDown

```cmd
wsl.exe --shutdown
```
