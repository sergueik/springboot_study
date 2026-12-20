### Background

Microsoft reusing an existing Windows technology for a rather different purpose is justified.

The important distinction is that \\wsl$ and \\wsl.localhost are not ordinary SMB shares, even though they look like UNC network paths.

WSL exposes Linux filesystems to Windows through a special filesystem integration mechanism. The Windows side presents this through the UNC namespace, with WSL services providing access to the Linux distribution.

Consequently, the Windows error messages can be quite misleading:
- \\wsl$ is the older, established WSL UNC namespace.
- \\wsl.localhost is the newer namespace, introduced to provide a more explicit local-host designation.
- Neither should be interpreted as an ordinary network share requiring a conventional SMB username and password.
The CMD message about an invalid user or password is particularly amusing in this context: it suggests that some part of Windows' network-path handling is interpreting the request through a mechanism designed for network authentication.

PowerShell's path not found is a different failure presentation. It doesn't necessarily mean that the underlying WSL filesystem is unavailable.

There is an even more interesting implementation detail. Microsoft's WSL source documentation explains the mechanism:
- A special redirector driver, p9rdr.sys, registers both \\wsl$ and \\wsl.localhost.
- It calls wslservice.exe to enumerate distributions.
- For a particular distribution, it communicates through COM with the WSL service to start the distribution and connect to its Plan 9 filesystem server. 
  GitHub+1
So your intuition about technology reuse is slightly off in an interesting way: this isn't simply SMB being repurposed. Microsoft implemented a dedicated filesystem redirector that deliberately presents itself through a familiar Windows UNC interface.

That is a much more interesting architectural compromise.
### Usage
```powershell
. .\copy_file.ps1
```
```
copying 1 files
Preparing to copy file: "C:\developer\sergueik\w\WSLSessionManager\bin\Debug\WSL Session Manager.exe"
copying file: "C:\developer\sergueik\w\WSLSessionManager\bin\Debug\WSL Session Manager.exe"
.
verifying 1 files
Check the WSL Session Manager.exe
& C:\WINDOWS\system32\wsl.exe -d Alpine --cd /tmp --exec ls -1 "WSL Session Manager.exe" 2>&1
Confirmed: WSL Session Manager.exe
WSL Session Manager.exe
```

```powershell
. .\copy_file.ps1 -rename
```
```text
rename on collisions
True


    Directory: \\wsl$\Alpine\tmp


Mode                 LastWriteTime         Length Name
----                 -------------         ------ ----
------          9/5/2026   7:11 AM         260608 WSL Session Manager -
                                                  Copy.exe
------          9/5/2026   7:11 AM         260608 WSL Session Manager.exe
------          9/5/2026   7:11 AM         260608 WSL Session Manager - Copy
                                                  (2).exe
copying 1 files
Preparing to copy file: "C:\developer\sergueik\w\WSLSessionManager\bin\Debug\WSL Session Manager.exe"
copying file: "C:\developer\sergueik\w\WSLSessionManager\bin\Debug\WSL Session Manager.exe"
.
verifying 1 files
Check the WSL Session Manager.exe
Check the WSL Session Manager.exe
& C:\WINDOWS\system32\wsl.exe -d Alpine --exec find /tmp -name "WSL Session Manager*.\exe" -print 2>&1
Confirmed: WSL Session Manager*.\exe
/tmp/WSL Session Manager - Copy.exe
/tmp/WSL Session Manager.exe
/tmp/WSL Session Manager - Copy (2).exe



```
