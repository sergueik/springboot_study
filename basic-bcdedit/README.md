
### Info

How to recover from Windows Update #
```
VT-x is not available (VERR_VMX_NO_VMX).
```
```
Raw-mode is unavailable courtesy of Hyper-V. (VERR_SUPDRV_NO_RAW_MODE_HYPER_V_ROOT)
```
```cmd
bcdedit /enum {current}
```
```text
Windows Boot Loader
-------------------
identifier              {current}
device                  partition=C:
path                    \WINDOWS\system32\winload.efi
description             Windows 11
locale                  en-US
inherit                 {bootloadersettings}
recoverysequence        {4fcee508-ea82-11ef-9f99-fe90fdefdf31}
displaymessageoverride  Recovery
recoveryenabled         Yes
isolatedcontext         Yes
allowedinmemorysettings 0x15000075
osdevice                partition=C:
systemroot              \WINDOWS
resumeobject            {4fcee506-ea82-11ef-9f99-fe90fdefdf31}
nx                      OptIn
bootmenupolicy          Standard
hypervisorlaunchtype    Off
```
run from elevated CMD  shell:

```cmd
bcdedit /set hypervisorlaunchtype auto
```
```cmd
bcdedit /enum {current}
```
```text
windows Boot Loader
-------------------
identifier              {current}
device                  partition=C:
path                    \WINDOWS\system32\winload.efi
description             Windows 11
locale                  en-US
inherit                 {bootloadersettings}
recoverysequence        {4fcee508-ea82-11ef-9f99-fe90fdefdf31}
displaymessageoverride  Recovery
recoveryenabled         Yes
isolatedcontext         Yes
allowedinmemorysettings 0x15000075
osdevice                partition=C:
systemroot              \WINDOWS
resumeobject            {4fcee506-ea82-11ef-9f99-fe90fdefdf31}
nx                      OptIn
bootmenupolicy          Standard
hypervisorlaunchtype    Auto
```
```powershell
Get-CimInstance -ClassName Win32_DeviceGuard -Namespace root\Microsoft\Windows\DeviceGuard | select-object -property  VirtualizationBasedSecurityStatus, SecurityServicesConfigured,  SecurityServicesRunning |Format-List
```
```text



VirtualizationBasedSecurityStatus : 2
SecurityServicesConfigured        : {0}
SecurityServicesRunning           : {0}
```

```cmd
bcdedit /set hypervisorlaunchtype off
```
Then reboot.
msinfo - the text in form is selectable:

examine:
```text
Virtualization-based security	Running
Virtualization-based security Required Security Properties	Base Virtualization Support

Virtualization-based security Available Security Properties	Base Virtualization Support, Secure Boot, DMA Protection, Secure Memory Overwrite, SMM Security Mitigations 1.0, Mode Based Execution Control, APIC Virtualization
Virtualization-based security Services Configured	
Virtualization-based security Services Running	

```

```powershell 
Get-ComputerInfo | Select-Object WindowsProductName, WindowsVersion, OsBuildNumber
```

```text
WindowsProductName WindowsVersion OsBuildNumber
------------------ -------------- -------------
Windows 10 Pro     2009           26200
```

```cmd
reg query "HKLM\SYSTEM\CurrentControlSet\Control\DeviceGuard" /s
```
```text
HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard
    CachedDrtmAuthIndex    REG_DWORD    0x0
    RequireMicrosoftSignedBootChain    REG_DWORD    0x1
    WasEnabledBy    REG_DWORD    0x1
    EnableVirtualizationBasedSecurity    REG_DWORD    0x1
    HyperVVirtualizationBasedSecurityOptout    REG_DWORD    0x0

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios\CredentialGuard
    Enabled    REG_DWORD    0x0

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios\KernelShadowStacks

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios\KeyGuard

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios\KeyGuard\Status
    IsSecureKernelRunning    REG_DWORD    0x1
    EncryptionKeyAvailable    REG_DWORD    0x1
    EncryptionKeyPersistent    REG_DWORD    0x1
    SecretsMode    REG_DWORD    0x1
    IsTestConfig    REG_DWORD    0x0
    KeyGuardEnabled    REG_DWORD    0x1
    CredGuardEnabled    REG_DWORD    0x0
    LsaIsoLaunchAttempted    REG_DWORD    0x1
    LsaIsoLaunchError    REG_DWORD    0x0
    ExecSystemProcessesError    REG_DWORD    0x0

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\VelocityScenarios
    LastCheckedFileTime2    REG_QWORD    0x1dd77a5e7bdccc6
    VbsCompatIssues    REG_DWORD    0x40

```

```cmd
reg query "HKLM\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios" /s

```
```text

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios\CredentialGuard
    Enabled    REG_DWORD    0x0

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios\KernelShadowStacks

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios\KeyGuard

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard\Scenarios\KeyGuard\Status
    IsSecureKernelRunning    REG_DWORD    0x1
    EncryptionKeyAvailable    REG_DWORD    0x1
    EncryptionKeyPersistent    REG_DWORD    0x1
    SecretsMode    REG_DWORD    0x1
    IsTestConfig    REG_DWORD    0x0
    KeyGuardEnabled    REG_DWORD    0x1
    CredGuardEnabled    REG_DWORD    0x0
    LsaIsoLaunchAttempted    REG_DWORD    0x1
    LsaIsoLaunchError    REG_DWORD    0x0
    ExecSystemProcessesError    REG_DWORD    0x0
```


```powershell
Get-CimInstance Win32_ComputerSystem |  Select-Object HypervisorPresent
```
```text
HypervisorPresent
-----------------
             True
```




```powershell
reg query "HKLM\SOFTWARE\Policies\Microsoft\Windows\DeviceGuard" /s
```
```text
ERROR: The system was unable to find the specified registry key or value.
```
```
reg.exe export "HKLM\SYSTEM\CurrentControlSet\Control\DeviceGuard" "%USERPROFILE%\Desktop\DeviceGuard.reg"
```

```cmd
reg.exe add "HKLM\SYSTEM\CurrentControlSet\Control\DeviceGuard" /v EnableVirtualizationBasedSecurity /t REG_DWORD /d 0 /f
```



wull shudown power down

```cmd
bcdedit /enum {current}
```
```text

Windows Boot Loader
-------------------
identifier              {current}
device                  partition=C:
path                    \WINDOWS\system32\winload.efi
description             Windows 11
locale                  en-US
inherit                 {bootloadersettings}
recoverysequence        {4fcee508-ea82-11ef-9f99-fe90fdefdf31}
displaymessageoverride  Recovery
recoveryenabled         Yes
isolatedcontext         Yes
allowedinmemorysettings 0x15000075
osdevice                partition=C:
systemroot              \WINDOWS
resumeobject            {4fcee506-ea82-11ef-9f99-fe90fdefdf31}
nx                      OptIn
bootmenupolicy          Standard
hypervisorlaunchtype    Off
```
```powershell
(Get-CimInstance Win32_ComputerSystem).HypervisorPresent
```
```text
True
```
```cmd
bcdedit /set vsmlaunchtype off
bcdedit /set hypervisorlaunchtype off
shutdown /s /t 0
```
after reboot
```cmd
bcdedit /enum {current}
```
```text
Windows Boot Loader
-------------------
identifier              {current}
device                  partition=C:
path                    \WINDOWS\system32\winload.efi
description             Windows 11
locale                  en-US
inherit                 {bootloadersettings}
recoverysequence        {4fcee508-ea82-11ef-9f99-fe90fdefdf31}
displaymessageoverride  Recovery
recoveryenabled         Yes
isolatedcontext         Yes
allowedinmemorysettings 0x15000075
osdevice                partition=C:
systemroot              \WINDOWS
resumeobject            {4fcee506-ea82-11ef-9f99-fe90fdefdf31}
nx                      OptIn
bootmenupolicy          Standard
vsmlaunchtype           Off
```

```powershell
(Get-CimInstance Win32_ComputerSystem).HypervisorPresent
```
```text
False
```
```
Get-WinEvent -FilterHashtable @{LogName='Microsoft-Windows-WindowsUpdateClient/Operational'; StartTime -gt (Get-Date).AddDays(-45)} | Where-Object {$_.Id -in 19,20,21} | Select-Object TimeCreated,Id,Message | Format-List
```
```cmd
wevtutil gl Microsoft-Windows-WindowsUpdateClient/Operational
```
```
name: Microsoft-Windows-WindowsUpdateClient/Operational
enabled: true
type: Operational
owningPublisher: Microsoft-Windows-WindowsUpdateClient
isolation: System
channelAccess: O:BAG:SYD:(A;;0xf0007;;;SY)(A;;0x7;;;BA)(A;;0x3;;;BO)(A;;0x5;;;SO)(A;;0x1;;;IU)(A;;0x3;;;SU)(A;;0x1;;;S-1-5-3)(A;;0x2;;;S-1-5-33)(A;;0x1;;;S-1-5-32-573)
logging:
  logFileName: %SystemRoot%\System32\Winevt\Logs\Microsoft-Windows-WindowsUpdateClient%4Operational.evtx
  retention: false
  autoBackup: false
  maxSize: 1052672
publishing:
```

```cmd
wevtutil qe Microsoft-Windows-WindowsUpdateClient/Operational /q:"*[System[(EventID=19)]]" /rd:true /c:50 /f:text
```
nothing is printed

```cmd
wevtutil qe Microsoft-Windows-WindowsUpdateClient/Operational /q:"*[System[(EventID=19 or EventID=20 or EventID=21)]]" /rd:true /c:100 /f:text
```
nothing is printed


```cmd
wevtutil.exe qe Setup /rd:true /c:100 /f:text
```
```text
Event[0]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:48:22.5410000Z
  Event ID: 2
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
Package KB5127694 was successfully changed to the Installed state.

Event[1]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:48:22.5410000Z
  Event ID: 2
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
Package KB5121794 was successfully changed to the Installed state.

Event[2]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:47:36.8410000Z
  Event ID: 4
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
A reboot is necessary before package KB5127694 can be changed to the Installed state.

Event[3]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:47:36.8410000Z
  Event ID: 4
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
A reboot is necessary before package KB5121794 can be changed to the Installed state.

Event[4]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:31:26.5150000Z
  Event ID: 1
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
Initiating changes for package KB5127694. Current state is Staged. Target state is Installed. Client id: UpdateAgentLCU.

Event[5]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:31:26.5150000Z
  Event ID: 1
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
Initiating changes for package KB5121794. Current state is Staged. Target state is Installed. Client id: UpdateAgentLCU.

Event[6]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:31:17.8280000Z
  Event ID: 2
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
Package KB5127694 was successfully changed to the Staged state.

Event[7]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:31:17.8280000Z
  Event ID: 2
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
Package KB5121794 was successfully changed to the Staged state.

Event[8]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:30:15.4840000Z
  Event ID: 1
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
Initiating changes for package KB5127694. Current state is Absent. Target state is Staged. Client id: UpdateAgentLCU.

Event[9]
  Log Name: Setup
  Source: Microsoft-Windows-Servicing
  Date: 2026-12-04T14:30:15.4840000Z
  Event ID: 1
  Task: N/A
  Level: Information
  Opcode: Info
  Keyword: N/A
  User: S-1-5-18
  User Name: NT AUTHORITY\SYSTEM
  Computer: sergueik23
  Description:
Initiating changes for package KB5121794. Current state is Absent. Target state is Staged. Client id: UpdateAgentLCU.
```

```cmd
wevtutil qe System /q:"*[System[Provider[@Name='Microsoft-Windows-Servicing']]]" /rd:true /c:100 /f:text
```
nothing is printed


Prime suspect
KB5121794 — Windows 11 26H2 Enablement Package

Feature update from Windows 11 24H2/25H2 to 26H2.

This is not an ordinary cumulative update. It is Microsoft's small activation package that switches on the 26H2 feature set. It requires a restart. 
Microsoft Support

Microsoft KB5121794 documentation

Less likely culprit
KB5127694 — .NET Framework security update

October 2026 cumulative security update for .NET Framework 3.5 and 4.8.1 on Windows 11 26H2.

This updates the .NET Framework, not the Hyper-V configuration. 
Microsoft Support

Microsoft KB5127694 documentation 

```cmd
reg.exe query "HKLM\SOFTWARE\Microsoft\Windows NT\CurrentVersion" /v DisplayVersion
```
```text
HKEY_LOCAL_MACHINE\SOFTWARE\Microsoft\Windows NT\CurrentVersion
    DisplayVersion    REG_SZ    26H2
    
```

```cmd
dism.exe /online /get-packages /format:table | findstr /i "5121794 5127694"
```
```text
Package_for_KB5121794~31bf3856ad364e35~amd64~~26100.9544.1.2 | Installed  | Update | 12/4/2026 7:48 PM
```

- that was matching the day of observed Hyper-V issue

```cmd
reg.exe query "HKLM\SYSTEM\CurrentControlSet\Control\DeviceGuard" /v EnableVirtualizationBasedSecurity
```
```text

HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\DeviceGuard
    EnableVirtualizationBasedSecurity    REG_DWORD    0x0
    
```
```powershell
bcdedit "/enum" "{current}"
```
```text
Windows Boot Loader
-------------------
identifier              {current}
device                  partition=C:
path                    \WINDOWS\system32\winload.efi
description             Windows 11
locale                  en-US
inherit                 {bootloadersettings}
recoverysequence        {4fcee508-ea82-11ef-9f99-fe90fdefdf31}
displaymessageoverride  Recovery
recoveryenabled         Yes
isolatedcontext         Yes
allowedinmemorysettings 0x15000075
osdevice                partition=C:
systemroot              \WINDOWS
resumeobject            {4fcee506-ea82-11ef-9f99-fe90fdefdf31}
nx                      OptIn
bootmenupolicy          Standard
vsmlaunchtype           Off

```
> NOTE: quotes needed for Powershell assumping the script block
```powershell
bcdedit /enum {current}
```
```
Invalid command line switch: /encodedCommand
Run "bcdedit /?" for command line assistance.
The parameter is incorrect.
```