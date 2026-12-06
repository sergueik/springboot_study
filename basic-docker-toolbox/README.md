### Info

this directory contains example for one of [late available](https://github.com/boot2docker/boot2docker/releases) __Docker Toolbox__ releases (__0.16.1__, build `cce350d`).

Since circa 2016 the Docker tagged deprecated and released the __Docker Toolbox__ project [source](https://github.com/docker-archive/toolbox)
to make it easier for developers who work on Mac and Windows to get started using __Docker__. The details of how the project is actually build are in [Dockerfile.windows](source/Dockerfile.windows)
and `components/cli/scripts/build/windows` from repository
[docker/docker-ce](https://github.com/docker/docker-ce) (also tagged deprecated in 2023). The [script](https://github.com/docker-archive/docker-ce/commit/fa3049db0864a9c3ae3ee0cf447a9fdcac2015b0#diff-bfa98b6cb60a23b8de433f140347999b064bae375fd868c2f47c16fe7b1c29e3) in question being a basic go command
```sh
export CC=x86_64-w64-mingw32-gcc
export CGO_ENABLED=1
export GOOS=windows
export GOARCH=amd64

# Override TARGET
export TARGET="build/docker-windows-amd64"

# TODO: -tags pkcs11
go build -o "${TARGET}" --ldflags "${LDFLAGS}" "${SOURCE}"
```
was deleted from repository in [f2562cd0f](https://github.com/docker-archive/docker-ce/commit/f2562cd0f41c53935e99f4e73687a1d089843f7f)

### Notes

if seeing the communication error
```text
//./pipe/docker_engine: The system cannot find the file specified
```

apply the [resolution from forums.docker.com](https://forums.docker.com/t/docker-on-windows-fails-with-pipe-docker-engine-the-system-cannot-find-the-file-specified/28479/4)

* query the environment

```sh
docker-machine env default
```

```sh
export DOCKER_TLS_VERIFY="1"
export DOCKER_HOST="tcp://192.168.99.100:2376"
export DOCKER_CERT_PATH="C:\Users\Serguei\.docker\machine\machines\default"
export DOCKER_MACHINE_NAME="default"
export COMPOSE_CONVERT_WINDOWS_PATHS="true"
```
(the ip address of docker machine will vary
 * convert to equivalent Windows environment setting commands:

```cmd
set DOCKER_TLS_VERIFY=1
set DOCKER_HOST=tcp://192.168.99.100:2376
set DOCKER_CERT_PATH=%USERPROFILE%\.docker\machine\machines\default
set DOCKER_MACHINE_NAME=default
set COMPOSE_CONVERT_WINDOWS_PATHS=true
```
run in the clean command shell
```cmd
@FOR /f "tokens=*" %i IN ('echo commands.txt') DO @%i
```


followed by the command from the original `Docker Quickstart Terminal` desktop shortcut

```cmd
"C:\Program Files\Git\bin\bash.exe" --login -i "C:\Program Files\Docker Toolbox\start.sh"
```
Alternatively make these system environment settings permanent via Windows __Control Panel__. The __Docker Toolbox__ installer apparently does not manage to do that on some machines.

### Challenge with Upgrade Docker compose to Certain 2.x Versions

Note: From the end of June 2023 Compose V1, is about to not be supported, and the last archive build of Docker ToolBox comes with Docker-compose version `1.24.1`

To upgrade via curl, need to use Windows account with write permission for `Program Files` directories.

First in git bash that is launched by __Docker Toolbox__

```sh
cd /c/Program Files/Docker Toolbox
cd $TEMP
VERSION=2.14.0
curl -skLo docker-compose.exe https://github.com/docker/compose/releases/download/v$VERSION/docker-compose-windows-x86_64.exe
```
one can try later releases e.g. `VERSION=2.21.0`
verify
```sh
./docker-compose.exe --version
```
```text
Docker Compose version v2.14.0
```
second, in elevated CMD prompt
```cmd
copy /y %TEMP%\docker-compose.exe "c:\Program Files\Docker Toolbox"
```
NOTE the directory path

finally start a new __Docker Toolbox__ bash shell. Verify version of the `docker-compose` in the `PATH`:
```sh
docker-compose --version
```
or
```sh
docker-compose.exe version
```
```text
Docker Compose version v2.14.0
```
navigate to project directory and run a basic `docker-compose.yml`:
```sh
docker-compose up --build
```
it will show the normal console output
```txt
[+] Building 0.5s (12/12) FINISHED
 => [internal] load build definition from Dockerfile                       0.0s
 => => transferring dockerfile: 32B                                        0.0s
 => [internal] load .dockerignore                                          0.0s
 => => transferring context: 2B                                            0.0s
 => [internal] load metadata for docker.io/library/python:3.8.2-alpine     0.5s
 => [1/7] FROM docker.io/library/python:3.8.2-alpine@sha256:745fac134e7ea  0.0s
 => [internal] load build context                                          0.0s
 => => transferring context: 63B                                           0.0s
 => CACHED [2/7] WORKDIR /app                                              0.0s
 => CACHED [3/7] RUN apk add curl                                          0.0s
 => CACHED [4/7] RUN pip install --upgrade pip                             0.0s
 => CACHED [5/7] COPY ./requirements.txt ./                                0.0s
 => CACHED [6/7] RUN pip install -r requirements.txt                       0.0s
 => CACHED [7/7] COPY app.py ./                                            0.0s
 => exporting to image                                                     0.0s
 => => exporting layers                                                    0.0s
 => => writing image sha256:50c117d81a2cc68b121ec050edb7081533ed10a49f7b2  0.0s
 => => naming to docker.io/library/basic-docker-toolbox-app                0.0s
[+] Running 1/1
 - Container app  Created                                                  0.0s
Attaching to app
app  |  * Serving Flask app 'app' (lazy loading)
app  |  * Environment: production
app  |    WARNING: This is a development server. Do not use it in a production deployment.
app  |    Use a production WSGI server instead.
app  |  * Debug mode: off
app  | WARNING: This is a development server. Do not use it in a production deployment. Use a production WSGI server instead.
app  |  * Running on all addresses (0.0.0.0)
app  |  * Running on http://127.0.0.1:5000
app  |  * Running on http://172.18.0.2:5000
app  | Press CTRL+C to quit
app  | 127.0.0.1 - - [23/Apr/2023 22:02:51] "GET / HTTP/1.1" 200 -
app  | 127.0.0.1 - - [23/Apr/2023 22:03:01] "GET / HTTP/1.1" 200 -
app  | 127.0.0.1 - - [23/Apr/2023 22:03:11] "GET / HTTP/1.1" 200 -
```

NOTE: on some mashines setting the envionment `TERM=cygwin` nor `TERM=xterm` nor `TERM=xterm-256color` does not fix the colors (console ASCII escape sequence doesn't clear window content and [is "displaying strange characters" instead](https://stackoverflow.com/questions/35387667/git-bash-is-displaying-strange-characters-on-windows-7)):

```sh
docker-compose up --build
```
```text
?[1A?[1B?[0G?[?25l[+] Building 0.0s (0/0)
?[?25h?[1A?[0G?[?25l[+] Building 0.0s (0/0)
?[?25h?[1A?[0G?[?25l[+] Building 0.0s (0/0)
?[?25h?[1A?[0G?[?25l[+] Building 0.0s (0/0)
?[?25h?[1A?[0G?[?25l[+] Building 0.0s (0/0)
?[?25h?[1A?[0G?[?25l[+] Building 0.0s (0/0)
?[?25h?[1A?[0G?[?25l[+] Building 0.0s (0/0)
?[?25h?[1A?[0G?[?25l[+] Building 0.0s (0/2)

 => [internal] load build definition from Dockerfile                       0.0s
 => => transferring dockerfile: 30B                                        0.0s
 => [internal] load .dockerignore                                          0.0s
?[36m => => transferring context: 2B
0.0s
?[0m?[?25h?[1A?[1A?[1A?[1A?[1A?[0G?[?25l[+] Building 0.2s (11/12)
?[36m => [internal] load build definition from Dockerfile
0.1s
?[0m?[36m => => transferring dockerfile: 32B
    0.0s
?[0m?[36m => [internal] load .dockerignore
    0.1s
?[0m?[36m => => transferring context: 2B
    0.0s
?[0m?[36m => [internal] load metadata for docker.io/library/python:3.8.2-alpine
    0.0s
?[0m?[36m => [1/7] FROM docker.io/library/python:3.8.2-alpine
    0.0s
...
```

the workaround is to start __Docker Toolbox__ from the __Git Bash__:
```sh
/c/Program\ Files/Docker\ Toolbox/start.sh
```
this will fix the termcap
```sh
docker-compose up --build
```
it will show the normal console output
```txt
#1 [internal] load build definition from Dockerfile
#1 transferring dockerfile: 281B 0.0s done
#1 DONE 0.0s

#2 [internal] load .dockerignore
#2 transferring context: 2B 0.0s done
#2 DONE 0.1s

#3 [internal] load metadata for docker.io/library/python:3.8.2-alpine
#3 DONE 0.0s

#4 [internal] load build context
#4 transferring context: 457B 0.0s done
#4 DONE 0.0s

#5 [1/7] FROM docker.io/library/python:3.8.2-alpine
#5 resolve docker.io/library/python:3.8.2-alpine done
#5 ...

#6 [2/7] WORKDIR /app
#6 DONE 0.0s

#7 [3/7] RUN apk add curl
#7 0.513 fetch http://dl-cdn.alpinelinux.org/alpine/v3.11/main/x86_64/APKINDEX.tar.gz
#7 1.222 fetch http://dl-cdn.alpinelinux.org/alpine/v3.11/community/x86_64/APKINDEX.tar.gz
#7 1.814 (1/3) Installing nghttp2-libs (1.40.0-r1)
#7 1.845 (2/3) Installing libcurl (7.79.1-r0)
#7 1.901 (3/3) Installing curl (7.79.1-r0)
#7 1.942 Executing busybox-1.31.1-r9.trigger
#7 1.963 OK: 12 MiB in 37 packages
#7 DONE 2.1s

#8 [4/7] RUN pip install --upgrade pip
#8 7.156 Collecting pip
#8 7.385   Downloading pip-23.1.2-py3-none-any.whl (2.1 MB)
#8 8.685 Installing collected packages: pip
#8 8.687   Attempting uninstall: pip
#8 8.691     Found existing installation: pip 20.1
#8 9.355     Uninstalling pip-20.1:
#8 10.22       Successfully uninstalled pip-20.1
#8 16.97 Successfully installed pip-23.1.2
#8 DONE 18.0s

#9 [5/7] COPY ./requirements.txt ./
#9 DONE 0.0s

#5 [1/7] FROM docker.io/library/python:3.8.2-alpine
#5 ...

#10 [6/7] RUN pip install -r requirements.txt
#10 2.915 Collecting Flask==2.0.3 (from -r requirements.txt (line 1))
#10 3.129   Downloading Flask-2.0.3-py3-none-any.whl (95 kB)
#10 3.223      ???????????????????????????????????????? 95.6/95.6 kB 1.3 MB/s eta 0:00:00
#10 3.475 Collecting Werkzeug>=2.0 (from Flask==2.0.3->-r requirements.txt (line 1))
#10 3.522   Downloading Werkzeug-2.3.3-py3-none-any.whl (242 kB)
#10 3.574      ??????????????????????????????????????? 242.3/242.3 kB 7.3 MB/s eta 0:00:00
#10 3.706 Collecting Jinja2>=3.0 (from Flask==2.0.3->-r requirements.txt (line 1))
#10 3.765   Downloading Jinja2-3.1.2-py3-none-any.whl (133 kB)
#10 3.800      ??????????????????????????????????????? 133.1/133.1 kB 8.1 MB/s eta 0:00:00
#10 3.891 Collecting itsdangerous>=2.0 (from Flask==2.0.3->-r requirements.txt (line 1))
#10 3.934   Downloading itsdangerous-2.1.2-py3-none-any.whl (15 kB)
#10 4.089 Collecting click>=7.1.2 (from Flask==2.0.3->-r requirements.txt (line 1))
#10 4.136   Downloading click-8.1.3-py3-none-any.whl (96 kB)
#10 4.162      ???????????????????????????????????????? 96.6/96.6 kB 7.8 MB/s eta 0:00:00
#10 4.492 Collecting MarkupSafe>=2.0 (from Jinja2>=3.0->Flask==2.0.3->-r requirements.txt (line 1))
#10 4.534   Downloading MarkupSafe-2.1.2-cp38-cp38-musllinux_1_1_x86_64.whl (29 kB)
#10 4.808 Installing collected packages: MarkupSafe, itsdangerous, click, Werkzeug, Jinja2, Flask
#10 6.603 Successfully installed Flask-2.0.3 Jinja2-3.1.2 MarkupSafe-2.1.2 Werkzeug-2.3.3 click-8.1.3 itsdangerous-2.1.2
#10 6.606 WARNING: Running pip as the 'root' user can result in broken permissions and conflicting behaviour with the system package manager. It is recommended to use a virtual environment instead: https://pip.pypa.io/warnings/venv
#10 DONE 7.0s

#5 [1/7] FROM docker.io/library/python:3.8.2-alpine
#5 ...

#11 [7/7] COPY app.py ./
#11 DONE 0.1s

#12 exporting to image
#12 exporting layers
#12 exporting layers 1.8s done
#12 writing image sha256:0410b0d21901344292779c0c9e06f518628867287e10a6e769ae4a8ab14fb4ed done
#12 naming to docker.io/library/basic-docker-toolbox-app done
#12 DONE 1.8s

#5 [1/7] FROM docker.io/library/python:3.8.2-alpine
Network basic-docker-toolbox_default  Creating
Network basic-docker-toolbox_default  Created
Container app  Creating
Container app  Created
Attaching to app
app  |  * Serving Flask app 'app' (lazy loading)
app  |  * Environment: production
app  |    WARNING: This is a development server. Do not use it in a production deployment.
app  |    Use a production WSGI server instead.
app  |  * Debug mode: off
app  | WARNING: This is a development server. Do not use it in a production deployment. Use a production WSGI server instead.
app  |  * Running on all addresses (0.0.0.0)
app  |  * Running on http://127.0.0.1:5000
app  |  * Running on http://172.20.0.2:5000
app  | Press CTRL+C to quit

```

in separate console, run
```sh
docker-compose ps
```

it will show sucess
```text
NAME                COMMAND                SERVICE             STATUS              PORTS
app                 "python /app/app.py"   app                 running (healthy)   0.0.0.0:5000->5000/tcp
```

* verify
```sh
curl -s $(docker-machine ip):5000/hello/docker-toolbox
```
```text
Hello docker-toolbox!
```
and the docker console will show flask log
```sh
docker-compose logs app
```
```text
app  | 127.0.0.1 - - [23/Apr/2023 22:04:42] "GET / HTTP/1.1" 200 -
app  | 192.168.99.1 - - [20/Apr/2023 22:34:02] "GET /hello/docker-toolbox HTTP/1.1" 200 -
```

the connection to docker machine will takes place over __Virtual Box__ __Host-Only Ethernet Adapter__ with IP Address `192.168.99.1` and net mask `255.255.255.0`



NOTE: certain versions of Docker-Compose, e.g.
```
Docker Compose version v2.17.3
```
will throw exception in runtime:

```sh
docker-compose up --build
```

```text
panic: interface conversion: *windowsconsole.ansiWriter is not console.File: missing method Close

goroutine 1 [running]:
github.com/docker/compose/v2/pkg/progress.NewWriter({0x22f8180, 0xc0002b40a0}, {
0x22dbca0?, 0xc000453020})
        github.com/docker/compose/v2/pkg/progress/writer.go:115 +0xc9 github.com/docker/compose/v2/pkg/progress.RunWithStatus({0x22f8180, 0xc0002b40a0 }, 0xc00060e460, {0x22dbca0, 0xc000453020})
	        github.com/docker/compose/v2/pkg/progress/writer.go:71 +0xa5 github.com/docker/compose/v2/pkg/progress.Run({0x22f8180, 0xc0002b40a0}, 0xc00042ff00, {0x22dbca0, 0xc000453020})
		        github.com/docker/compose/v2/pkg/progress/writer.go:62 +0x85
			github.com/docker/compose/v2/pkg/compose.(*composeService).Up(0xc000069160, {0x22f8180, 0xc0002b40a0}, 0xc0003b7760, {{{0xc00007ceb0, 0x0, 0x1}, 0x0, 0x0, {0x1fd57a8, ...}, ...}, ...})
			        github.com/docker/compose/v2/pkg/compose/up.go:34 +0x172
				github.com/docker/compose/v2/pkg/api.(*ServiceProxy).Up(0xc00038e1e0, {0x22f8180, 0xc0002b40a0}, 0x0?, {{{0xc00007ceb0, 0x0, 0x1}, 0x0, 0x0, {0x1fd57a8, ...}, .
				..}, ...})
				        github.com/docker/compose/v2/pkg/api/proxy.go:181 +0x14a
					github.com/docker/compose/v2/cmd/compose.runUp({0x22f8180?, 0xc0002b40a0}, {0x2bb13a98, 0xc0000f2500}, {0x230f310, _}, {0x1, 0x0, {0x1fd4070, 0x7}, ...}, ...) github.com/docker/compose/v2/cmd/compose/up.go:196 +0x89d github.com/docker/compose/v2/cmd/compose.upCommand.func2({0x22f8180, 0xc0002b40a0}, 0xc0003b7760, {0xc00007ceb0, 0x0, 0x1}) github.com/docker/compose/v2/cmd/compose/up.go:89 +0x1e5
							github.com/docker/compose/v2/cmd/compose.(*ProjectOptions).WithServices.func1({0x22f8180, 0xc0002b40a0}, {0xc00007ceb0, 0x0, 0x1}) github.com/docker/compose/v2/cmd/compose/compose.go:127 +0xd7 github.com/docker/compose/v2/cmd/compose.Adapt.func1({0x22f8180?, 0xc0002b40a0?}
								, 0x2?, {0xc00007ceb0?, 0x1?, 0x0?})
								        github.com/docker/compose/v2/cmd/compose/compose.go:92 +0x36 github.com/docker/compose/v2/cmd/compose.AdaptCmd.func1(0xc0001af800, {0xc00007ceb0, 0x0, 0x1})
									        github.com/docker/compose/v2/cmd/compose/compose.go:71 +0x21c
										github.com/spf13/cobra.(*Command).execute(0xc0001af800, {0xc000398a40, 0x1, 0x1}
) github.com/spf13/cobra@v1.7.0/command.go:940 +0x862
```

one will have to restore the original version of `docker-compose.exe`

### Directory Bind Mounts

 * examine the __VM Configuration__:

```powershell
[xml]$config = [xml] (get-content -path "${env:USERPROFILE}\.docker\machine\machines\default\default\default.vbox")
$config.VirtualBox.Machine.Hardware.SharedFolders.SharedFolder | format-list name,histPath
```
```text
name      : c/Users
hostPath  : \\?\c:\Users
```
* examine the mount
```sh
docker-machine ssh
```
```text
   ( '>')
  /) TC (\   Core is distributed with ABSOLUTELY NO WARRANTY.
 (/-_--_-\)           www.tinycorelinux.net
```
```sh
df
```
```text
Filesystem           1K-blocks      Used Available Use% Mounted on
tmpfs                   908136    281424    626712  31% /
tmpfs                   504516         0    504516   0% /dev/shm
/dev/sda1             18714000    719944  17004928   4% /mnt/sda1
cgroup                  504516         0    504516   0% /sys/fs/cgroup
/c/Users             997872636 832537280 165335356  83% /c/Users
/dev/sda1             18714000    719944  17004928   4% /mnt/sda1/var/lib/docker
```
```sh
exit
```
```text
logout
exit status 127
```
```sh
DIR %USERPROFILE%\ /ad
```
```text
 Volume in drive C is Windows-SSD
 Volume Serial Number is 3C37-0A74

 Directory of C:\Users\kouzm

06/01/2026  02:37 PM    <DIR>          .
11/16/2025  02:19 PM    <DIR>          ..
02/13/2025  08:21 PM    <DIR>          AppData
02/13/2025  08:19 PM    <JUNCTION>     Application Data [C:\Users\kouzm\AppData\Roaming]
02/13/2025  08:22 PM    <DIR>          Contacts
02/13/2025  08:19 PM    <JUNCTION>     Cookies [C:\Users\kouzm\AppData\Local\Microsoft\Windows\INetCookies]
04/06/2026  10:12 PM    <DIR>          Desktop
08/30/2025  12:36 AM    <DIR>          Documents
05/30/2026  11:31 PM    <DIR>          Downloads
02/13/2025  08:22 PM    <DIR>          Favorites
02/13/2025  08:22 PM    <DIR>          Links
02/13/2025  08:19 PM    <JUNCTION>     Local Settings [C:\Users\kouzm\AppData\Local]
02/13/2025  08:22 PM    <DIR>          Music
02/13/2025  08:19 PM    <JUNCTION>     My Documents [C:\Users\kouzm\Documents]
02/13/2025  08:19 PM    <JUNCTION>     NetHood [C:\Users\kouzm\AppData\Roaming\Microsoft\Windows\Network Shortcuts]
05/10/2025  04:19 AM    <DIR>          OneDrive
05/18/2025  10:14 PM    <DIR>          PCAppStore
02/13/2025  08:19 PM    <JUNCTION>     PrintHood [C:\Users\kouzm\AppData\Roaming\Microsoft\Windows\Printer Shortcuts]
02/13/2025  08:19 PM    <JUNCTION>     Recent [C:\Users\kouzm\AppData\Roaming\Microsoft\Windows\Recent]
02/13/2025  08:22 PM    <DIR>          Saved Games
02/13/2025  08:22 PM    <DIR>          Searches
02/13/2025  08:19 PM    <JUNCTION>     SendTo [C:\Users\kouzm\AppData\Roaming\Microsoft\Windows\SendTo]
02/13/2025  08:19 PM    <JUNCTION>     Start Menu [C:\Users\kouzm\AppData\Roaming\Microsoft\Windows\Start Menu]
02/13/2025  08:19 PM    <JUNCTION>     Templates [C:\Users\kouzm\AppData\Roaming\Microsoft\Windows\Templates]
12/19/2025  08:14 PM    <DIR>          Videos
05/25/2026  05:47 PM    <DIR>          VirtualBox VMs

```
avoid using  `<JUNCTION>` in volume bind arguments

```sh
docker pull alpine:3.9.5
```
```sh
docker run --rm -it -v /c/Users/$USERNAME/Documents:/tmp/documents alpine:3.9.5 sh
```
```sh
ls /tmp/documents/
Audacity                 My Music                 My Videos
My Pictures
```
```sh
exit
```

#### Junction vs Symbolic Link

For local NTFS directories one should prefer a junction:
```cmd
mklink.exe /J %USERPROFILE%\workspace %CD%
```
instead of:
```
mklink.exe /D %USERPROFILE%\workspace %CD%
```
because:

Junctions work on older Windows versions.
Running the command  does not require special symlink privileges.


To avoid using the same link name for multiple projects one can

```cmd
for %_ in ("%CD%") do @rd /q "%USERPROFILE%\%~nx_" && mklink.exe /J "%USERPROFILE%\%~nx_" "%_"
```
the first working and final correct version of the command is below (both look a little heavy):

```
for %_ in ("%CD%") do @set T="%USERPROFILE%\%~nx_" && if exist %T% (rd /q %T% ) else (echo.) && cmd.exe /c MKLINK /J %T% %_
```
```text
Junction created for C:\Users\kouzm\basic-docker-toolbox <<===>> c:\developer\sergueik\springboot_study\basic-docker-toolbox
```
```cmd
dir C:\Users\kouzm | findstr basic-docker-toolbox
```
```text
06/02/2026  03:04 PM    <JUNCTION>     basic-docker-toolbox [c:\developer\sergueik\springboot_study\basic-docker-toolbox]
```
> NOTE:

Omitting `cmd` and accidentally typing `mklink.exe` causes it cese to work:

```cmd
for %_ in ("%CD%") do @set T="%USERPROFILE%\%~nx_" && if exist %T% (rd /q %T% ) else (echo.) && echo mklink.exe /J %T% %_
```
```text
mklink.exe /J "C:\Users\kouzm\basic-docker-toolbox"  "C:\Users\kouzm\AppData\Local\Temp"
```
```text
```

compare:

```cmd
md %TEMP%\a
md %TEMP%\b
rd %TEMP%\b

mklink.exe /J %TEMP%\b %TEMP%\a
```
```text
Junction created for C:\Users\kouzm\AppData\Local\Temp\b <<===>> C:\Users\kouzm\AppData\Local\Temp\a
```

```cmd
for %_ in ("%CD%") do @set T="%USERPROFILE%\%~nx_" && (rd /q %T%  || echo .) &&  cmd.exe /c MKLINK /J %T% %_
```
Compare to much more complex scenario with WSL2:

What often surprises Linux and virtualization veterans is that when you open:

\\wsl$\Ubuntu\tmp

in Explorer, you're not looking at a simple shared folder in the VirtualBox sense.

There is a fairly elaborate stack involved:
```
Explorer
  -> Windows SMB client
      -> special \\wsl$ provider
          -> WSL service
              -> Hyper-V VM
                  -> Linux VFS
                      -> ext4.vhdx
```
Depending on the operation, a file copy may also lead to:

* Windows Defender scanning
* Windows Search indexing
* Explorer thumbnail generation
* Alternate stream handling
* File metadata translation
* Permission mapping
* Case-sensitivity translation
* Inotify ↔ Windows notification translation


#### SCP

In the corporate controlled domain, if application is using WSL2 and the WSL instance binds to an IPv6 address, there are several ways to use `scp`. The easiest depends on whether you're connecting from Windows to __WSL__ on host or from another machine to __WSL__.

##### First: Is SSH running inside WSL?

Inside WSL:
```sh
ps -ef | grep sshd
```
or
```sh
sudo service ssh status
```
or
```sh
sudo ss -tlnp | grep :22
```
If `sshd` is not running, start it:
```sh
sudo service ssh start
```
or
```sh
sudo systemctl start ssh
```
on newer WSL configurations

##### Find the WSL IP

Inside WSL:
```sh
ip addr
```
or
```sh
hostname -I
```
You may see something like:
```text
172.27.150.88
```
or an IPv6 address such as:
```text
fd12:3456:789a::1234
```


##### SCP using IPv6

IPv6 addresses must be enclosed in brackets:
```sh
scp myfile.txt user@[fd12:3456:789a::1234]:/tmp/
```
and:
```
scp user@[fd12:3456:789a::1234]:/tmp/myfile.txt .
```
##### From Git Bash on Windows

Git Bash's __OpenSSH__ client generally supports __IPv6__:
```sh
scp file.txt user@[fd12:3456:789a::1234]:/tmp/
```
If the shell interprets brackets oddly, quote the remote target:
```sh
scp file.txt 'user@[fd12:3456:789a::1234]:/tmp/'
```

##### Easiest: Use localhost

Many modern __WSL2__ configurations automatically forward ports from Windows to WSL.

Test:
```sh
ssh user@localhost
```
If that works, then:
```sh
scp file.txt user@localhost:/tmp/
```
and:
```sh
scp user@localhost:/tmp/file.txt .
```
This is usually much easier than dealing with changing WSL IP addresses.


### Reconfigure Docker Toolbox
* this will not achieve
```powershell
$RAMSize = 1024
$filepath = "${env:USERPROFILE}\.docker\machine\machines\default\default\default.vbox"
[xml]$config = [xml] (get-content -path $filepath )
# NOTE:
# <Memory RAMSize="4096"/>
#  Cannot set "RAMSize" because only strings can be used as values to set XmlNode properties
$config.VirtualBox.Machine.Hardware.Memory.RAMSize = ( "{0}" -f $RAMSize )
$config.Save($filepath)

```
> NOTE: it is not enough to restart the machine:
```sh
docker-machine restart
```
```sh
docker-machine ssh
```

```sh
free
```
```text
              total        used        free      shared  buff/cache   available
Mem:        4039632       70072     3666632      281428      302928     3644556
Swap:       1948692
```
one probably has to stop machine, reconfigure then start machine
the command
```powershell
& 'C:\Program Files\Oracle\VirtualBox\VBoxSVC.exe' /ReregServer
```
does not help
```text
---------------------------
Usage
---------------------------
Options:

/RegServer:	register COM out-of-proc server
/UnregServer:	unregister COM out-of-proc server
/ReregServer:	unregister and register COM server
no options:	run the server
---------------------------
OK
---------------------------

```
```powershell
docker-machine stop default
& 'C:\Program Files\Oracle\VirtualBox\VBoxManage.exe' modifyvm default --memory 1024
docker-machine start default
```
```powershell
& 'C:\Program Files\Oracle\VirtualBox\VBoxManage.exe' showvminfo default | findstr Memory
```

Reason: there are multiple actors:

* docker-machine
* VBoxManage
* VBoxSVC
* VirtualBox GUI

all touching the same VM definition. Therefore editing the generated ".vbox" file directly
loses to the management layer that owns it.

### Copying the Docker Machine VM across development hosts

* to prevent error
```text
VBoxManage.exe: error: UUID {96bd555c-9e20-4708-90ea-b74423272f1e} of the medium
 'C:\Users\Serguei\.docker\machine\machines\default\disk.vmdk' does not match the value {a3f97130-676f-4ecd-834d-6e5e50144432} stored in the media registry (
'C:\Users\Serguei\.VirtualBox\VirtualBox.xml')
VBoxManage.exe: error: Details: code E_FAIL (0x80004005), component MediumWrap,interface IMedium
```
and similar errors
update the `default` machine through VirtualBox UI and
update user home directory path in
`CertDir` , `CaCertPath`, `CaPrivateKeyPath`, `SSHKeyPath`, `StorePath`, `ServerKeyPath`, and other setings in
`%USERPROFILE%\.docker\machine\machines\default\config.json`:

```JSON
{
  "ConfigVersion": 3,	
  "Driver": {
    "IPAddress": "192.168.99.100",
    "MachineName": "default",
    "SSHUser": "docker",
    "SSHPort": 50868,
    "SSHKeyPath": "C:\\Users\\Serguei\\.docker\\machine\\machines\\default\\id_rsa",
    "StorePath": "C:\\Users\\Serguei\\.docker\\machine",
    "SwarmMaster": false,
    "SwarmHost": "tcp://0.0.0.0:3376",
    "SwarmDiscovery": "",
    "VBoxManager": {},
    "HostInterfaces": {},
    "CPU": 1,
    "Memory": 1024,
    "DiskSize": 20000,
    "NatNicType": "82540EM",
    "Boot2DockerURL": "",
    "Boot2DockerImportVM": "",
    "HostDNSResolver": false,
    "HostOnlyCIDR": "192.168.99.1/24",
    "HostOnlyNicType": "82540EM",
    "HostOnlyPromiscMode": "deny",
    "UIType": "headless",
    "HostOnlyNoDHCP": false,
    "NoShare": false,
    "DNSProxy": true,
    "NoVTXCheck": false,
    "ShareFolder": ""
  },
  "DriverName": "virtualbox",
  "HostOptions": {
    "Driver": "",
    "Memory": 0,
    "Disk": 0,
    "EngineOptions": {
      "ArbitraryFlags": [],
      "Dns": null,
      "GraphDir": "",
      "Env": [],
      "Ipv6": false,
      "InsecureRegistry": [],
      "Labels": [],
      "LogLevel": "",
      "StorageDriver": "",
      "SelinuxEnabled": false,
      "TlsVerify": true,
      "RegistryMirror": [],
      "InstallURL": "https://get.docker.com"
    },
    "SwarmOptions": {
      "IsSwarm": false,
      "Address": "",
      "Discovery": "",
      "Agent": false,
      "Master": false,
      "Host": "tcp://0.0.0.0:3376",
      "Image": "swarm:latest",
      "Strategy": "spread",
      "Heartbeat": 0,
      "Overcommit": 0,
      "ArbitraryFlags": [],
      "ArbitraryJoinFlags": [],
      "Env": null,
      "IsExperimental": false
    },
    "AuthOptions": {
      "CertDir": "C:\\Users\\Serguei\\.docker\\machine\\certs",
      "CaCertPath": "C:\\Users\\Serguei\\.docker\\machine\\certs\\ca.pem",
      "CaPrivateKeyPath": "C:\\Users\\Serguei\\.docker\\machine\\certs\\ca-key.pem",
      "CaCertRemotePath": "",
      "ServerCertPath": "C:\\Users\\Serguei\\.docker\\machine\\machines\\default\\server.pem",
      "ServerKeyPath": "C:\\Users\\Serguei\\.docker\\machine\\machines\\default\\server-key.pem",
      "ClientKeyPath": "C:\\Users\\Serguei\\.docker\\machine\\certs\\key.pem",
      "ServerCertRemotePath": "",
      "ServerKeyRemotePath": "",
      "ClientCertPath": "C:\\Users\\Serguei\\.docker\\machine\\certs\\cert.pem",

      "ServerCertSANs": [],
      "StorePath": "C:\\Users\\Serguei\\.docker\\machine\\machines\\default"
    }
  },
  "Name": "default"
}

```
### Terminal Toolbar Launcher


|name| value |
|----|-------|
| Target| `"C:\Program Files\Git\bin\bash.exe" --login -i "C:\Program Files\Docker Toolbox\start.sh"` |
| Start in | `"C:\Program Files\Docker Toolbox"`|
| Icon | `%SystemDrive%\Program Files\Docker Toolbox/docker-quickstart-terminal.ico` |
| Target Type| Application |
| Target Location | `bin` |
| Name| __Docker Quickstart Terminal__ |
| Location| `"C:\Users\%USERNAME%\AppData\Roaming\Microsoft\Internet Explorer\Quick Launch\User Pinned\TaskBar"`|
| File Type|Shortcut (`.lnk`)|

to construct the shortcut paste

in powershell console (no `script execution policy`  safety feature in Windows that control the conditions under which PowerShell loads configuration files and runs scripts is needed)



```powershell
$o = new-object -ComObject WScript.Shell
$name = 'Docker Quickstart Terminal'
$filename = ('{0}.lnk' -f $name)
new-item -path $filename -itemtype file -erroraction silentlycontinue
$destination = (resolve-path -path $filename).path

$s = $o.CreateShortcut($Destination)
$s.TargetPath = "C:\Program Files\Git\bin\bash.exe"
$s.Arguments = '--login -i "C:\Program Files\Docker Toolbox\start.sh"'
$s.IconLocation = '%SystemDrive%\Program Files\Docker Toolbox/docker-quickstart-terminal.ico'
$s.Save()
```

> NOTE: Windows 11 is very advanced: it __blocks__ *direct* dragging or pinning if the shortcut points to a folder, website, or non-executable file
one way to finish the action is __Shift-F10__ and __Pin to Taskbar__

![Capture Classic Context Menu](screenshots/capture-legacy-context-menu.png)

To Make the classic menu the default, there is a registry workaround. It is per-user and reversible.

```cmd
reg.exe add "HKCU\Software\Classes\CLSID\{86ca1aa0-34aa-4e8b-a509-50c905bae2a2}\InprocServer32" /f /ve
```

restart Explorer:
```cmd
taskkill.exe /f /im explorer.exe
start explorer.exe
```
To undo:
```cmd
reg.exe delete "HKCU\Software\Classes\CLSID\{86ca1aa0-34aa-4e8b-a509-50c905bae2a2}" /f
```

> NOTE: This is an undocumented workaround, and recent Windows 11 builds have made it unreliable.

The relevant `Shell.Application` COM objects are:

  - `Shell.Application`
  - `Shell.Namespace()`
  - `Folder`
  - `FolderItem`
  - `FolderItem.Verbs()`


The interesting part is that __Pin To Taskbar__ is *not* a documented `Shell.Application` method.
It is a shell verb, where available, rather than a expicit method such as `PinToTaskbar()`.

### See Also

  * fork of __Docker Toolbox__ maintained (with custom location of the [boot2docker.iso](https://github.com/kaosagnt/boot2docker-xfs-ng)). the windows installer can be downloaded from release assets directory [Toolbox2docker-29.9.2.exe](https://github.com/kaosagnt/toolbox2docker/releases/tag/29.9.2)
  * [about](https://learn.microsoft.com/en-us/powershell/module/microsoft.powershell.core/about/about_execution_policies?view=powershell-5.1)
the PowerShell execution policies that safety feature in Windows that control the conditions under which PowerShell loads configuration files *and* runs scripts

---
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
