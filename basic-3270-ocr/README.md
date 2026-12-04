### Usage
```cmd
pushd java
mvn package
java -jar target\example.teller-screen.jar -screenfile ..\input\example.txt -outputfile ..\images\console1.png
popd
```
```text
Wrote ..\images\console1.png
```
![3270 Console](images/console1.png)


```cmd
pushd csharp/windows-forms
cd Program/bin/Debug
.\teller_screen.exe -screenfile=..\..\..\..\..\input\example.txt -outputfile=..\..\..\..\..\images\console2.png
popd
```
```text
Wrote "..\..\..\..\..\images\console2.png"
```

```cmd
pushd csharp/windows-forms
cd Program/bin/Debug
.\teller_screen.exe -screenfile=..\..\..\..\..\input\example.txt -font -outputfile=..\..\..\..\..\images\console10.png
popd
```
```text
Wrote "..\..\..\..\..\images\console2.png"
```

![3270 Console](images/console2.png)

```
python teller_screen.py --screenfile ..\input\example.txt --outputfile ..\images\console3.png
```
```text
Wrote ..\images\console3.png
```

![3270 Console](images/console3.png)


```sh
BASE_URL='https://github.com/ryanoasis/nerd-fonts'
curl -skLo ~/Downloads/3270NerdFontMono-Regular.ttf "$BASE_URL/raw/refs/heads/master/patched-fonts/3270/3270NerdFontMono-Regular.ttf"
```
switch to Windows console (elevated)
```cmd
set FILENAME=3270NerdFontMono-Regular.ttf
copy /y "%USERPROFILE%\Downloads\%FILENAME%" "C:\Windows\Fonts\"
set FONT_NAME=3270 Nerd Font Mono
reg.exe add "HKLM\SOFTWARE\Microsoft\Windows NT\CurrentVersion\Fonts" /v "%FONT_NAME% (TrueType)" /t REG_SZ /d "%FILENAME%" /f
```
```cmd
pushd csharp\windows-forms\Program\bin\Debug
.\teller_screen.exe -screenfile=..\..\..\..\..\input\example.txt -outputfile=..\..\..\..\..\images\console4.png -font=c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf -debug=true
```
```text
Using font c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf
Using: default background
Wrote "..\..\..\..\..\images\console4.png"
```
```cmd
.\teller_screen.exe -screenfile=..\..\..\..\..\input\example.txt -outputfile=..\..\..\..\..\images\console8.png -font=c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf -debug=true -background=..\..\..\..\..\images\capture-app.png --top 250
```
```text
Using font "c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf"
Using: custom background: ..\..\..\..\..\images\capture-app.png
Wrote "..\..\..\..\..\images\console8.png"
```
![Terminal Screen wirh border](images/console8.png)

```sh
./scan_screenshot.sh images/console8.png "-shave 0x200 -fuzz 10% -trim +repage "
```
![Terminal Screen wirh border](images/prepared.png)

```text
LOREM: IPSUM: bel

DOLOR: AMET

ADIPISCING: ELIT: -
s .

EILUSMOD: TEMPOR: [2
```
> NOTE: the text that is printed  to console is used to generate a fake TN3270 Tesminal window.

#### OCR
```sh
docker pull minidocks/imagemagick
docker pull jitesoft/tesseract-ocr
```

> NOTE not using "$HOME" - it may easily be pointing to __SMB__ drive
```
export WORKDIR=/c/Users/$USERNAME/Documents/images
mkdir -p $WORKDIR
```
```
cp images/console1.png  $WORKDIR/input.png

docker run --rm -v "$WORKDIR:/work:Z" minidocks/imagemagick magick /work/input.png $OPTIONS_STRING /work/prepared.png
```
```
ls $WORKDIR/prepared.png
/c/Users/kouzm/Documents/images/prepared.png
```
```
docker run --rm -v "$WORKDIR:/work:Z" jitesoft/tesseract-ocr /work/prepared.png /work/result
```
```text
libgomp: Thread creation failed: Operation not permitted
ObjectCache(0x7fc48fe10300)::~ObjectCache(): WARNING! LEAK! object 0x561019774230 still has count 1 (id /usr/local/share/tessdata/eng.traineddatalstm-punc-dawg)
ObjectCache(0x7fc48fe10300)::~ObjectCache(): WARNING! LEAK! object 0x5610198b2040 still has count 1 (id /usr/local/share/tessdata/eng.traineddatalstm-word-dawg)
ObjectCache(0x7fc48fe10300)::~ObjectCache(): WARNING! LEAK! object 0x5610198b1fd0 still has count 1 (id /usr/local/share/tessdata/eng.traineddatalstm-number-dawg)
```

pick the older less aggressive release
```sh
docker pull jitesoft/tesseract-ocr:5.4.1-alpine
```

```sh
docker run --rm -v "$WORKDIR:/work:Z" jitesoft/tesseract-ocr:5.4.1-alpine /work/prepared.png /work/result
```

```text
Error loading shared library libtiff.so.5: No such file or directory (needed by /usr/local/lib/libleptonica.so.6)
Error loading shared library libwebpmux.so.3: No such file or directory (needed by /usr/local/lib/libleptonica.so.6)
Error relocating /usr/local/lib/libleptonica.so.6: TIFFPrintDirectory: symbol not found
...
```

pick the yet older release
```sh
docker pull jitesoft/tesseract-ocr:5.3.3-alpine
```

```sh
docker run --rm -v "$WORKDIR:/work:Z" jitesoft/tesseract-ocr:5.4.1-alpine /work/prepared.png /work/result
cat "$WORKDIR/result.txt"
```
```text
Estimating resolution as 173
```

```
ADIPISCING:
SED:

LABORE:

DOLORE:

PF1=HELP PF2=SPLIT PF3=
PF=!

PF7=UP PF8=DOWN

MOCK L&F

IPSUM: ______
AMET:
CONSECTETUR: ________
ELIT:
TEMPOR: ~______
UT: Li
ET: ~
MAGNA

END PF4=RETURN PFS=RFIND PFO=RCHANGE
SWAP PF1IQ=LEFT PF11=RIGHT PF12=RETRIEVE
```

### Comparison

The same sample screen was drawn by Java, .Net and Python using three (actually, 4) different rendering libraries
The OCR results are shown below

```sh
./scan_screenshot.sh  images/console1.png
```
![3270 Console](images/console1.png)

```text
Estimating resolution as 173
```
```text
OCK L&F

ADIPISCING: ELIT:

SED: 2 DO Le
EIUSMOD: ~______ TEMPOR: ~______

INCIDIDUNT: _________ UT: Li

LABORE: ~_______ ET: ~

DOLORE: MAGNA

PF1=HELP PF2=SPLIT PF3=END PF4=RETURN PF5S=RFIND PFO=RCHANGE
PF7=UP. PF8=DOWN PF9=SWAP PFIO=LEFT PF11=RIGHT PF12=RETRIEVE

Java
```


```sh
./scan_screenshot.sh  images/console2.png
```
![3270 Console](images/console2.png)

```text
USER ID

NGE
TRIEVE
```
> NOTE: the original image is stamped with : `.net` but it was not recognized by OCR
```sh
./scan_screenshot.sh  images/console3.png
```
![3270 Console](images/console3.png)
```text
Estimating resolution as 185
```
```
MOCK L&F
LOREM:
DOLOR:
AMET ====>

INCIDIDUNT:
LABORE:
DOLORE:

BESEHBLP BEZ=SPLIT BEA=EN
Bere o 0 BeBSIAN | Se¥=Ka

Python
```
```
cat input/example.txt
```
```text
                         MOCK L&F

LOREM:  ___________                         IPSUM: _____________

DOLOR:  __________                 AMET:  _____________

AMET ====> _____________                 CONSECTETUR: _________

ADIPISCING: __________      ELIT: __________
SED: _________                              DO: _______________

EIUSMOD: _____________       TEMPOR: _____________

INCIDIDUNT: _________                     UT: _________

LABORE: _____________        ET: _____________

DOLORE: _________          MAGNA: _____________

PF1=HELP  PF2=SPLIT  PF3=END  PF4=RETURN  PF5=RFIND  PF6=RCHANGE
PF7=UP    PF8=DOWN   PF9=SWAP  PF10=LEFT  PF11=RIGHT  PF12=RETRIEVE

```
### Troubleshooting

The `jitesoft/tesseract-ocr:latest` image failed in __Docker Toolbox__ with:

```text
libgomp: Thread creation failed: Operation not permitted
```

An older `:jessie` image was tried next, based on the assumption that an older Debian-based image might not yet exhibit 
the aggressive threading/runtime behavior. But it was - that did not resolve the problem.

Next, `:5.4.1-alpine` was tried, but it failed because of incompatible or missing `TIFF/WebP` runtime libraries required by `Leptonica`.

Finally, the `:5.3.3-alpine` worked and successfully produced the __OCR__ output.
### Following Steps

__ImageMagick__: *Where is the interesting rectangle?*
__Tesseract__: *What characters are inside it?*
__ML/ranking__: *Which preprocessing variant gives the best result?*


### Troubleshooting
```text
Using font C:\Users\kouzm\Downloads
Exception :System.Runtime.InteropServices.ExternalException (0x80004005): A generic error occurred in GDI+.
   at System.Drawing.Text.PrivateF  ontCollection.AddFontFile(String filename)
   at Program.TellerScreen.Main() TellerScreen.cs:line 94
```

```cmd
del c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf
.\teller_screen.exe -screenfile=..\..\..\..\..\input\example.txt -outputfile=..\..\..\..\..\images\console10.png -font=c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf
```
```text
Using font "c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf"
Exception loading "c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf":
System.IO.FileNotFoundException: Font file does not exist: 
c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf
File name: 'c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf'
   at Program.TellerScreen.Main() in c:\developer\sergueik\springboot_study\basic-3270-ocr\csharp\windows-forms\Program\TellerScreen.cs:line 101
Using: default background
```
```cmd
.\teller_screen.exe -screenfile=..\..\..\..\..\input\example.txt -outputfile=..\..\..\..\..\images\console10.png -font=c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf
```
```text
Font file does not exist: "c:\Users\kouzm\Downloads\3270NerdFontMono-Regular.ttf" - using default font
Wrote "..\..\..\..\..\images\console10.png"
```

> NOTE: the nuget error observed on some developer machines:
```text
"C:\Program Files\SharpDevelop\5.1\AddIns\Misc\PackageManagement\NuGet.exe" restore C:\developer\sergueik\springboot_study\basic-3270-ocr\csharp\xwt\teller_screen.sln
Unable to find version '0.2.251' of package 'Xwt'.
Unable to find version '0.2.251' of package 'Xwt.Gtk'.
Unable to find version '0.2.251' of package 'Xwt.Gtk.Windows'.
Exited with code: 1
```
on other:
```text
"C:\Program Files\SharpDevelop\5.1\AddIns\Misc\PackageManagement\NuGet.exe" restore C:\developer\sergueik\springboot_study\basic-3270-ocr\csharp\xwt\teller_screen.sln
Installing 'Xwt.Gtk 0.2.251'.
Installing 'Xwt 0.2.251'.
Installing 'Xwt.Gtk.Windows 0.2.251'.
Successfully installed 'Xwt.Gtk.Windows 0.2.251'.
Successfully installed 'Xwt 0.2.251'.
Successfully installed 'Xwt.Gtk 0.2.251'.
Exited with code: 0

```

# RPA and Mainframe / 3270 Integration

## The short answer

Classic RPA products such as **UiPath** and **Blue Prism** are **not limited to interacting with a mainframe by driving a visible Windows 3270 emulator window**.

They can use other integration mechanisms.

However, an important distinction is:

> **Avoiding the visible emulator is not the same thing as bypassing the 3270 application interface.**

UiPath, for example, can establish a **direct TN3270 connection** itself, without a separately installed terminal emulator. It can also communicate with an existing emulator through interfaces such as **EHLLAPI**.

Blue Prism similarly supports mainframe integration through **HLLAPI/EHLLAPI** and emulator-specific interfaces.

---

## 1. The simplest mental model

A traditional setup might look like:

```text
RPA
 |
 v
Windows 3270 Emulator
 |
 | TN3270
 v
Mainframe
```

Here the RPA is effectively controlling the emulator.

The emulator displays the familiar green-screen / 3270 application and provides the connection to the mainframe.

But this is not the only architecture.

---

## 2. UiPath: direct terminal connection

UiPath has a **Terminal Activities** capability.

One option is a **Direct Connection** provider.

In that arrangement:

```text
UiPath Robot
     |
     | TN3270
     v
Mainframe
```

There does not have to be a separate Windows 3270 emulator application running visibly on the desktop.

UiPath provides the terminal-emulation/session layer itself.

This is significant because it means that:

> "RPA requires a human-style 3270 emulator window"

is not technically true.

The RPA can establish the terminal session directly.

---

## 3. UiPath: communicating with an existing emulator

UiPath can also work with existing terminal-emulation products through interfaces such as **EHLLAPI**.

**EHLLAPI** means **Enhanced High-Level Language Application Programming Interface**.

The original IBM concept is generally referred to as **HLLAPI**, or **High-Level Language Application Programming Interface**.

These APIs allow an external program to communicate with a terminal emulator without simply pretending to be a human moving a mouse around the screen.

Conceptually:

```text
UiPath
   |
   | EHLLAPI / emulator API
   v
3270 Emulator
   |
   | TN3270
   v
Mainframe
```

The RPA can therefore ask the emulator for things such as:

* screen contents
* fields
* cursor position
* field attributes
* host responses

and can send terminal operations such as:

* typing into fields
* Enter
* PF keys
* function keys
* other 3270 keyboard operations

This is substantially different from ordinary Windows UI automation.

---

## 4. Blue Prism

Blue Prism has a similar architectural distinction.

Its mainframe integration supports mechanisms including:

* **HLLAPI / EHLLAPI**
* emulator-specific APIs
* COM-based interfaces for some terminal products
* generic HLLAPI support

The exact mechanism depends on the terminal emulator being used.

Conceptually:

```text
             Blue Prism
                 |
       +---------+---------+
       |                   |
   HLLAPI/EHLLAPI     Emulator API
       |                   |
       v                   v
   3270 Emulator      3270 Emulator
       |                   |
       +---------+---------+
                 |
               TN3270
                 |
                 v
             Mainframe
```

So the RPA product does not necessarily need to interact with the emulator by manipulating its Windows controls.

---

## 5. What is TN3270?

**TN3270** is the protocol commonly used to carry IBM 3270 terminal sessions over TCP/IP.

Very roughly:

```text
Windows / RPA
      |
      | TCP/IP
      | TN3270
      v
Mainframe
```

The important point is that TN3270 is a **terminal/session protocol**.

It does not expose the internal COBOL program as an object model.

---

## 6. What HLLAPI / EHLLAPI actually changes

Suppose the mainframe application displays:

```text
CUSTOMER NUMBER: 123456
ACCOUNT STATUS: ACTIVE

PF3 = EXIT
```

With ordinary screen automation, an RPA might essentially be doing:

```text
find the emulator window
find a screen location
click/type
send Enter
read screen
```

With an HLLAPI/EHLLAPI-style interface, the interaction can instead be more like:

```text
connect to terminal session
read presentation-space data
locate/read field
write field
send Enter
wait for host response
read resulting presentation-space data
```

The latter is still **terminal automation**, but it is much less dependent on the physical appearance of the Windows window.

---

## 7. The important architectural boundary

This is the distinction that is easy to miss:

```text
                    RPA
                     |
       +-------------+-------------+
       |                           |
       | terminal API              | direct terminal
       |                           | connection
       v                           v
   3270 emulator             RPA terminal layer
       |                           |
       +-------------+-------------+
                     |
                   TN3270
                     |
                     v
                Mainframe
                     |
              +------+------+
              |             |
            CICS          TSO
              |
          COBOL programs
```

The RPA normally sees the **terminal presentation layer**.

It does not automatically see:

```text
COBOL variable
CICS transaction object
VSAM record
DB2 row
internal application service
```

merely because it has established a 3270 connection.

---

## 8. Therefore: "no emulator" does NOT mean "no 3270"

This is probably the most useful sentence to remember.

There are two different statements:

### A. No visible emulator

```text
RPA
 |
 | TN3270
 v
Mainframe
```

This is possible.

### B. No terminal/presentation interface

```text
RPA
 |
 | native application API
 v
Mainframe application
```

That is a fundamentally different architecture.

The second approach requires an actual application/service interface — for example, a web service, REST API, SOAP service, message interface, transaction gateway, database/service layer, or some other explicitly exposed application interface.

It does not appear automatically merely because the RPA product is implemented using Windows/.NET assemblies.

---

## 9. What about the "plain Windows managed assembly DLLs"?

The fact that an RPA installation contains many Windows PE DLLs — including managed .NET assemblies — does not by itself tell us how the mainframe connection works.

There can be several layers:

```text
RPA .NET assemblies
        |
        +---- RPA terminal implementation
        |
        +---- wrapper around native API
        |
        +---- COM interface
        |
        +---- HLLAPI/EHLLAPI DLL
        |
        +---- emulator
        |
        +---- TN3270
        |
        +---- mainframe
```

A managed .NET assembly may therefore be only the **wrapper/orchestration layer** around a native terminal API.

Conversely, a vendor can implement the terminal protocol itself and eliminate the external emulator.

So inspecting the Windows DLLs is interesting, but the presence of managed assemblies alone does not establish that the RPA is communicating directly with COBOL or CICS.

---

## 10. Why this matters for modernization

There is a useful three-level distinction:

```text
LEVEL 1
Screen automation

RPA
 |
 v
Visible 3270 emulator
 |
 v
Mainframe
```

The RPA behaves much like a very fast virtual user.

---

```text
LEVEL 2
Terminal/API automation

RPA
 |
 | HLLAPI / EHLLAPI / direct TN3270
 v
Terminal session
 |
 v
Mainframe
```

The visible GUI may disappear, and the automation can become considerably more robust.

But it is still fundamentally interacting with the **terminal application interface**.

---

```text
LEVEL 3
Application/service integration

RPA / modern application
 |
 | API / service / message / transaction interface
 v
Application services
 |
 v
Mainframe systems
```

Now the integration is no longer fundamentally dependent on the 3270 presentation layer.

That is a much more meaningful modernization boundary.

---

## 11. Bottom line

So the answer to the original question is:

**Yes.**

UiPath and Blue Prism can interact with mainframe applications in ways other than simply driving a visible 3270 emulator window.

The principal alternatives include:

* direct TN3270 connections
* HLLAPI/EHLLAPI
* emulator-specific APIs
* COM-based emulator interfaces
* other terminal integration mechanisms

But there is an important qualification:

> **These alternatives can remove the Windows GUI/emulator as the automation mechanism without necessarily removing the 3270 terminal/application interface itself.**

For a modernization discussion, I would therefore avoid describing all RPA-to-mainframe integration as "screen scraping."

A more accurate classification is:

```text
Screen scraping
       ↓
Emulator API / HLLAPI
       ↓
Direct TN3270 terminal integration
       ↓
Application/service/API integration
```

These are progressively different integration boundaries.

The last one — an actual application/service interface — is the point at which the discussion changes from **automating the legacy terminal interface** to **integrating with the application itself**.


IBM knows a tremendous number of ways of moving information around. But if what you're asking for is a JDBC/ODBC-style semantic interface hiding behind 3270... that's not one of the things 3270 knows how to do.

When UiPath or Blue Prism says it can integrate with a mainframe, is it merely giving me a better 3270, or does it have an equivalent of SAP RFC that crosses the application boundary?”


---

### See Also

  * [pure Javascript OCR](https://github.com/naptha/tesseract.js)
  * https://github.com/tesseract-ocr/tessdoc/blob/main/Command-Line-Usage.md
  * https://usage.imagemagick.org/crop/#crop
  * https://usage.imagemagick.org/basics/  
  * https://github.com/ImageMagick/ImageMagick/discussions/5867
  * [Amazon Textract](https://aws.amazon.com/textract/)
  * [Azure AI Document Intelligence (formerly known as Azure Form Recognizer)](https://azure.microsoft.com/en-us/products/ai-foundry/tools/document-intelligence)
  * https://learn.microsoft.com/en-us/answers/questions/2169568/azure-document-intelligence-or-form-recognizer-pac
  * [Google Cloud Document AI](https://cloud.google.com/document-ai)
---
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
