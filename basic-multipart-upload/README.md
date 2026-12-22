### Info

Basic POST `multipart-`handler REST server from __Spring Boot File Upload / Download Rest API Example__  [repository](https://github.com/callicoder/spring-boot-file-upload-download-rest-api-example)
which does not use `org.apache.commons.fileuload.servlet.ServletFileUpload`
converted to thymeleaf page
supporting `/uploadFile` and `/uploadMultipleFiles` end points and also the `/downloadFile/{fileName}`
and using a derivattive of __Java File list all files and directories under a folder__ [example](http://www.java2s.com/ref/java/java-file-list-all-files-and-directories-under-a-folder.html)
to mimic the [Java Servlet](https://en.wikipedia.org/wiki/Jakarta_Servlet) to build a dynamic web page server-side.

#### NOTE

Early history in this project was including
static, and JSP landing pages
combined with __Multi-part File Upload via AngularJS__ through `$http.post` and `FormData` object [codeproject article](https://www.codeproject.com/Articles/5292552/AngularJS-FormData-Multi-part-File-Upload) examle code (uploading single file) and the AngularJS [AngularJS Drag-and-Drop File Input Collector Example](https://www.webappers.com/2011/09/28/drag-drop-file-upload-with-html5-javascript/) and __AngularJS File Upload with Progress Bar__ [article](http://www.matlus.com/html5-file-upload-with-progress)

### Usage

![Initial](screenshots/capture-upload.png)

<br/>	

![Selecting Files](screenshots/capture-upload2.png)

<br/>
![After Upload](screenshots/capture-upload3.png)

### More Usage

* launch the server
```sh
mvn spring-boot:run
```

```text
--- spring-boot-maven-plugin:3.1.5:run (default-cli) @ multipart-upload ---
[INFO] Attaching agents: []

  .   ____          _            __ _ _
 /\\ / ___'_ __ _ _(_)_ __  __ _ \ \ \ \
( ( )\___ | '_ | '_| | '_ \/ _` | \ \ \ \
 \\/  ___)| |_)| | | | | || (_| |  ) ) ) )
  '  |____| .__|_| |_|_| |_\__, | / / / /
 =========|_|==============|___/=/_/_/_/
 :: Spring Boot ::                (v3.1.5)

2024-01-18T11:15:45.266-05:00  INFO 2648 --- [           main] example.Application                      : Starting Application using Java 17.0.9 with PID 2648 (/home/sergueik/src/springboot_study/basic-multipart-upload/target/classes started by sergueik in /home/sergueik/src/springboot_study/basic-multipart-upload)
2024-01-18T11:15:45.271-05:00  INFO 2648 --- [           main] example.Application                      : No active profile set, falling back to 1 default profile: "default"
2024-01-18T11:15:46.601-05:00  INFO 2648 --- [           main] o.s.b.w.embedded.tomcat.TomcatWebServer  : Tomcat initialized with port(s): 8080 (http)
2024-01-18T11:15:46.611-05:00  INFO 2648 --- [           main] o.apache.catalina.core.StandardService   : Starting service [Tomcat]
2024-01-18T11:15:46.612-05:00  INFO 2648 --- [           main] o.apache.catalina.core.StandardEngine    : Starting Servlet engine: [Apache Tomcat/10.1.15]
2024-01-18T11:15:46.771-05:00  INFO 2648 --- [           main] o.a.c.c.C.[Tomcat].[localhost].[/]       : Initializing Spring embedded WebApplicationContext
2024-01-18T11:15:46.773-05:00  INFO 2648 --- [           main] w.s.c.ServletWebServerApplicationContext : Root WebApplicationContext: initialization completed in 1416 ms
2024-01-18T11:15:47.073-05:00  INFO 2648 --- [           main] example.service.FileStorageService       : UploadDir: /tmp/upload
2024-01-18T11:15:47.493-05:00  INFO 2648 --- [           main] o.s.b.w.embedded.tomcat.TomcatWebServer  : Tomcat started on port(s): 8080 (http) with context path ''
2024-01-18T11:15:47.507-05:00  INFO 2648 --- [           main] example.Application                      : Started Application in 2.869 seconds (process running for 3.371)
```


testing can be done from Widows or Linux machine
create a *small*  text file `test.txt`:
```sh
echo 'this is a test' > test.txt
```

* test through curl in bash or git bash, in separate console

```sh
curl -X POST http://localhost:8080/uploadFile -F file=@$(pwd)/test.txt
```
it will print to console log

```text
upload file: test.txt
```

```text
{
  "fileName": "test.txt",
  "fileDownloadUri": "http://localhost:8080/downloadFile/test.txt",
  "fileType": "text/plain",
  "size": 15
}

```
get the file back:

```sh
curl -s -X GET http://localhost:8080/downloadFile/test.txt
```

this will print to console
```text
this is a test
```

NOTE: the `downloadFile` method is still using `javax.servlet.http.HttpServletRequest` - removed



* About to Upload Additional Files Linux

![Uploading Additional Files Linux](screenshots/capture-upload4.png)

* Selecting Files Linux

![Selecting Files Linux](screenshots/capture-upload5.png)

* Starting Upload Files

![Starting Upload Files](screenshots/capture-upload6.png)

The application will log details to console:

```text
2024-01-18T11:21:22.489-05:00  INFO 2648 --- [nio-8080-exec-8] e.controller.FileUploadController        : upload 4 files: [test1.txt, test2.txt, test3.txt, test4.txt]
2024-01-18T11:21:22.490-05:00  INFO 2648 --- [nio-8080-exec-8] e.controller.FileUploadController        : upload file: test1.txt
2024-01-18T11:21:22.490-05:00  INFO 2648 --- [nio-8080-exec-8] e.controller.FileUploadController        : upload file: test2.txt
2024-01-18T11:21:22.491-05:00  INFO 2648 --- [nio-8080-exec-8] e.controller.FileUploadController        : upload file: test3.txt
2024-01-18T11:21:22.492-05:00  INFO 2648 --- [nio-8080-exec-8] e.controller.FileUploadController        : upload file: test4.txt
2024-01-18T11:21:22.493-05:00  INFO 2648 --- [nio-8080-exec-4] example.controller.FileUploadController  : Listing: test1.txt test2.txt test3.txt test4.txt


```

* Showing Newly Uploaded Files

![Showing Newly Uploaded Files](screenshots/capture-upload7.png)


* Developer Console

![Debug Information During Files Upload](screenshots/capture-upload-developer-console.png)

### Upload Multiple Files

*  clear upload directory

```sh
rm /tmp/upload/*
```
* create few dummy files
```sh

for i in $(seq 1 1 10) ; do echo "data $i" >  "test${i}.txt"; done
```
* use legacy page with repeated "files" input for multple files

![Mutlple Files](screenshots/capture-legacy-upload-files.png)

After page is  submitted the result is displayed:
```json
[
  {
    "fileName": "1.txt",
    "fileDownloadUri": "http://localhost:8080/downloadFile/1.txt",
    "fileType": "text/plain",
    "size": 7
  },
  {
    "fileName": "2.txt",
    "fileDownloadUri": "http://localhost:8080/downloadFile/2.txt",
    "fileType": "text/plain",
    "size": 7
  },
  {
    "fileName": "3.txt",
    "fileDownloadUri": "http://localhost:8080/downloadFile/3.txt",
    "fileType": "text/plain",
    "size": 7
  },
  {
    "fileName": null,
    "fileDownloadUri": null,
    "fileType": null,
    "size": 0
  }
]
```

* use Angular page to pass multiple file arguments (still work in progress):

![Multiple Files](screenshots/capture-upload-files.png)

the page will show the backend response

![Multiple Files](screenshots/capture-drag-and-drop-upload-files.png)

the console log will show

```text
2023-05-19 20:01:28.789  INFO 9908 --- [nio-8080-exec-2] example.controller.File
UploadController  : upload 3 files: [a.txt, b.txt, c.txt]
2023-05-19 20:01:28.789  INFO 9908 --- [nio-8080-exec-2] example.controller.File
UploadController  : upload file: a.txt
2023-05-19 20:01:28.851  INFO 9908 --- [nio-8080-exec-2] example.controller.File
UploadController  : upload file: b.txt
2023-05-19 20:01:28.851  INFO 9908 --- [nio-8080-exec-2] example.controller.File
UploadController  : upload file: c.txt
```

all files appear in the download directory:
```powershell
dir C:\temp\a.txt,C:\temp\b.txt,C:\temp\c.txt

```
```text

    Directory: C:\temp


Mode                LastWriteTime         Length Name
----                -------------         ------ ----
-a----        5/19/2023   7:56 PM              4 a.txt
-a----        5/19/2023   7:56 PM              4 b.txt
-a----        5/19/2023   7:56 PM              6 c.txt

```

### Usage (Untested)
* optionally test through Powershell / powershell console:
```powershell
. .\client1.ps1 -filepath (resolve-path 'test.txt' -url 'http://localhost:8080/uploadFile'
```
```text
Version             : 1.1
Content             : System.Net.Http.StreamContent
StatusCode          : OK
ReasonPhrase        :
Headers             : {[Date, System.String[]]}
RequestMessage      : Method: POST, RequestUri:
                      'http://localhost:8085/basic/upload', Version: 1.1,
                      Content: System.Net.Http.MultipartFormDataContent,
                      Headers:
                      {
                        Content-Type: multipart/form-data;
                      boundary="39a3ee01-b0f9-4c90-95e7-5d34f45994a8"
                        Content-Length: 189
                      }
IsSuccessStatusCode : True
```
```powershell
. .\client2.ps1 -filepath C:\temp\pstest.txt -url 'http://localhost:8085/basic/upload'
```
```text
Invoke-RestMethod -Uri http://localhost:8085/basic/upload -Method Post -ContentType "multipart/form-data; boundary=`"a1abe753-03af-4116-b5b5-799781773e42`"" -Body --a1abe753-03af-4116-b5b5-799781773e42
Content-Disposition: form-data; name="file"; filename="temp.txt"
Content-Type: application/octet-stream

test data

--1ec7a4ed-92ea-496b-81da-3afda4355c7f--


```


* see in all three cases the backend prints and saves the file:
```text
2021-10-06 21:22:45.676  INFO 9728 --- [           main] example.ExampleApplication               : Started ExampleApplication in 3.965 seconds (JVM running for 15.892)
2021-10-06 21:22:49.905  INFO 9728 --- [nio-8085-exec-1] o.a.c.c.C.[Tomcat].[localhost].[/]       : Initializing Spring FrameworkServlet 'dispatcherServlet'
2021-10-06 21:22:49.908  INFO 9728 --- [nio-8085-exec-1] o.s.web.servlet.DispatcherServlet        : FrameworkServlet 'dispatcherServlet': initialization started
2021-10-06 21:22:49.994  INFO 9728 --- [nio-8085-exec-1] o.s.web.servlet.DispatcherServlet        : FrameworkServlet 'dispatcherServlet': initialization completed in 83 ms


Processing pstest.txt
test data

Processing pstest.txt
test data
Processing temp.txt
test data
```

with only difference is how Powershell client scripts transmit the file.
### Angular JS Version

use (origin detail TBD)
```sh
git checkout 57fb4733594635919d4ac2f115d745ee1d6c3a0e
```
### Optional Dependencies to Pin
```xML
<dependency>
  <groupId>org.thymeleaf</groupId>
  <artifactId>thymeleaf-spring4</artifactId>
  <version>3.0.2.RELEASE</version>
</dependency>
```
for SpringBoot `2.3.4`

and
```XML
<dependency>
  <groupId>org.thymeleaf</groupId>
  <artifactId>thymeleaf-spring5</artifactId>
  <version>3.1.0.RELEASE</version>
</dependency>
```
for SpringBoot `3.1.5`

### Test-Specific Inputs

* with template based upload page (instead of a static one) one can inject inputs that can be set by the backend and provide addirional "test inputs" enabled by page when run in test:

![Initial](screenshots/apture-debug-true.png)

vs.

![Initial](screenshots/apture-debug-false.png)


### NOTE

* massive warnings in the spring boot log:
```text
============================
CONDITIONS EVALUATION REPORT
============================


Positive matches:
-----------------

   AopAutoConfiguration matched:
      - @ConditionalOnProperty (spring.aop.auto=true) matched (OnPropertyCondition)

...

```
*trimmed hundreds of lines*

```text
   WebSocketServletAutoConfiguration.TomcatWebSocketConfiguration#websocketServletWebServerCustomizer matched:
      - @ConditionalOnMissingBean (names: websocketServletWebServerCustomizer; SearchStrategy: all) did not find any beans (OnBeanCondition)


Negative matches:
-----------------

   ActiveMQAutoConfiguration:
      Did not match:
         - @ConditionalOnClass did not find required class 'javax.jms.ConnectionFactory' (OnClassCondition)

   AopAutoConfiguration.AspectJAutoProxyingConfiguration:
      Did not match:
         - @ConditionalOnClass did not find required class 'org.aspectj.weaver.Advice' (OnClassCondition)

   ArtemisAutoConfiguration:
      Did not match:
         - @ConditionalOnClass did not find required class 'javax.jms.ConnectionFactory' (OnClassCondition)

   BatchAutoConfiguration:
      Did not match:
         - @ConditionalOnClass did not find required class 'org.springframework.batch.core.launch.JobLauncher' (OnClassCondition)

```
*trimmed hundreds of lines*

```
Exclusions:
-----------

    None


Unconditional classes:
----------------------

    org.springframework.boot.autoconfigure.context.ConfigurationPropertiesAutoConfiguration
    org.springframework.boot.autoconfigure.context.LifecycleAutoConfiguration
    org.springframework.boot.autoconfigure.context.PropertyPlaceholderAutoConfiguration
    org.springframework.boot.autoconfigure.availability.ApplicationAvailabilityAutoConfiguration
    org.springframework.boot.autoconfigure.info.ProjectInfoAutoConfiguration
```

#### Additional Form and Query Fields

```powershell
. .\client6.ps1 -url http://localhost:8080/uploadFile -debug
```
``` 
Status: OK
Result: data.txt_
```
```
md5sum C:\temp\upload\data.txt_ data.txt
```
```text
\a39769571a11e93c6712a296970edb5e *C:\\temp\\upload\\data.txt_
a39769571a11e93c6712a296970edb5e *data.txt
```
```text
2026-12-21 21:39:36.095 DEBUG 25412 --- [nio-8080-exec-3] o.s.web.servlet.DispatcherServlet        : POST "/uploadFile?field1=value1&field2=value2", parameters={multipart}
2026-12-21 21:39:36.107 DEBUG 25412 --- [nio-8080-exec-3] s.w.s.m.m.a.RequestMappingHandlerMapping : Mapped to example.controller.FileUploadController#uploadFile(MultipartFile)
2026-12-21 21:39:36.131  INFO 25412 --- [nio-8080-exec-3] example.controller.FileUploadController  : upload file: data.txt_
2026-12-21 21:39:36.131  INFO 25412 --- [nio-8080-exec-3] example.controller.FileUploadController  : Query String param: value1
2026-12-21 21:39:36.131  INFO 25412 --- [nio-8080-exec-3] example.service.FileStorageService       : UploadDir defined: c:/temp/upload
2026-12-21 21:39:36.142 DEBUG 25412 --- [nio-8080-exec-3] m.m.a.RequestResponseBodyMethodProcessor : Using 'text/plain', given [*/*] and supported [text/plain, */*, text/plain, */*, application/json, application/*+json, application/json, application/*+json]
2026-12-21 21:39:36.142 DEBUG 25412 --- [nio-8080-exec-3] m.m.a.RequestResponseBodyMethodProcessor : Writing ["data.txt_"]
2026-12-21 21:39:36.145 DEBUG 25412 --- [nio-8080-exec-3] o.s.web.servlet.DispatcherServlet        : Completed 200 OK
```
### Background Info

MIME dramatically predates HTTP multipart uploads 

- 1982 — RFC 822: Internet message format.
- 1992 — RFC 1341: MIME (Multipurpose Internet Mail Extensions).
- 1996 — RFC 1867: HTML file upload using multipart/form-data.
- 1997 — RFC 2045–2049: Revised MIME specifications.
- 1999 — RFC 2616: HTTP/1.1.

### See Also


  * [uploading Files with Servlets and JSP](https://www.baeldung.com/upload-file-servlet)
  * [Spring and Apache FileUpload](https://www.baeldung.com/spring-apache-file-upload)
  * [file Upload with Spring MVC](https://www.baeldung.com/spring-file-upload)
  * [Multipart Request Handling in Spring](https://www.baeldung.com/sprint-boot-multipart-requests)
  * [Spring Boot File upload example with Multipart File](https://www.bezkoder.com/spring-boot-file-upload/)
  * [testing a Spring Multipart POST Request](https://www.baeldung.com/spring-multipart-post-request-test)
  * [MockMvcRequestBuilders class methods](https://docs.spring.io/spring-framework/docs/current/javadoc-api/org/springframework/test/web/servlet/request/MockMvcRequestBuilders.html)

  * REST pagination [article](https://www.baeldung.com/rest-api-pagination-in-spring)
  * handling partial content [forum question](https://qna.habr.com/q/1258736)(in Russian), with code example
  * [guide](https://www.baeldung.com/spring-enable-config-properties) to `@EnableConfigurationProperties`
  * [Angular 4 / Springboot Multipart Upload](https://medium.com/linkit-intecs/file-upload-download-as-multipart-file-using-angular-6-spring-boot-7ad06d841c21) - need an AngularJS verion
  * another [File Upload Using AngularJS and Spring](https://dzone.com/articles/file-upload-using-angularjs-and-spring) article
  * [upload data and multiple files with angularjs and Spring mvc](https://stackoverflow.com/questions/47536401/upload-data-and-multiple-files-with-angularjs-and-spring-mvc)
  * [how to upload single or multiple files the easy way with FormData](https://www.freecodecamp.org/news/formdata-explained/)
  * [Angular file upload: complete guide](https://blog.angular-university.io/angular-file-upload/)
  * https://ryfarlane.com/article/on-load-vanilla-javascript
  * https://stackoverflow.com/questions/13669430/formated-output-in-java-like-ls
  * [Angular File Upload](https://blog.angular-university.io/angular-file-upload/) (TypeScript - not Angular JS)
  * https://uploadcare.com/blog/how-to-upload-files-in-angular/ (TypeScript - not Angular JS)
  * https://www.filestack.com/fileschool/angular/angular-file-upload-tutorial/ (TypeScript - not Angular JS)
  * https://stackoverflow.com/questions/18571001/file-upload-using-angularjs
  * [upload File with AngularJS using ngResource](https://www.codeproject.com/Articles/5163873/Upload-File-with-AngularJS-using-ngResource) via loading the selected file as BASE64 encoded string
  * __Angular JS file upload__ [tutorial](https://folio3.com/angularjs-file-upload-example-tutorial/) via custom directive attribute amending the classic browser file element to make the value accesible and [source](https://github.com/folio3/AngularJS-Tutorial-Example-Code/tree/master/Angular_File_Upload_Demo)
  * [how to create array of files to FormData from FileList](https://stackoverflow.com/questions/73237026/how-to-create-array-of-files-to-formdata-from-filelist)
  * [creating a FormData object from scratch](https://developer.mozilla.org/en-US/docs/Web/API/XMLHttpRequest_API/Using_FormData_Objects)
  * [how to Append JavaScript Data to FormData](https://plainenglish.io/blog/how-to-append-javascript-data-to-formdata)
  * [how to use JavaScript’s FormData Object to Send Complex Data](https://dpericich.medium.com/how-to-use-javascripts-formdata-object-to-send-complex-data-c07c31c95f6c)
  * [uploading files using fetch and FormData](https://muffinman.io/blog/uploading-files-using-fetch-multipart-form-data/)
  * http://www.java2s.com/example/javascript-book/for-of.html
  * [sample File Upload Form](https://cgi-lib.berkeley.edu/ex/fup.html) - describing basic requirements for browser backed file upload HTML page:
      + the form tag must specify the POST method
      + the form tag must specify an enctype of multipart/form-data
      + the form must contain an `<input type=file>` element:
  * [example](https://ps.uci.edu/~franklin/doc/file_upload.html)

```HTML
<HTML>
<HEAD>
<TITLE>File Upload Test</TITLE>
</HEAD>

<BODY>
<H1>File Upload Test</H1>
<FORM ENCTYPE = "multipart/form-data"
  ACTION="http://www.oac.uci.edu/indiv/franklin/cgi-bin/values"
  METHOD="POST">
Send this file: <INPUT NAME="userfile" TYPE="file">
<INPUT TYPE="submit" VALUE="Send File">
</FORM>
</BODY>

```
   * https://www.browserstack.com/docs/automate/selenium/test-file-upload
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
