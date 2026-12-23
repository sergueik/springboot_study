### Info

This directory contains a [basic nginx configuration](https://hellokoding.com/spring-boot/docker/) proxying a minimal
 dummy file upload server based on [aspnet multipart upload example](https://github.com/dotnet/AspNetCore.Docs/tree/main/aspnetcore/mvc/models/file-uploads/samples/9.x/FileManagerSample)
put on  final .NET 8 release (8.0.34 on Alpine 3.24 frozen) 
app node proxyed by nginx node which also hosts a static HTML,CSS,Javascript assets - page invoking the app node endpoints:


```mermaid
flowchart LR 
Start((("Start")))
End((End))
Document1[/"Access Database"/]

Start--> Document1 -- "📁upload" -->Confirm--> Then1
Then1-- upload --> Document2
Document2 --> Cond2  -->  Dep -->Cond1
Cond1--Modules-->M1
Cond1--Queries-->M2
Cond1--Visio-->M3
M1 -->Then1
M2 -->Then1
M3 -->Then1
Then1 -- "📥Download" -->End
subgraph S2["NGINX"]

Confirm{"Confirm<br/>inputs"}
Then1[["Web page"]]

end
subgraph S1[".NET"]
Dep[(OfficeIMO)]

Document2[/"Access Database"/]

Cond2[[Application]]
Cond1{"What to<br/>Extract?"}

M1[/"📝Content"/]
M2[/"📒Content"/]
M3[/"📊Diagram"/]


end


```
![Flow](screenshots/flow.png)
```code
flowchart LR 
Start((("Start")))
End((End))
Document1[/"Access Database"/]

Start--> Document1 -- "📁upload" -->Confirm--> Then1
Then1-- upload --> Document2
Document2 --> Cond2  -->  Dep -->Cond1
Cond1--Modules-->M1
Cond1--Queries-->M2
Cond1--Visio-->M3
M1 -->Then1
M2 -->Then1
M3 -->Then1
Then1 -- "📥Download" -->End
subgraph S2["NGINX"]

Confirm{"Confirm<br/>inputs"}
Then1[["Web page"]]

end
subgraph S1[".NET"]
Dep[(OfficeIMO)]

Document2[/"Access Database"/]

Cond2[[Application]]
Cond1{"What to<br/>Extract?"}

M1[/"📝Content"/]
M2[/"📒Content"/]
M3[/"📊Diagram"/]


end


```
![capture upload page in action](screenshots/capture-upload.png)


```sh
grep FROM app/Dockerfile  nginx/Dockerfile  | awk '{print $2}' | xargs -IX docker pull X
```
```text
8.0-alpine: Pulling from dotnet/sdk
mcr.microsoft.com/dotnet/sdk:8.0-alpine
8.0-alpine-amd64: Pulling from dotnet/aspnet
Status: Downloaded newer image for nginx:alpine
docker.io/library/nginx:alpine
```
```sh
docker-compose up --build
```
```sh
docker-compose ps
```
```text
app     sh -c dotnet /app/App.dll        Up      0.0.0.0:8080->8080/tcp         
nginx   /docker-entrypoint.sh ngin ...   Up      0.0.0.0:443->443/tcp, 0.0.0.0:80->80/tcp
```
or if `docker-compose` not available (likely so if `podman` is installed )

```sh
docker network create test
docker build -t app -f Dockerfile app
docker build -t proxy -f Dockerfile nginx
``` 
```
docker run -d --name app --network test app 
docker run -d --name nginx --network test nginx
```

```sh
docker ps
```
 

```sh
docker-compose exec nginx sh
```
or

```sh
docker exec -it nginx sh
```
```sh
curl -v -X DELETE http://app:8080/controller/form
```
```text
< HTTP/1.1 405 Method Not Allowed
< Content-Length: 0
< Date: Tue, 22 Dec 2026 17:11:37 GMT
< Server: Kestrel
< Allow: POST
```

```sh
docker-compose exec app sh
```
or

```sh
docker exec -it app sh
```

```sh
apk add -qqq curl
curl -X POST http://app:8080/controller/form
```

```text
invalid request content type/app
```

```sh
curl -X POST http://app:8080/controller/form -F 'file=@test.bin'
```
```text
Saved file at test.bin. The query argument:
```
interactive steps:
open  `$(docker-machine ip default):80/index.html` in the browser, attach file, fill additional required input(s), hit submit, observe "delivered" page div content
```text
[Upload Multiple Files]
No file chosen ==> Choose Files
test input: ____
==>Submit

```
### Clean up

```sh
docker-compose down
docker-compose rm -f
```
alternatively

```sh
docker rm -v $(docker ps -aq -f status=exited)
docker image prune -f
```
### See Also
  * example with [mysql, spring hibernate, nginx](https://github.com/opstree/spring3hibernate)
  * [note](https://nginx.org/ru/docs/http/ngx_http_proxy_module.html#proxy_pass)  about URI format
