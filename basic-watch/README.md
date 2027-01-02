### Info

This directory contains directory watcher example demo project

### NOTE

Avoid relying on filesystem notification semantics across bind mounts that cross operating-system boundaries. Although file contents may be correctly synchronized between the host and container, filesystem events (such as Linux inotify notifications) are not necessarily propagated by the host-to-container filesystem-sharing implementation. Consequently, Java's WatchService may observe changes made inside the container but miss equivalent changes originating on the host.

For reliable event-driven application behavior, prefer a filesystem native to the container's operating system, or use an explicit notification mechanism (such as an API, message broker, or application-level polling) when changes originate outside the container.


### Usage

```sh
mvn clean package
```
```sh
docker build -t watcher -f Dockerfile .
docker run --name watcher -d -w /work  watcher
```
on the host
```sh
phshd ~/Data
docker cp c.txt watcher:/tmp
```
```sh
docker logs watcher
```
```text
               : Initializing Spring embedded WebApplicationContext
2027-01-01 21:47:52.254  INFO 1 --- [           main] example.Application                      : Started Application in 19.452 seconds (JVM running for 22.965)
2027-01-01 21:47:52.277  INFO 1 --- [           main] example.Application                      : Monitoring: /tmp
2027-01-01 21:48:15.832  INFO 1 --- [           main] example.Application                      : ENTRY_CREATE c.txt
2027-01-01 21:48:15.833  INFO 1 --- [           main] example.Application                      : ENTRY_MODIFY c.txt
2027-01-01 21:48:15.834  INFO 1 --- [           main] example.Application                      : ENTRY_MODIFY c.txt
2027-01-01 21:48:15.835  INFO 1 --- [           main] example.Application                      : ENTRY_MODIFY c.txt

```
wait to terminate
```text
2027-01-01 21:44:08.023  INFO 1 --- [          timer] example.Application                      : Timeout 120 second reached! Aborting program.\
```
---
### Author

[Serguei Kouzmine](kouzmine_serguei@yahoo.com)



