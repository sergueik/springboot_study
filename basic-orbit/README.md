### Info
replica of [schmitech/orbit](https://github.com/schmitech/orbit) - Self-hosted AI gateway for private RAG, natural-language data access, and tool-calling agents in node

Access the interfaces

| service          |            access point |
|------------------|-------------------------|
| OrbitChat Web UI | `http://localhost:5173 ` |
| REST API Endpoint | `http://localhost:3000`|
| Check startup logs| `docker logs -f orbit` |

Toy Models (CPU-Friendly):


|Model|Parameters|min. RAM / Disk|Expected CPU Speed|Fits For|
|-----|---------|--------------|-----------------------|--------|
|__Qwen__ 3 (0.6B)|0.6 Billion|~500 MB|~35 tok/s|Ultra-fast testing, basic chat, API pipeline checks|
|__TinyLlama__ (1.1B)|1.1 Billion|~640 MB|~25–28 tok/s|Classic lightweight experimentation and prototyping|
|__Gemma 3__ (1B)|1 Billion|~815 MB|~18–20 tok/s|Higher quality reasoning in a tiny footprint|
|__Llama 3.2__ (3B)|3 Billion|~2.0 GB|~8–12 tok/s|More capable general tasks<br/>for 8 GB+ RAM|


### See Also

  * [Docker Model Runner](https://www.youtube.com/watch?v=tYg6T_DAP-k) - requires installing `docker-model-plugin` (only applicable to installing models)
  * [Run AI Models with Docker](https://www.youtube.com/watch?v=4YA1n2zs6XA) - setup-free
  * [Docker Model Runner Tutorial](https://www.youtube.com/watch?v=GOgfQxDPaDw)
  * https://medium.com/@leahalice/running-an-llm-locally-without-a-gpu-c0ced4b4c588
  * [run AI Models Locally with llama.cpp](https://www.youtube.com/watch?v=ZR9S9zXm4ZU)
  * [AI agent step by step](https://habr.com/ru/companies/selectel/articles/1109694) (in Russian)
  * [gemma server](https://habr.com/ru/companies/selectel/articles/1088372/) (in Russian)
---
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
