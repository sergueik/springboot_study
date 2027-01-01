### Usage



https://developer.hashicorp.com/vault/docs/deploy/kubernetes/helm



lists supported versions:

 * 1.36
 * 1.35
 * 1.34
 * 1.33
 * 1.32



The minikube v1.39.0 on Microsoft Windows 11 Home 26H2 is 

 * Client Version: v1.37.0
 * Kustomize Version: v5.8.1
 * Server Version: v1.37.0


#### Install Helm on Host

read the download url from [](https://helm.sh/docs/intro/install/)

```sh
curl -skLo \~/Downloads/helm-v4.3.3-windows-amd64.zip https://get.helm.sh/helm-v4.3.3-windows-amd64.zip
/c/Program\\ Files/7-Zip/7z.exe  e -y \~/Downloads/helm-v4.3.3-windows-amd64.zip  windows-amd64/helm.exe
mv helm.exe  /c/tools/
```



```cmd
PATH=%PATH%;c:\\tools
helm.exe repo add hashicorp https://helm.releases.hashicorp.com
```

```txt
"hashicorp" has been added to your repositories
```

```cmd
helm.exe search repo hashicorp/vault| findstr.exe -c:"Official HashiCorp Vault Chart"
```

```text
hashicorp/vault                         0.35.0          2.2.2           Official HashiCorp Vault Chart
```

NOTE: trying to install helm on Windows host then using it to install Vault chart into minikube. The other option is to rely on ArgoCD.


```cmd
helm.exe install vault hashicorp/vault - -set "server.dev.enabled=true" --set "ui.enabled=true"
```

```text
NAME: vault
LAST DEPLOYED: Thu Dec 31 23:53:38 2026
NAMESPACE: default
STATUS: deployed
REVISION: 1
DESCRIPTION: Install complete
NOTES:
Now that you have deployed Vault, you should look over the docs on using
Vault with Kubernetes available here:

https://developer.hashicorp.com/vault/docs

Your release is named vault. To learn more about the release, try:

  $ helm status vault
  $ helm get manifest vault
```

```cmd
minikube.exe kubectl -- get all
```

```text
NAME                                        READY   STATUS    RESTARTS   AGE
pod/vault-0                                 0/1     Running   0          2m36s
pod/vault-agent-injector-7949cd6999-2ls5r   1/1     Running   0          2m36s

NAME                               TYPE        CLUSTER-IP      EXTERNAL-IP   PORT(S)             AGE
service/kubernetes                 ClusterIP   10.96.0.1       <none>        443/TCP             18
service/vault                      ClusterIP   10.98.60.27     <none>        8200/TCP,8201/TCP   2m36s
service/vault-agent-injector-svc   ClusterIP   10.106.30.205   <none>        443/TCP             2m36s
service/vault-internal             ClusterIP   None            <none>        8200/TCP,8201/TCP   2m36s
service/vault-ui                   ClusterIP   10.103.237.52   <none>        8200/TCP            56s

NAME                                   READY   UP-TO-DATE   AVAILABLE   AGE
deployment.apps/vault-agent-injector   1/1     1            1           2m36s

NAME                                              DESIRED   CURRENT   READY   AGE
replicaset.apps/vault-agent-injector-7949cd6999   1         1         1       2m36s

NAME                     READY   AGE
statefulset.apps/vault   0/1     2m36s
```
```cmd
minikube.exe kubectl -- port-forward svc/vault 8200:8200
```

```text
Forwarding from 127.0.0.1:8200 -> 8200
Forwarding from [::1]:8200 -> 8200
```
```cmd
helm.exe repo add external-secrets https://charts.external-secrets.io
helm.exe repo update
```

```text
"external-secrets" has been added to your repositories
...Successfully got an update from the "external-secrets" chart repository
...Successfully got an update from the "hashicorp" chart repository
```

```cmd
helm.exe install external-secrets external-secrets/external-secrets --namespace external-secrets --create-namespace
```

```text
NAME: external-secrets
LAST DEPLOYED: Fri Jan  1 00:16:34 2027
NAMESPACE: external-secrets
STATUS: deployed
REVISION: 1
DESCRIPTION: Install complete
TEST SUITE: None
NOTES:
```

```cmd
minikube.exe kubectl -- --namespace external-secrets get all
```

```text
NAME                                                    READY   STATUS    RESTARTS   AGE
pod/external-secrets-cert-controller-6cc45c7474-hlxwx   1/1     Running   0          4m3s
pod/external-secrets-d6bcdd795-58sgc                    1/1     Running   0          4m3s
pod/external-secrets-webhook-64c79b7655-pk7cm           1/1     Running   0          4m3s

NAME                               TYPE        CLUSTER-IP       EXTERNAL-IP   PORT(S)   AGE
service/external-secrets-webhook   ClusterIP   10.105.152.139   <none>        443/TCP   4m4s

NAME                                               READY   UP-TO-DATE   AVAILABLE   AGE
deployment.apps/external-secrets                   1/1     1            1           4m4s
deployment.apps/external-secrets-cert-controller   1/1     1            1           4m4s
deployment.apps/external-secrets-webhook           1/1     1            1           4m4s

NAME                                                          DESIRED   CURRENT   READY   AGE
replicaset.apps/external-secrets-cert-controller-6cc45c7474   1         1         1       4m4s
replicaset.apps/external-secrets-d6bcdd795                    1         1         1       4m4s
replicaset.apps/external-secrets-webhook-64c79b7655           1         1         1       4m4s
```

open

`http://localhost:8200/ui/vault/auth`

![Capture Vault UI Login](screenshots/capture-vault-ui-login.png)


![Capture Vault UI Dashboard](screenshots/capture-vault-ui-dashboard.png)


![Capture Vault UI Created Secret](screenshots/capture-vault-ui-secret.png)


```cmd
minikube.exe kubectl -- create secret generic vault-token --from-literal=token=root  --namespace default
```
```text
secret/vault-token created
```

```cmd
minikube.exe kubectl -- apply -f secretstore.yaml
```

```text
error: resource mapping not found for name: "vault-backend" namespace: "default" from "secretstore.yaml": no matches for kind "SecretStore" in version "external-secrets.io/v1beta1"
ensure CRDs are installed first
```