### Info

This directory contains setup and troubleshooting instructions for the recommended installation path of on-site [HashiCorp Vault](https://www.hashicorp.com/en/products/vault) (accessible directly through Kubernetes DNS as `vault.ns.svc`) and the [External Secrets Operator](https://github.com/external-secrets/external-secrets) (ESO).

ESO retrieves secret values from external providers, such as AWS Secrets Manager, Azure Key Vault, or HashiCorp Vault, and synchronizes them into Kubernetes Secrets. **Kubernetes Secrets are not, by themselves, a security solution.** Their protection still depends on appropriate access controls, encryption at rest, and cluster security configuration.


This directory contains setup and troublshooting steps of recommended install path
for self-hosted on-premises [hashicorp vault](https://www.hashicorp.com/en/products/vault)
- visible directly in the k8s DNS as `vault.ns.svc` - and
[External Secrets Operator](https://github.com/external-secrets/external-secrets)
- an industry solution which reads information from a third-party service like [AWS Secrets Manager]() [Azure Vault]() of __Hashicorp Vault__
and automatically injects the values as Kubernetes Secrets which are not inherently a security solution

To do the same using [ArgoCD](https://argoproj.github.io/cd/) is just same [Mariana Trench](https://en.wikipedia.org/wiki/Mariana_Trench)


the External Secrets Operator walkthrough describes copying provider secrets into a namespace. Reading

he statement is technically correct while being almost entirely devoid of explanatory value.

"To install feature X in Kubernetes, you have to write YAML."


Kubernetes-specific irony: the YAML is often the least interesting part. The hard part is understanding the distributed system of controllers, CRDs, reconciliation loops, admission policies, service discovery, RBAC, and dependencies that those documents describe


since all k8s life cycle and troulbe shooting path involves execution a vey short set of commands - everyone already know how to *do*  that.
but it takes expertise to learn *how*  to do that

the command vocabulary is remarkably small:

  - `kubectl get`
  - `kubectl describe`
  - `kubectl apply`
  - `kubectl delete`
  - `kubectl logs`
  - `kubectl exec`
  - `kubectl get events`

the commands are the vocabulary. The architecture is the grammar. Troubleshooting is the ability to understand what the system is actually saying


### Monitoring

Java equivalent of Linux `systemd.path`
is the standard JDK available since Java 7 `java.nio.file.WatchService`.

```java
import java.nio.file.WatchService;
import java.nio.file.WatchKey;
import java.nio.file.WatchEvent;

import static java.nio.file.StandardWatchEventKinds.ENTRY_CREATE;
import static java.nio.file.StandardWatchEventKinds.ENTRY_MODIFY;
import static java.nio.file.StandardWatchEventKinds.ENTRY_DELETE;


String path = "/tmp/incoming";
WatchService watchService = FileSystems.getDefault().newWatchService();
Paths.get(path).register( watchService, ENTRY_CREATE, ENTRY_MODIFY, ENTRY_DELETE );
// monitor for  for real-time file system events : directory entry created modified deleted
while (true) {
  WatchKey key = watchService.take();
  for (WatchEvent<?> event : key.pollEvents())
    Log.info("{} {}", event.kind() , event.context() );
  key.reset();
}
```

alternatively Java has equivalent of `sd_notify`
which at OS level uses a Unix-domain datagram socket, normally identified by the `NOTIFY_SOCKET` environment variable.

A Java application can implement the protocol directly.

Since Java 16, the JDK has standard Unix-domain socket support through:
  - `UnixDomainSocketAddress`
  - `StandardProtocolFamily.UNIX`
  - `DatagramChannel`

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

```cmd
minikube.exe kubectl -- apply -f externalsecret.yaml
```

```text
error: resource mapping not found for name: "myapp-external-secret" namespace: "default" from "externalsecret.yaml": no matches for kind "ExternalSecret" in version "external-secrets.io/v1beta1"
ensure CRDs are installed first
```

#### Troubleshooting


```cmd
minikube.exe kubectl -- get crd
```

```text
NAME                                                                          SCOPE        VERSIONS            CREATED AT
acraccesstokens.generators.external-secrets.io                                Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
beyondtrustworkloadcredentialsdynamicsecrets.generators.external-secrets.io   Namespaced   v1alpha1(storage)   2027-01-01T05:16:36Z
cloudsmithaccesstokens.generators.external-secrets.io                         Namespaced   v1alpha1(storage)   2027-01-01T05:16:36Z
clusterexternalsecrets.external-secrets.io                                    Cluster      v1(storage)         2027-01-01T05:16:35Z
clustergenerators.generators.external-secrets.io                              Cluster      v1alpha1(storage)   2027-01-01T05:16:36Z
clusterpushsecrets.external-secrets.io                                        Cluster      v1alpha1(storage)   2027-01-01T05:16:36Z
clustersecretstores.external-secrets.io                                       Cluster      v1(storage)         2027-01-01T05:16:36Z
ecrauthorizationtokens.generators.external-secrets.io                         Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
externalsecrets.external-secrets.io                                           Namespaced   v1(storage)         2027-01-01T05:16:35Z
fakes.generators.external-secrets.io                                          Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
gcraccesstokens.generators.external-secrets.io                                Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
generatorstates.generators.external-secrets.io                                Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
githubaccesstokens.generators.external-secrets.io                             Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
gitlabdeploytokens.generators.external-secrets.io                             Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
grafanas.generators.external-secrets.io                                       Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
mfas.generators.external-secrets.io                                           Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
passwords.generators.external-secrets.io                                      Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
pushsecrets.external-secrets.io                                               Namespaced   v1alpha1(storage)   2027-01-01T05:16:36Z
quayaccesstokens.generators.external-secrets.io                               Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
secretstores.external-secrets.io                                              Namespaced   v1(storage)         2027-01-01T05:16:36Z
sshkeys.generators.external-secrets.io                                        Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z
stssessiontokens.generators.external-secrets.io                               Namespaced   v1alpha1(storage)   2027-01-01T05:16:36Z
uuids.generators.external-secrets.io                                          Namespaced   v1alpha1(storage)   2027-01-01T05:16:36Z
vaultdynamicsecrets.generators.external-secrets.io                            Namespaced   v1alpha1(storage)   2027-01-01T05:16:36Z
webhooks.generators.external-secrets.io                                       Namespaced   v1alpha1(storage)   2027-01-01T05:16:35Z

```

apparently
```cmd
minikube.exe kubectl -- get crd  externalsecrets.external-secrets.io secretstores.external-secrets.io  clustersecretstores.external-secrets.io
```

```text
NAME                                  SCOPE        VERSIONS      CREATED AT
externalsecrets.external-secrets.io   Namespaced   v1(storage)   2027-01-01T05:16:35Z
NAME                               SCOPE        VERSIONS      CREATED AT
secretstores.external-secrets.io   Namespaced   v1(storage)   2027-01-01T05:16:36Z
NAME                                      SCOPE     VERSIONS      CREATED AT
clustersecretstores.external-secrets.io   Cluster   v1(storage)   2027-01-01T05:16:36Z
```

```cmd
findstr.exe "external-secrets.io" *yaml
```
```text
externalsecret.yaml:apiVersion: external-secrets.io/v1beta1
secretstore.yaml:apiVersion: external-secrets.io/v1beta1
```



```cmd
minikube.exe kubectl -- api-resources --api-group=external-secrets.io
```
```text
NAME                     SHORTNAMES   APIVERSION                     NAMESPACED   KIND
clusterexternalsecrets   ces          external-secrets.io/v1         false        ClusterExternalSecret
clusterpushsecrets                    external-secrets.io/v1alpha1   false        ClusterPushSecret
clustersecretstores      css          external-secrets.io/v1         false        ClusterSecretStore
externalsecrets          es           external-secrets.io/v1         true         ExternalSecret
pushsecrets              ps           external-secrets.io/v1alpha1   true         PushSecret
secretstores             ss           external-secrets.io/v1         true         SecretStore
```

```cmd
helm.exe get values external-secrets -n external-secrets
```
```text
USER-SUPPLIED VALUES:
null
```


fix the version
```diff
--- a/basic-vault-k8/secretstore.yaml
+++ b/basic-vault-k8/secretstore.yaml
@@ -1,4 +1,5 @@
-apiVersion: external-secrets.io/v1beta1
+---
+apiVersion: external-secrets.io/v1
 kind: SecretStore
 metadata:
   name: vault-backend
```
```diff
--- a/basic-vault-k8/externalsecret.yaml
+++ b/basic-vault-k8/externalsecret.yaml
@@ -1,4 +1,5 @@
-apiVersion: external-secrets.io/v1beta1
+---
+apiVersion: external-secrets.io/v1
 kind: ExternalSecret
 metadata:
   name: myapp-external-secret
```
and retry

```cmd
minikube.exe kubectl -- apply -f secretstore.yaml
```
```text
secretstore.external-secrets.io/vault-backend created
```
```cmd
minikube.exe kubectl -- apply -f externalsecret.yaml
```
```text
externalsecret.external-secrets.io/myapp-external-secret created
```

To fully inventory resources installed by helm, run

```cmd
helm.exe list -A
```
```text

NAME                    NAMESPACE               REVISION        UPDATED                                 STATUS          CHART                   APP VERSION
external-secrets        external-secrets        1               2027-01-01 00:16:34.7882975 -0500 EST   deployed        external-secrets-3.0.0  v3.0.0
vault                   default                 1               2027-01-01 00:51:47.4246436 -0500 EST   deployed        vault-0.35.0            2.2.2
```

```cmd
minikube.exe kubectl -- get crd externalsecrets.external-secrets.io -o yaml
```
```YAML
apiVersion: apiextensions.k8s.io/v1
kind: CustomResourceDefinition
metadata:
  annotations:
    controller-gen.kubebuilder.io/version: v0.23.0
    meta.helm.sh/release-name: external-secrets
    meta.helm.sh/release-namespace: external-secrets
  creationTimestamp: "2027-01-01T05:16:35Z"
  generation: 1
  labels:
    app.kubernetes.io/managed-by: Helm
    external-secrets.io/component: controller
  name: externalsecrets.external-secrets.io
  resourceVersion: "60780"
  uid: 4bc2b02b-ad4a-4cfb-a437-f396f391dc0a
spec:
  conversion:
    strategy: None
  group: external-secrets.io
  names:
    categories:
    - external-secrets
    kind: ExternalSecret
    listKind: ExternalSecretList
    plural: externalsecrets
    shortNames:
    - es
    singular: externalsecret
  scope: Namespaced
  versions:
  - additionalPrinterColumns:
    - jsonPath: .spec.secretStoreRef.kind
      name: StoreType
      type: string
    - jsonPath: .spec.secretStoreRef.name
      name: Store
      type: string
    - jsonPath: .spec.refreshInterval
      name: Refresh Interval
      type: string
    - jsonPath: .status.conditions[?(@.type=="Ready")].reason
      name: Status
      type: string
    - jsonPath: .status.conditions[?(@.type=="Ready")].status
      name: Ready
      type: string
    - jsonPath: .status.refreshTime
      name: Last Sync
      type: date
    name: v1
    schema:
      openAPIV3Schema:
        description: |-
          ExternalSecret is the Schema for the external-secrets API.
          It defines how to fetch data from external APIs and make it available as Kubernetes Secrets.
        properties:
          apiVersion:
            description: |-
              APIVersion defines the versioned schema of this representation of an object.
              Servers should convert recognized schemas to the latest internal value, and
              may reject unrecognized values.
              More info: https://git.k8s.io/community/contributors/devel/sig-architecture/api-conventions.md#resources
            type: string
          kind:
            description: |-
              Kind is a string value representing the REST resource this object represents.
              Servers may infer this from the endpoint the client submits requests to.
              Cannot be updated.
              In CamelCase.
              More info: https://git.k8s.io/community/contributors/devel/sig-architecture/api-conventions.md#types-kinds
            type: string
          metadata:
            type: object
          spec:
            description: ExternalSecretSpec defines the desired state of ExternalSecret.
            properties:
              data:
                description: Data defines the connection between the Kubernetes Secret
                  keys and the Provider data
                items:
                  description: ExternalSecretData defines the connection between the
                    Kubernetes Secret key (spec.data.<key>) and the Provider data.
                  properties:
                    remoteRef:
                      description: |-
                        RemoteRef points to the remote secret and defines
                        which secret (version/property/..) to fetch.
                      properties:
                        conversionStrategy:
                          description: Used to define a conversion Strategy. Defaults
                            to Default when omitted.
                          enum:
                          - Default
                          - Unicode
                          type: string
                        decodingStrategy:
                          description: Used to define a decoding Strategy. Defaults
                            to None when omitted.
                          enum:
                          - Auto
                          - Base64
                          - Base64URL
                          - None
                          type: string
                        key:
                          description: Key is the key used in the Provider, mandatory
                          type: string
                        metadataPolicy:
                          description: Policy for fetching tags/labels from provider
                            secrets, possible options are Fetch, None. Defaults to
                            None
                          enum:
                          - None
                          - Fetch
                          type: string
                        nullBytePolicy:
                          description: Controls how ESO handles fetched secret data
                            containing NUL bytes for this source.
                          enum:
                          - Ignore
                          - Fail
                          type: string
                        property:
                          description: Used to select a specific property of the Provider
                            value (if a map), if supported
                          type: string
                        version:
                          description: Used to select a specific version of the Provider
                            value, if supported
                          type: string
                      required:
                      - key
                      type: object
                    secretKey:
                      description: The key in the Kubernetes Secret to store the value.
                      maxLength: 253
                      minLength: 1
                      pattern: ^[-._a-zA-Z0-9]+$
                      type: string
                    sourceRef:
                      description: |-
                        SourceRef allows you to override the source
                        from which the value will be pulled.
                      maxProperties: 1
                      minProperties: 1
                      properties:
                        generatorRef:
                          description: |-
                            GeneratorRef points to a generator custom resource.

                            Deprecated: The generatorRef is not implemented in .data[].
                            this will be removed with v1.
                          properties:
                            apiVersion:
                              default: generators.external-secrets.io/v1alpha1
                              description: Specify the apiVersion of the generator
                                resource
                              type: string
                            kind:
                              description: Specify the Kind of the generator resource
                              enum:
                              - ACRAccessToken
                              - BeyondtrustWorkloadCredentialsDynamicSecret
                              - ClusterGenerator
                              - CloudsmithAccessToken
                              - ECRAuthorizationToken
                              - Fake
                              - GCRAccessToken
                              - GithubAccessToken
                              - GitlabDeployToken
                              - QuayAccessToken
                              - Password
                              - SSHKey
                              - STSSessionToken
                              - UUID
                              - VaultDynamicSecret
                              - Webhook
                              - Grafana
                              - MFA
                              type: string
                            name:
                              description: Specify the name of the generator resource
                              maxLength: 253
                              minLength: 1
                              pattern: ^[a-z0-9]([-a-z0-9]*[a-z0-9])?(\.[a-z0-9]([-a-z0-9]*[a-z0-9])?)*$
                              type: string
                          required:
                          - kind
                          - name
                          type: object
                        storeRef:
                          description: SecretStoreRef defines which SecretStore to
                            fetch the ExternalSecret data.
                          properties:
                            kind:
                              description: |-
                                Kind of the SecretStore resource (SecretStore or ClusterSecretStore)
                                Defaults to `SecretStore`
                              enum:
                              - SecretStore
                              - ClusterSecretStore
                              type: string
                            name:
                              description: Name of the SecretStore resource
                              maxLength: 253
                              minLength: 1
                              pattern: ^[a-z0-9]([-a-z0-9]*[a-z0-9])?(\.[a-z0-9]([-a-z0-9]*[a-z0-9])?)*$
                              type: string
                          type: object
                      type: object
                  required:
                  - remoteRef
                  - secretKey
                  type: object
                type: array
              dataFrom:
                description: |-
                  DataFrom is used to fetch all properties from a specific Provider data
                  If multiple entries are specified, the Secret keys are merged in the specified order
                items:
                  description: |-
                    ExternalSecretDataFromRemoteRef defines the connection between the Kubernetes Secret keys and the Provider data
                    when using DataFrom to fetch multiple values from a Provider.
                  properties:
                    extract:
                      description: |-
                        Used to extract multiple key/value pairs from one secret
                        Note: Extract does not support sourceRef.Generator or sourceRef.GeneratorRef.
                      properties:
                        conversionStrategy:
                          description: Used to define a conversion Strategy. Defaults
                            to Default when omitted.
                          enum:
                          - Default
                          - Unicode
                          type: string
                        decodingStrategy:
                          description: Used to define a decoding Strategy. Defaults
                            to None when omitted.
                          enum:
                          - Auto
                          - Base64
                          - Base64URL
                          - None
                          type: string
                        key:
                          description: Key is the key used in the Provider, mandatory
                          type: string
                        metadataPolicy:
                          description: Policy for fetching tags/labels from provider
                            secrets, possible options are Fetch, None. Defaults to
                            None
                          enum:
                          - None
                          - Fetch
                          type: string
                        nullBytePolicy:
                          description: Controls how ESO handles fetched secret data
                            containing NUL bytes for this source.
                          enum:
                          - Ignore
                          - Fail
                          type: string
                        property:
                          description: Used to select a specific property of the Provider
                            value (if a map), if supported
                          type: string
                        version:
                          description: Used to select a specific version of the Provider
                            value, if supported
                          type: string
                      required:
                      - key
                      type: object
                    find:
                      description: |-
                        Used to find secrets based on tags or regular expressions
                        Note: Find does not support sourceRef.Generator or sourceRef.GeneratorRef.
                      properties:
                        conversionStrategy:
                          description: Used to define a conversion Strategy. Defaults
                            to Default when omitted.
                          enum:
                          - Default
                          - Unicode
                          type: string
                        decodingStrategy:
                          description: Used to define a decoding Strategy. Defaults
                            to None when omitted.
                          enum:
                          - Auto
                          - Base64
                          - Base64URL
                          - None
                          type: string
                        name:
                          description: Finds secrets based on the name.
                          properties:
                            regexp:
                              description: Finds secrets base
                              type: string
                          type: object
                        nullBytePolicy:
                          description: Controls how ESO handles fetched secret data
                            containing NUL bytes for this find source.
                          enum:
                          - Ignore
                          - Fail
                          type: string
                        path:
                          description: A root path to start the find operations.
                          type: string
                        tags:
                          additionalProperties:
                            type: string
                          description: Find secrets based on tags.
                          type: object
                      type: object
                    rewrite:
                      description: |-
                        Used to rewrite secret Keys after getting them from the secret Provider
                        Multiple Rewrite operations can be provided. They are applied in a layered order (first to last)
                      items:
                        description: ExternalSecretRewrite defines how to rewrite
                          secret data values before they are written to the Secret.
                        maxProperties: 1
                        minProperties: 1
                        properties:
                          merge:
                            description: |-
                              Used to merge key/values in one single Secret
                              The resulting key will contain all values from the specified secrets
                            properties:
                              conflictPolicy:
                                default: Error
                                description: Used to define the policy to use in conflict
                                  resolution.
                                enum:
                                - Ignore
                                - Error
                                type: string
                              into:
                                default: ""
                                description: |-
                                  Used to define the target key of the merge operation.
                                  Required if strategy is JSON. Ignored otherwise.
                                type: string
                              priority:
                                description: Used to define key priority in conflict
                                  resolution.
                                items:
                                  type: string
                                type: array
                              priorityPolicy:
                                default: Strict
                                description: Used to define the policy when a key
                                  in the priority list does not exist in the input.
                                enum:
                                - IgnoreNotFound
                                - Strict
                                type: string
                              strategy:
                                default: Extract
                                description: Used to define the strategy to use in
                                  the merge operation.
                                enum:
                                - Extract
                                - JSON
                                type: string
                            type: object
                          regexp:
                            description: |-
                              Used to rewrite with regular expressions.
                              The resulting key will be the output of a regexp.ReplaceAll operation.
                            properties:
                              source:
                                description: Used to define the regular expression
                                  of a re.Compiler.
                                type: string
                              target:
                                description: Used to define the target pattern of
                                  a ReplaceAll operation.
                                type: string
                            required:
                            - source
                            - target
                            type: object
                          transform:
                            description: |-
                              Used to apply string transformation on the secrets.
                              The resulting key will be the output of the template applied by the operation.
                            properties:
                              template:
                                description: |-
                                  Used to define the template to apply on the secret name.
                                  `.value ` will specify the secret name in the template.
                                type: string
                            required:
                            - template
                            type: object
                        type: object
                      type: array
                    sourceRef:
                      description: |-
                        SourceRef points to a store or generator
                        which contains secret values ready to use.
                        Use this in combination with Extract or Find pull values out of
                        a specific SecretStore.
                        When sourceRef points to a generator Extract or Find is not supported.
                        The generator returns a static map of values
                      maxProperties: 1
                      minProperties: 1
                      properties:
                        generatorRef:
                          description: GeneratorRef points to a generator custom resource.
                          properties:
                            apiVersion:
                              default: generators.external-secrets.io/v1alpha1
                              description: Specify the apiVersion of the generator
                                resource
                              type: string
                            kind:
                              description: Specify the Kind of the generator resource
                              enum:
                              - ACRAccessToken
                              - BeyondtrustWorkloadCredentialsDynamicSecret
                              - ClusterGenerator
                              - CloudsmithAccessToken
                              - ECRAuthorizationToken
                              - Fake
                              - GCRAccessToken
                              - GithubAccessToken
                              - GitlabDeployToken
                              - QuayAccessToken
                              - Password
                              - SSHKey
                              - STSSessionToken
                              - UUID
                              - VaultDynamicSecret
                              - Webhook
                              - Grafana
                              - MFA
                              type: string
                            name:
                              description: Specify the name of the generator resource
                              maxLength: 253
                              minLength: 1
                              pattern: ^[a-z0-9]([-a-z0-9]*[a-z0-9])?(\.[a-z0-9]([-a-z0-9]*[a-z0-9])?)*$
                              type: string
                          required:
                          - kind
                          - name
                          type: object
                        storeRef:
                          description: SecretStoreRef defines which SecretStore to
                            fetch the ExternalSecret data.
                          properties:
                            kind:
                              description: |-
                                Kind of the SecretStore resource (SecretStore or ClusterSecretStore)
                                Defaults to `SecretStore`
                              enum:
                              - SecretStore
                              - ClusterSecretStore
                              type: string
                            name:
                              description: Name of the SecretStore resource
                              maxLength: 253
                              minLength: 1
                              pattern: ^[a-z0-9]([-a-z0-9]*[a-z0-9])?(\.[a-z0-9]([-a-z0-9]*[a-z0-9])?)*$
                              type: string
                          type: object
                      type: object
                  type: object
                type: array
              refreshInterval:
                default: 1h0m0s
                description: |-
                  RefreshInterval is the amount of time before the values are read again from the SecretStore provider,
                  specified as Golang Duration strings.
                  Valid time units are "ns", "us" (or "µs"), "ms", "s", "m", "h"
                  Example values: "1h0m0s", "2h30m0s", "10m0s"
                  May be set to "0s" to fetch and create it once. Defaults to 1h0m0s.
                type: string
              refreshPolicy:
                description: |-
                  RefreshPolicy determines how the ExternalSecret should be refreshed:
                  - CreatedOnce: Creates the Secret only if it does not exist and does not update it thereafter
                  - Periodic: Synchronizes the Secret from the external source at regular intervals specified by refreshInterval.
                    No periodic updates occur if refreshInterval is 0.
                  - OnChange: Only synchronizes the Secret when the ExternalSecret's metadata or specification changes
                enum:
                - CreatedOnce
                - Periodic
                - OnChange
                type: string
              secretStoreRef:
                description: SecretStoreRef defines which SecretStore to fetch the
                  ExternalSecret data.
                properties:
                  kind:
                    description: |-
                      Kind of the SecretStore resource (SecretStore or ClusterSecretStore)
                      Defaults to `SecretStore`
                    enum:
                    - SecretStore
                    - ClusterSecretStore
                    type: string
                  name:
                    description: Name of the SecretStore resource
                    maxLength: 253
                    minLength: 1
                    pattern: ^[a-z0-9]([-a-z0-9]*[a-z0-9])?(\.[a-z0-9]([-a-z0-9]*[a-z0-9])?)*$
                    type: string
                type: object
              syncWindows:
                description: |-
                  SyncWindows optionally restricts when periodic refreshes may occur.
                  Evaluated in UTC, only for Periodic refresh policy (or when refreshPolicy is unset).
                properties:
                  kind:
                    description: |-
                      Kind applies to every window in the list.
                      "allow" -- syncs are permitted only while at least one window is active;
                                 all other times are blocked.
                      "deny"  -- syncs are blocked while any window is active;
                                 all other times are permitted.
                    enum:
                    - allow
                    - deny
                    type: string
                  windows:
                    description: Windows is the list of schedule+duration pairs.
                    items:
                      description: |-
                        ExternalSecretSyncWindowEntry defines a single cron-schedule + duration pair
                        within a SyncWindows block.
                      properties:
                        duration:
                          description: |-
                            Duration specifies how long the window stays open after each Schedule
                            firing. Example: "8h".
                          type: string
                        schedule:
                          description: |-
                            Schedule is a standard 5-field cron expression evaluated in UTC, or a
                            named shorthand such as @daily or @every 1h. It marks the start time of
                            each window occurrence.
                            Example: "0 22 * * 1-5" opens a window every weekday at 22:00 UTC.
                          minLength: 1
                          pattern: ^(@(annually|yearly|monthly|weekly|daily|midnight|hourly)|@every
                            [^\s]+.*|[^\s]+( [^\s]+){4})$
                          type: string
                      required:
                      - duration
                      - schedule
                      type: object
                    minItems: 1
                    type: array
                required:
                - kind
                - windows
                type: object
              target:
                default:
                  creationPolicy: Owner
                  deletionPolicy: Retain
                description: |-
                  ExternalSecretTarget defines the Kubernetes Secret to be created,
                  there can be only one target per ExternalSecret.
                properties:
                  creationPolicy:
                    default: Owner
                    description: |-
                      CreationPolicy defines rules on how to create the resulting Secret.
                      Defaults to "Owner"
                    enum:
                    - Owner
                    - Orphan
                    - Merge
                    - None
                    - CreateOrMerge
                    type: string
                  deletionPolicy:
                    default: Retain
                    description: |-
                      DeletionPolicy defines rules on how to delete the resulting Secret.
                      Defaults to "Retain"
                    enum:
                    - Delete
                    - Merge
                    - Retain
                    type: string
                  immutable:
                    description: Immutable defines if the final secret will be immutable
                    type: boolean
                  manifest:
                    description: |-
                      Manifest defines a custom Kubernetes resource to create instead of a Secret.
                      When specified, ExternalSecret will create the resource type defined here
                      (e.g., ConfigMap, Custom Resource) instead of a Secret.
                      Warning: Using Generic target. Make sure access policies and encryption are properly configured.
                    properties:
                      apiVersion:
                        description: APIVersion of the target resource (e.g., "v1"
                          for ConfigMap, "argoproj.io/v1alpha1" for ArgoCD Application)
                        minLength: 1
                        type: string
                      kind:
                        description: Kind of the target resource (e.g., "ConfigMap",
                          "Application")
                        minLength: 1
                        type: string
                    required:
                    - apiVersion
                    - kind
                    type: object
                  name:
                    description: |-
                      The name of the Secret resource to be managed.
                      Defaults to the .metadata.name of the ExternalSecret resource
                    maxLength: 253
                    minLength: 1
                    pattern: ^[a-z0-9]([-a-z0-9]*[a-z0-9])?(\.[a-z0-9]([-a-z0-9]*[a-z0-9])?)*$
                    type: string
                  template:
                    description: Template defines a blueprint for the created Secret
                      resource.
                    properties:
                      data:
                        additionalProperties:
                          type: string
                        type: object
                      engineVersion:
                        default: v2
                        description: |-
                          EngineVersion specifies the template engine version
                          that should be used to compile/execute the
                          template specified in .data and .templateFrom[].
                        enum:
                        - v2
                        type: string
                      mergePolicy:
                        default: Replace
                        description: TemplateMergePolicy defines how the rendered
                          template should be merged with the existing Secret data.
                        enum:
                        - Replace
                        - Merge
                        type: string
                      metadata:
                        description: ExternalSecretTemplateMetadata defines metadata
                          fields for the Secret blueprint.
                        properties:
                          annotations:
                            additionalProperties:
                              type: string
                            type: object
                          finalizers:
                            items:
                              type: string
                            type: array
                          labels:
                            additionalProperties:
                              type: string
                            type: object
                        type: object
                      templateFrom:
                        items:
                          description: |-
                            TemplateFrom specifies a source for templates.
                            Each item in the list can either reference a ConfigMap or a Secret resource.
                          properties:
                            configMap:
                              description: TemplateRef specifies a reference to either
                                a ConfigMap or a Secret resource.
                              properties:
                                items:
                                  description: A list of keys in the ConfigMap/Secret
                                    to use as templates for Secret data
                                  items:
                                    description: TemplateRefItem specifies a key in
                                      the ConfigMap/Secret to use as a template for
                                      Secret data.
                                    properties:
                                      key:
                                        description: A key in the ConfigMap/Secret
                                        maxLength: 253
                                        minLength: 1
                                        pattern: ^[-._a-zA-Z0-9]+$
                                        type: string
                                      templateAs:
                                        default: Values
                                        description: TemplateScope specifies how the
                                          template keys should be interpreted.
                                        enum:
                                        - Values
                                        - KeysAndValues
                                        type: string
                                    required:
                                    - key
                                    type: object
                                  type: array
                                name:
                                  description: The name of the ConfigMap/Secret resource
                                  maxLength: 253
                                  minLength: 1
                                  pattern: ^[a-z0-9]([-a-z0-9]*[a-z0-9])?(\.[a-z0-9]([-a-z0-9]*[a-z0-9])?)*$
                                  type: string
                              required:
                              - items
                              - name
                              type: object
                            literal:
                              type: string
                            secret:
                              description: TemplateRef specifies a reference to either
                                a ConfigMap or a Secret resource.
                              properties:
                                items:
                                  description: A list of keys in the ConfigMap/Secret
                                    to use as templates for Secret data
                                  items:
                                    description: TemplateRefItem specifies a key in
                                      the ConfigMap/Secret to use as a template for
                                      Secret data.
                                    properties:
                                      key:
                                        description: A key in the ConfigMap/Secret
                                        maxLength: 253
                                        minLength: 1
                                        pattern: ^[-._a-zA-Z0-9]+$
                                        type: string
                                      templateAs:
                                        default: Values
                                        description: TemplateScope specifies how the
                                          template keys should be interpreted.
                                        enum:
                                        - Values
                                        - KeysAndValues
                                        type: string
                                    required:
                                    - key
                                    type: object
                                  type: array
                                name:
                                  description: The name of the ConfigMap/Secret resource
                                  maxLength: 253
                                  minLength: 1
                                  pattern: ^[a-z0-9]([-a-z0-9]*[a-z0-9])?(\.[a-z0-9]([-a-z0-9]*[a-z0-9])?)*$
                                  type: string
                              required:
                              - items
                              - name
                              type: object
                            target:
                              default: Data
                              description: |-
                                Target specifies where to place the template result.
                                For Secret resources the accepted values are empty, "Data", "Annotations" and "Labels";
                                any other value is rejected because it would allow writes to privileged Secret fields.
                                For custom resources (when spec.target.manifest is set), this supports
                                nested paths like "spec.database.config" or "data".
                              type: string
                            valuesDecodingStrategy:
                              description: |-
                                Used to define a decoding Strategy for the rendered template values.
                                Defaults to None when omitted.
                              enum:
                              - Auto
                              - Base64
                              - Base64URL
                              - None
                              type: string
                          type: object
                        type: array
                      type:
                        type: string
                    type: object
                type: object
            type: object
          status:
            description: ExternalSecretStatus defines the observed state of ExternalSecret.
            properties:
              binding:
                description: Binding represents a servicebinding.io Provisioned Service
                  reference to the secret
                properties:
                  name:
                    default: ""
                    description: |-
                      Name of the referent.
                      This field is effectively required, but due to backwards compatibility is
                      allowed to be empty. Instances of this type with an empty value here are
                      almost certainly wrong.
                      More info: https://kubernetes.io/docs/concepts/overview/working-with-objects/names/#names
                    type: string
                type: object
                x-kubernetes-map-type: atomic
              conditions:
                items:
                  description: ExternalSecretStatusCondition defines a status condition
                    of an ExternalSecret resource.
                  properties:
                    lastTransitionTime:
                      format: date-time
                      type: string
                    message:
                      type: string
                    reason:
                      type: string
                    status:
                      type: string
                    type:
                      description: ExternalSecretConditionType defines a value type
                        for ExternalSecret conditions.
                      enum:
                      - Ready
                      - Deleted
                      type: string
                  required:
                  - status
                  - type
                  type: object
                type: array
              refreshTime:
                description: |-
                  refreshTime is the time and date the external secret was fetched and
                  the target secret updated
                format: date-time
                nullable: true
                type: string
              syncedResourceVersion:
                description: SyncedResourceVersion keeps track of the last synced
                  version
                type: string
            type: object
        type: object
    selectableFields:
    - jsonPath: .spec.secretStoreRef.name
    - jsonPath: .spec.secretStoreRef.kind
    - jsonPath: .spec.target.name
    - jsonPath: .spec.refreshInterval
    served: true
    storage: true
    subresources:
      status: {}
status:
  acceptedNames:
    categories:
    - external-secrets
    kind: ExternalSecret
    listKind: ExternalSecretList
    plural: externalsecrets
    shortNames:
    - es
    singular: externalsecret
  conditions:
  - lastTransitionTime: "2027-01-01T05:16:36Z"
    message: no conflicts found
    reason: NoConflicts
    status: "True"
    type: NamesAccepted
  - lastTransitionTime: "2027-01-01T05:16:36Z"
    message: the initial names have been accepted
    reason: InitialNamesAccepted
    status: "True"
    type: Established
  storedVersions:
  - v1
```
```cmd
minikube.exe kubectl -- get crd externalsecrets.external-secrets.io -o jsonpath="{range .spec.versions[*]}{.name}{' served='}{.served}{' storage='}{.storage}{'\n'}{end}"
```

```text
v1 served=true storage=true
````


```cmd
minikube.exe kubectl -- get secretstore vault-backend
```

```text
NAME            AGE   STATUS                  CAPABILITIES   READY
vault-backend   9m    InvalidProviderConfig                  False
```
```cmd
minikube.exe kubectl -- describe secretstore vault-backend
```
```yaml
Name:         vault-backend
Namespace:    default
Labels:       <none>
Annotations:  <none>
API Version:  external-secrets.io/v1
Kind:         SecretStore
Metadata:
  Creation Timestamp:  2027-01-01T12:46:56Z
  Generation:          1
  Resource Version:    85268
  UID:                 205630fd-2a23-488c-9e48-4d59737f4e12
Spec:
  Provider:
    Vault:
      Auth:
        Token Secret Ref:
          Key:   token
          Name:  vault-token
      Path:      secret
      Server:    http://cluster.local
      Version:   v2
Status:
  Conditions:
    Last Transition Time:  2027-01-01T12:47:00Z
    Message:               unable to validate store
    Reason:                InvalidProviderConfig
    Status:                False
    Type:                  Ready

```
```text
Events:
  Type     Reason                 Age                    From          Message
  ----     ------                 ----                   ----          -------
  Warning  InvalidProviderConfig  2m50s (x9 over 7m10s)  secret-store  unable to validate store
```

 what is misconfigured:

the appropriate internal address of vault is:
```yaml
server: "http://vault.default.svc:8200"
```

Not:
```yaml
server: "http://cluster.local"
```
the token does appear to exist:

```cmd
minikube.exe kubectl -- get secret vault-token
```

```text
NAME          TYPE     DATA   AGE
vault-token   Opaque   1      6h57m
```

```
minikube.exe kubectl -- get secret vault-token -o jsonpath="{.data}"
```
```json
{"token":"cm9vdA=="}
```

```cmd
minikube.exe kubectl -- get secret vault-token -o jsonpath="{.data}" | jq -r ".token" | tr -d "\r" | base64 -d  -
```
```text
root
```
```cmd
minikube.exe kubectl -- get service/vault
```

```text
NAME    TYPE        CLUSTER-IP      EXTERNAL-IP   PORT(S)             AGE
vault   ClusterIP   10.105.141.56   <none>        8200/TCP,8201/TCP   7h13m
```


```cmd
minikube.exe kubectl -- get endpoints vault
```
```text
Warning: v1 Endpoints is deprecated in v1.33+; use discovery.k8s.io/v1 EndpointSlice
NAME    ENDPOINTS                           AGE
vault   10.244.0.15:8201,10.244.0.15:8200   7h21m
```

```cmd
minikube.exe kubectl -- get secretstore vault-backend
```
```text
NAME            AGE   STATUS                  CAPABILITIES   READY
vault-backend   27m   InvalidProviderConfig                  False
```


```cmd
minikube.exe kubectl -- -n external-secrets logs deployment/external-secrets --since=10m
```
```text
{
  "level": "error",
  "ts": 1798808988.7996898,
  "logger": "controllers.SecretStore",
  "msg": "unable to validate store",
  "secretstore": {
    "name": "vault-backend",
    "namespace": "default"
  },
  "error": "could not validate provider: invalid vault credentials: Get \"http://cluster.local/v1/auth/token/lookup-self\": dial tcp: lookup cluster.local on 10.96.0.10:53: no such host",
  "stacktrace": "github.com/external-secrets/external-secrets/pkg/controllers/secretstore.reconcile
\t/home/runner/work/external-secrets/external-secrets/pkg/controllers/secretstore/common.go:130
github.com/external-secrets/external-secrets/pkg/controllers/secretstore.(*StoreReconciler).Reconcile
\t/home/runner/work/external-secrets/external-secrets/pkg/controllers/secretstore/secretstore_controller.go:76
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).Reconcile
\t/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:223
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).reconcileHandler
\t/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:481
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).processNextWorkItem
\t/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:440
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).Start.func1.1
\t/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:315"
}
{
  "level": "error",
  "ts": 1798808988.823546,
  "msg": "Reconciler error",
  "controller": "secretstore",
  "controllerGroup": "external-secrets.io",
  "controllerKind": "SecretStore",
  "SecretStore": {
    "name": "vault-backend",
    "namespace": "default"
  },
  "namespace": "default",
  "name": "vault-backend",
  "reconcileID": "f554e2f8-adff-4b5f-b02b-6c32b4c781fa",
  "error": "could not validate provider: invalid vault credentials: Get \"http://cluster.local/v1/auth/token/lookup-self\": dial tcp: lookup cluster.local on 10.96.0.10:53: no such host",
  "stacktrace": "sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).reconcileHandler
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:497
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).processNextWorkItem
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:440
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).Start.func1.1
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:315"
}

{
  "level": "error",
  "ts": 1798809044.6287868,
  "msg": "Reconciler error",
  "controller": "externalsecret",
  "controllerGroup": "external-secrets.io",
  "controllerKind": "ExternalSecret",
  "ExternalSecret": {
    "name": "myapp-external-secret",
    "namespace": "default"
  },
  "namespace": "default",
  "name": "myapp-external-secret",
  "reconcileID": "dc2fdb72-7da5-4005-b34a-5bea5bd6f597",
  "error": "error processing spec.data[0] (key: myapp), err: SecretStore \"vault-backend\" is not ready",
  "stacktrace": "sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).reconcileHandler
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:497
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).processNextWorkItem
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:440
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).Start.func1.1
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:315"
}
```

```cmd
minikube.exe kubectl -- -n external-secrets logs deployment/external-secrets --since=20m | findstr.exe /i "vault error token secret invalid"
```

```text
{
  "level": "error",
  "ts": 1798809464.641205,
  "msg": "Reconciler error",
  "controller": "externalsecret",
  "controllerGroup": "external-secrets.io",
  "controllerKind": "ExternalSecret",
  "ExternalSecret": {
    "name": "myapp-external-secret",
    "namespace": "default"
  },
  "namespace": "default",
  "name": "myapp-external-secret",
  "reconcileID": "8cda05d1-040c-445e-b7a2-b036803cc6bb",
  "error": "error processing spec.data[0] (key: myapp), err: SecretStore \"vault-backend\" is not ready",
  "stacktrace": "sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).reconcileHandler
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:497
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).processNextWorkItem
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:440
sigs.k8s.io/controller-runtime/pkg/internal/controller.(*Controller[...]).Start.func1.1
	/home/runner/go/pkg/mod/sigs.k8s.io/controller-runtime@v0.25.3/pkg/internal/controller/controller.go:315"
}
```
fix the `secretstore.yaml`:
```diff
--- a/basic-vault-k8/secretstore.yaml
+++ b/basic-vault-k8/secretstore.yaml
@@ -1,4 +1,5 @@
-apiVersion: external-secrets.io/v1beta1
+---
+apiVersion: external-secrets.io/v1
 kind: SecretStore
 metadata:
   name: vault-backend
@@ -6,11 +7,10 @@ metadata:
 spec:
   provider:
     vault:
-      server: "http://cluster.local"
+      server: "http://vault.default.svc:8200"
       path: "secret"

```

reapply

```cmd
minikube.exe kubectl -- apply -f secretstore.yaml
```
```text
secretstore.external-secrets.io/vault-backend configured
```

verify

```cmd
minikube.exe kubectl -- get secretstore vault-backend
```
```text
NAME            AGE   STATUS   CAPABILITIES   READY
vault-backend   39m   Valid    ReadWrite      True
```

the deagnostic log entry was:
```text
dial tcp: lookup cluster.local on 10.96.0.10:53: no such host
```

This was a DNS resolution failure, not an invalid root token.


```cmd
minikube.exe kubectl -- describe externalsecret myapp-external-secret
```
```yaml
Name:         myapp-external-secret
Namespace:    default
Labels:       <none>
Annotations:  <none>
API Version:  external-secrets.io/v1
Kind:         ExternalSecret
Metadata:
  Creation Timestamp:  2027-01-01T12:48:15Z
  Finalizers:
    externalsecrets.external-secrets.io/externalsecret-cleanup
  Generation:        1
  Resource Version:  88671
  UID:               d844261e-f086-454a-a122-8b70f62e1028
Spec:
  Data:
    Remote Ref:
      Key:           myapp
      Property:      db_password
    Secret Key:      DB_PASSWORD
  Refresh Interval:  15s
  Secret Store Ref:
    Kind:  SecretStore
    Name:  vault-backend
  Target:
    Creation Policy:  Owner
    Deletion Policy:  Retain
    Name:             myapp-k8s-secret
Status:
  Binding:
    Name:  myapp-k8s-secret
  Conditions:
    Last Transition Time:   2027-01-01T13:31:44Z
    Message:                secret synced
    Reason:                 SecretSynced
    Status:                 True
    Type:                   Ready
  Refresh Time:             2027-01-01T13:48:15Z
  Synced Resource Version:  1-cb003deb1f775d47940fe8064cd3e70cddea287d620a74e457678903
```
```text
Events:
  Type     Reason        Age                 From              Message
  ----     ------        ----                ----              -------
  Warning  UpdateFailed  23m (x14 over 60m)  external-secrets  could not get secret data from provider
  Normal   Created       16m                 external-secrets  secret created
```

```cmd
minikube.exe kubectl -- get secret myapp-k8s-secret
```
```text
NAME               TYPE     DATA   AGE
myapp-k8s-secret   Opaque   1      20m
```

```cmd
minikube.exe kubectl -- get secret myapp-k8s-secret -o jsonpath="{.data.DB_PASSWORD}" | base64 -d -
```
```text
supersecret123
```
create pod using the same:
```yaml
---
apiVersion: v1
kind: Pod
metadata:
  name: secret-reader-pod
  namespace: default
spec:
  containers:
    - name: test-container
      image: busybox
      command: ["/bin/sh", "-c", "echo My password is: $MY_APP_PASSWORD && sleep 3600"]
      env:
        - name: MY_APP_PASSWORD
          valueFrom:
            secretKeyRef:
              name: myapp-k8s-secret
              key: DB_PASSWORD

```

```cmd
minikube.exe kubectl -- apply -f pod.yaml
```
```
pod/secret-reader-pod created
```
```cmd
minikube.exe kubectl -- logs secret-reader-pod
```

```text
My password is: supersecret123
```
to store password in the file change the pod:

```diff
diff --git a/basic-vault-k8/pod.yaml b/basic-vault-k8/pod.yaml
index 28e2ff1a..169a6ae6 100644
--- a/basic-vault-k8/pod.yaml
+++ b/basic-vault-k8/pod.yaml
@@ -8,11 +8,19 @@ spec:
   containers:
     - name: test-container
       image: busybox
-      command: ["/bin/sh", "-c", "echo My password is: $MY_APP_PASSWORD && sleep 3600"]
-      env:
-        - name: MY_APP_PASSWORD
-          valueFrom:
-            secretKeyRef:
-              name: myapp-k8s-secret
-              key: DB_PASSWORD
+      command:
+        - /bin/sh
+        - -c
+        - |
+          echo "My password is:"
+          cat /etc/secrets/DB_PASSWORD
+          sleep 3600
+      volumeMounts:
+        - name: app-secrets
+          mountPath: /etc/secrets
+          readOnly: true
+  volumes:
+    - name: app-secrets
+      secret:
+        secretName: myapp-k8s-secret

```


```cmd
minikube.exe kubectl delete pod secret-reader-pod
```
(wait):
```text
pod "secret-reader-pod" deleted from default namespace
```
```cmd
minikube.exe kubectl -- apply -f pod.yaml
```
```text
pod/secret-reader-pod created
```

```cmd
minikube.exe kubectl -- logs secret-reader-pod
```
```text
My password is:
```
apparently is blank


> NOTE: need to destroy and recreate. if apply over

```cmd
minikube.exe kubectl -- apply -f pod.yaml
```
```text
The Pod "secret-reader-pod" is invalid: spec: Forbidden: pod updates may not change fields other than `spec.containers[*].image`,`spec.initContainers[*].image`,`spec.activeDeadlineSeconds`,`spec.tolerations` (only additions to existing tolerations),`spec.terminationGracePeriodSeconds` (allow it to be set to 1 if it was previously negative)
@@ -1,5 +1,44 @@
 {
  "Volumes": [
+  {
+   "Name": "app-secrets",
+   "HostPath": null,
+   "EmptyDir": null,
+   "GCEPersistentDisk": null,
+   "AWSElasticBlockStore": null,
+   "GitRepo": null,
+   "Secret": {
+    "SecretName": "myapp-k8s-secret",
+    "Items": null,
+    "DefaultMode": 420,
+    "Optional": null,
+    "DefaultUser": null
+   },
+   "NFS": null,
+   "ISCSI": null,
+   "Glusterfs": null,
+   "PersistentVolumeClaim": null,
+   "RBD": null,
+   "FlexVolume": null,
+   "Cinder": null,
+   "CephFS": null,
+   "Flocker": null,
+   "DownwardAPI": null,
+   "FC": null,
+   "AzureFile": null,
+   "ConfigMap": null,
+   "VsphereVolume": null,
+   "Quobyte": null,
+   "AzureDisk": null,
+   "PhotonPersistentDisk": null,
+   "Projected": null,
+   "PortworxVolume": null,
+   "ScaleIO": null,
+   "StorageOS": null,
+   "CSI": null,
+   "Ephemeral": null,
+   "Image": null
+  },
   {
    "Name": "kube-api-access-d8bsn",
    "HostPath": null,
@@ -100,29 +139,13 @@
    "Command": [
     "/bin/sh",
     "-c",
-    "echo My password is: $MY_APP_PASSWORD \u0026\u0026 sleep 3600"
+    "echo \"My password is:\"\ncat /etc/secrets/DB_PASSWORD\nsleep 3600\n"
    ],
    "Args": null,
    "WorkingDir": "",
    "Ports": null,
    "EnvFrom": null,
-   "Env": [
-    {
-     "Name": "MY_APP_PASSWORD",
-     "Value": "",
-     "ValueFrom": {
-      "FieldRef": null,
-      "ResourceFieldRef": null,
-      "ConfigMapKeyRef": null,
-      "SecretKeyRef": {
-       "Name": "myapp-k8s-secret",
-       "Key": "DB_PASSWORD",
-       "Optional": null
-      },
-      "FileKeyRef": null
-     }
-    }
-   ],
+   "Env": null,
    "Resources": {
     "Limits": null,
     "Requests": null,
@@ -132,6 +155,16 @@
    "RestartPolicy": null,
    "RestartPolicyRules": null,
    "VolumeMounts": [
+    {
+     "Name": "app-secrets",
+     "ReadOnly": true,
+     "RecursiveReadOnly": null,
+     "MountPath": "/etc/secrets",
+     "SubPath": "",
+     "MountPropagation": null,
+     "SubPathExpr": "",
+     "BindMountOptions": null
+    },
     {
      "Name": "kube-api-access-d8bsn",
      "ReadOnly": true,

```
alternatively use pod yaml to identify

```cmd
minikube.exe kubectl -- delete -f pod.yaml
minikube.exe kubectl -- apply -f pod.yaml
```
To find out why blank:

verify the Kubernetes Secret
```cmd
minikube.exe kubectl -- get secret myapp-k8s-secret
```
```text
NAME               TYPE     DATA   AGE
myapp-k8s-secret   Opaque   1      36m
```
```cmd
minikube.exe kubectl -- get secret myapp-k8s-secret -o jsonpath="{.data}"
```
```text
{"DB_PASSWORD":"c3VwZXJzZWNyZXQxMjM="}
```

```sh
echo -n "c3VwZXJzZWNyZXQxMjM=" | base64 -d -
```
```text
supersecret123
```

inspect from the pod
```cmd
minikube.exe kubectl -- exec secret-reader-pod -- ls -la /etc/secrets

```
```text
total 4
drwxrwxrwt    3 root     root           100 Jan  1 14:05 .
drwxr-xr-x    1 root     root          4096 Jan  1 14:05 ..
drwxr-xr-x    2 root     root            60 Jan  1 14:05 ..2027_01_01_14_05_21.2167513253
lrwxrwxrwx    1 root     root            32 Jan  1 14:05 ..data -> ..2027_01_01_14_05_21.2167513253
lrwxrwxrwx    1 root     root            18 Jan  1 14:05 DB_PASSWORD -> ..data/DB_PASSWORD
```

```cmd
minikube.exe kubectl -- exec secret-reader-pod -- cat /etc/secrets/DB_PASSWORD
```
```text
supersecret123
```
re-check

```cmd
minikube.exe kubectl -- get externalsecret myapp-external-secret
```
```text
NAME                    STORETYPE     STORE           REFRESH INTERVAL   STATUS         READY   LAST SYNC
myapp-external-secret   SecretStore   vault-backend   15s                SecretSynced   True    8s
```
repeat the logs command to confirm still blank.


why the original container startup command produced a blank log ?

There is one particularly useful detail in your observations:
- kubectl exec ... cat runs a new process inside the already-running container.
- kubectl logs displays the output of the container's original PID 1 process.
- These are two different execution paths.


```cmd
minikube.exe kubectl -- get pod secret-reader-pod -o jsonpath="{.spec.containers[0].command}"
```
```sh
["/bin/sh","-c","echo \"My password is:\"\ncat /etc/secrets/DB_PASSWORD\nsleep 3600\n"]
```

```cmd
minikube.exe kubectl -- get pod secret-reader-pod
```
```text
NAME                READY   STATUS    RESTARTS   AGE
secret-reader-pod   1/1     Running   0          12m

```

```cmd
minikube.exe kubectl -- apply -f pod-diagnostics.yaml
```
```text
pod/secret-reader-debug created
```

```cmd
minikube.exe kubectl -- logs secret-reader-debug
```
```text
STARTING
Directory contents:
total 4
drwxrwxrwt    3 root     root           100 Jan  1 14:18 .
drwxr-xr-x    1 root     root          4096 Jan  1 14:18 ..
drwxr-xr-x    2 root     root            60 Jan  1 14:18 ..2027_01_01_14_18_57.3616785117
lrwxrwxrwx    1 root     root            32 Jan  1 14:18 ..data -> ..2027_01_01_14_18_57.3616785117
lrwxrwxrwx    1 root     root            18 Jan  1 14:18 DB_PASSWORD -> ..data/DB_PASSWORD
Reading password:
supersecret123FINISHED
```
change the sick pod spec once again

```diff
--- a/basic-vault-k8/pod.yaml
+++ b/basic-vault-k8/pod.yaml
@@ -12,8 +12,13 @@ spec:
         - /bin/sh
         - -c
         - |
-          echo "My password is:"
+          echo "STEP 1: shell started"
+          echo "STEP 2: checking file"
+          ls -l /etc/secrets/DB_PASSWORD
+          echo "STEP 3: reading file"
           cat /etc/secrets/DB_PASSWORD
+          echo
+          echo "STEP 4: finished reading"
           sleep 3600
       volumeMounts:
         - name: app-secrets
```

it appears the issue is no longer observed:



```cmd
minikube.exe kubectl -- delete pod secret-reader-pod
```
```text
pod "secret-reader-pod" deleted from default namespace

```

```cmd

minikube.exe kubectl -- apply -f pod.yaml
```
```text
pod/secret-reader-pod created

```

```cmd
minikube.exe kubectl -- logs secret-reader-pod
```
```text
STEP 1: shell started
STEP 2: checking file
lrwxrwxrwx    1 root     root            18 Jan  1 14:29 /etc/secrets/DB_PASSWORD -> ..data/DB_PASSWORD
STEP 3: reading file
supersecret123
STEP 4: finished reading
```
### Next Step

rotating the Kubernetes Secret using Vault UI while the pod remains running

![Capture Edit Secret](screenshots/capture-vault-ui-edit.png)

```cmd
minikube.exe kubectl -- exec  secret-reader-pod -- cat /etc/secrets/DB_PASSWORD
```
```text
supersecrer456
```

### Background

|CRD|Resource|
|---|-------------------|
|`externalsecrets.external-secrets.io`|ExternalSecret|
|`secretstores.external-secrets.io`|SecretStore|
|`clustersecretstores.external-secrets.io`|ClusterSecretStore|



### See Also

 * [ESO Getting Started and Installation](https://external-secrets.io/latest/introduction/getting-started)
 * External Secrets Helm Chart [spec](https://artifacthub.io/packages/helm/external-secrets-operator/external-secrets)

---
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)
