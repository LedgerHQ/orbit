# orbit
Making JSON-RPC requests go around smoothly

## Development

This project uses sbt 2.0.12 and requires Java 17 or newer. Run `sbt testFull` to execute the full test suite (`test` only runs tests whose inputs changed under sbt 2).

Dependencies are resolved from JFrog. Create an access token in https://jfrog.ledgerlabs.net, then export it before running sbt:

```shell
export JFROG_USER=<your JFrog username>
export JFROG_TOKEN=<your JFrog access token>
```
