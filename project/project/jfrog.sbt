credentials += Credentials(
  "Artifactory Realm",
  "jfrog.ledgerlabs.net",
  sys.env("JFROG_USER"),
  sys.env("JFROG_TOKEN")
)
