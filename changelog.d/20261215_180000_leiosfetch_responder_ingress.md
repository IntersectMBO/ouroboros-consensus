### Patch

- Keep the LeiosFetch initiator's ingress limit unchanged at 66 MB. Reduce
  only the responder's limit, from 66 MB to 1 MB, allowing for an honest
  downstream peer's pipelined requests.
