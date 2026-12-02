$want[0] as $want
| [.data.activeTargets[] | {job: .labels.job, address: .discoveredLabels.__address__, labels}] as $targets
| def addresses($job): [$targets[] | select(.job == $job) | .address];
  def mgmtHost($address):
    ($address | split(":")) as $parts
    | ($parts[0] | rtrimstr(".mgmt." + $want.domain)) as $host
    | if $host != $parts[0] and ($host | test("^[^.]+$")) then {host: $host, port: ($parts[1] | tonumber)} else null end;
  def hosts($job): [addresses($job)[] | mgmtHost(.) | .host // "unparsed"] | unique;
  (hosts($want.hostJobs[0])) as $monitored
| [
    ($want.exporterPorts | to_entries[] | .key as $job | .value as $port
      | if addresses($job) == [] then "\($job): no active target"
        else addresses($job)[] | select((mgmtHost(.) | .port) != $port)
          | "\($job): \(.) is not a host's mgmt name on exporter port \($port)" end),
    ($want.hostJobs[] | select(hosts(.) != $monitored or $monitored == [])
      | "\(.): scrapes \(hosts(.)), but host monitoring jobs must cover the same non-empty host set \($monitored)"),
    ($monitored[] | . as $host | ("zrepl_" + $host) as $job | select(addresses($job) != [])
      | select(addresses($job) != ["\($host).mgmt.\($want.domain):\($want.zreplPort)"])
      | "\($job): scrapes \(addresses($job)), not \($host)'s zrepl metrics port \($want.zreplPort)"),
    ($want.localAddresses | to_entries[] | select(addresses(.key) != [.value])
      | "\(.key): scrapes \(addresses(.key)), not \(.value)"),
    ($want.selectors[] | . as $selector
      | select(any($targets[]; .labels as $labels | all($selector | to_entries[]; $labels[.key] == .value)) | not)
      | "no active target carries the labels \($selector) that the backup alerts select")
  ]
