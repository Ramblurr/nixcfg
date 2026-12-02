$want[0] as $want
| [.data.activeTargets[] | {job: .labels.job, address: (.scrapeUrl | capture("^https?://(?<a>[^/]+)").a), labels}] as $targets
| def addresses($job): [$targets[] | select(.job == $job) | .address];
  def hostAddress($host): if $want.primHosts[$host] then $want.primHosts[$host] else "\($host).mgmt.\($want.domain)" end;
  def mgmtHost($address):
    ($address | split(":")) as $parts
    | ($parts[0] | rtrimstr(".mgmt." + $want.domain)) as $host
    | ($want.primHosts | to_entries | map(select(.value == $parts[0])) | first | .key) as $primHost
    | if $primHost then {host: $primHost, port: ($parts[1] | tonumber)}
      elif $host != $parts[0] and ($host | test("^[^.]+$")) then {host: $host, port: ($parts[1] | tonumber)}
      else null end;
  def hosts($job): [addresses($job)[] | mgmtHost(.) | .host // "unparsed"] | unique;
  ($want.monitoredHosts | unique) as $monitored
| [
    ($want.exporterPorts | to_entries[] | .key as $job | .value as $port
      | if addresses($job) == [] then "\($job): no active target"
        else addresses($job)[] | select((mgmtHost(.) | .port) != $port)
          | "\($job): \(.) is not a host's mgmt name on exporter port \($port)" end),
    ($want.hostJobs[] | select(hosts(.) != $monitored)
      | "\(.): scrapes \(hosts(.)), but must scrape exactly the monitored hosts \($monitored)"),
    ($want.zreplSources[] | . as $host | ("zrepl_" + $host) as $job
      | select(addresses($job) != ["\(hostAddress($host)):\($want.zreplPort)"])
      | "\($job): scrapes \(addresses($job)), not \($host)'s zrepl metrics port \($want.zreplPort)"),
    (select(addresses("zrepl_rsyncnet") != [$want.rsyncnetRelay])
      | "zrepl_rsyncnet: scrapes \(addresses("zrepl_rsyncnet")), not Mali's rsync.net metrics relay \($want.rsyncnetRelay)"),
    ($want.zreplSources[] | ("zrepl_" + .) as $job | select(addresses($job) | index($want.rsyncnetRelay))
      | "zrepl_rsyncnet: relay \($want.rsyncnetRelay) is also \($job)'s endpoint"),
    ($want.upsAndBmcHost | to_entries[] | select(hosts(.key) != [.value])
      | "\(.key): scrapes \(hosts(.key)), not \(.value)"),
    ($want.localAddresses | to_entries[] | select(addresses(.key) != [.value])
      | "\(.key): scrapes \(addresses(.key)), not \(.value)"),
    ($want.selectors[] | . as $selector
      | select(any($targets[]; .labels as $labels | all($selector | to_entries[]; $labels[.key] == .value)) | not)
      | "no active target carries the labels \($selector) that the backup alerts select")
  ]
