$want[0] as $want
| [.data.activeTargets[] | {job: .labels.job, address: (.scrapeUrl | capture("^https?://(?<a>[^/]+)").a), labels}] as $targets
| def addresses($job): [$targets[] | select(.job == $job) | .address] | sort;
  def endpoint($host; $port): "\($want.hostEndpoints[$host]):\($port)";
  ($want.hostEndpoints | keys) as $monitored
| [
    ($want.hostJobs[] | . as $job
      | ([$monitored[] | endpoint(.; $want.exporterPorts[$job])]
         + (if $job == "node" then [$want.nodeOnlyEndpoints[] | "\(.):\($want.exporterPorts.node)"] else [] end)) as $expected
      | select(addresses($job) != ($expected | sort))
      | "\($job): scrapes \(addresses($job)), not exactly \($expected)"),
    ($want.upsAndBmcHost | to_entries[] | [endpoint(.value; $want.exporterPorts[.key])] as $expected
      | select(addresses(.key) != $expected)
      | "\(.key): scrapes \(addresses(.key)), not \($expected)"),
    (([$targets[].job | select(startswith("zrepl_") and . != "zrepl_rsyncnet")] | unique) as $zreplJobs
      | ($want.zreplSources | map("zrepl_" + .) | sort) as $expected
      | select($zreplJobs != $expected)
      | "zrepl jobs are \($zreplJobs), not exactly \($expected)"),
    ($want.zreplSources[] | . as $host | ("zrepl_" + $host) as $job
      | "\($want.zreplEndpoints[$host] // $want.hostEndpoints[$host]):\($want.zreplPort)" as $expected
      | select(addresses($job) != [$expected])
      | "\($job): scrapes \(addresses($job)), not \($host)'s zrepl metrics port \($want.zreplPort)"),
    (select(addresses("zrepl_rsyncnet") != [$want.rsyncnetRelay])
      | "zrepl_rsyncnet: scrapes \(addresses("zrepl_rsyncnet")), not Mali's rsync.net metrics relay \($want.rsyncnetRelay)"),
    ($want.zreplSources[] | ("zrepl_" + .) as $job | select(addresses($job) | index($want.rsyncnetRelay))
      | "zrepl_rsyncnet: relay \($want.rsyncnetRelay) is also \($job)'s endpoint"),
    ($want.jobAddresses | to_entries[] | select(addresses(.key) != [.value])
      | "\(.key): scrapes \(addresses(.key)), not \(.value)"),
    ($want.selectors[] | . as $selector
      | select(any($targets[]; .labels as $labels | all($selector | to_entries[]; $labels[.key] == .value)) | not)
      | "no active target carries the labels \($selector) that the backup alerts select")
  ]
