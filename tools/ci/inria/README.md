This directory contains the configuration files of the Jenkins jobs
used to test OCaml on Inria's continuous integration infrastructure.

Each subdirectory under `tools/ci/inria` corresponds to one CI job
and should contain at least a `Jenkinsfile` describing the pipeline
associated with this job(1). In addition, the job's directory can also
contain a `script` file specifying the commands used to actually execute
the job. Other files may be included as appropriate.

Some jobs run the same build on several machines in parallel (main,
for instance). Their Jenkinsfiles share the code of `common.groovy`,
which they load with the `load` step. The files directly in
`tools/ci/inria` are used by several jobs:
- `common.groovy`: a small library of functions loaded by these
  Jenkinsfiles (neither a Jenkins Shared Library nor a Pipeline by
  itself);
- `launch`: runs a command under the right architecture on macOS;
- `run-with-log`: runs the command of one machine of these jobs,
  keeping a copy of its output for the e-mail sent if it fails.

(1) Jenkins has two syntaxes for Jenkinsfiles, and each Jenkinsfile
says in a comment at its beginning which one it uses:
- the declarative syntax, documented at
  https://www.jenkins.io/doc/book/pipeline/syntax/
  It describes a pipeline in fixed sections (agent, options, stages,
  post). It suits jobs that run one script on one machine, and is used
  by those jobs.
- the scripted syntax, documented at
  https://www.jenkins.io/doc/book/pipeline/syntax/#scripted-pipeline
  It is ordinary Groovy code calling Pipeline steps. It is used by the
  jobs that run a build on several machines in parallel, because the
  list of their machines is only known when the build starts, which the
  fixed sections of the declarative syntax cannot express without
  embedding Groovy code in them. `common.groovy`, which they load, is
  written in the same way.
