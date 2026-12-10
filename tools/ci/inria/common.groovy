/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*                           Sebastien Hinderer                           */
/*                                                                        */
/*   Copyright 2026 Institut National de Recherche en Informatique et     */
/*     en Automatique.                                                    */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

/* A small library of Groovy functions for the scripted Jenkinsfiles of
   Inria's CI, which load it with the load step (it is neither a Jenkins
   Shared Library nor a Pipeline by itself; see
   tools/ci/inria/README.md) */

/* Run one configuration of buildConfigurations, named name, on the
   machine allocated by the caller: run the command of args, with the
   environment variable flambda set to true if withFlambda is true, and
   send the e-mail described below if it fails. Internal: only called
   through addConfiguration. */

def buildConfiguration(Map args, String name, String machine,
                       boolean withFlambda) {
  checkout(scm)
  def environment = withFlambda ? ['flambda=true'] : []
  /* Name of the attached log, for instance
     build-123-ocaml-linux-64-flambda.log: build number, machine, then
     flambda when building with flambda */
  def middleEnd = withFlambda ? '-flambda' : ''
  def logName = "build-${env.BUILD_NUMBER}-${machine}${middleEnd}.log"
  try {
    withEnv(environment) {
      timeout(time: args.timeout, unit: 'MINUTES', activity: true) {
        /* The output is shown to Jenkins and kept in the file logName,
           in the ci directory of the temporary directory of the
           workspace; see tools/ci/inria/run-with-log */
        sh("""
          set +x
          ./tools/ci/inria/run-with-log '${logName}' '${args.command}'
        """)
      }
    }
  } catch (e) {
    def flambdaPart = withFlambda ? ' for flambda=true' : ''
    /* Attachments are looked for in the current directory */
    dir("${pwd(tmp: true)}/ci") {
      emailext(
        to: 'ocaml-ci-notifications@inria.fr',
        subject: "[${args.job}/${args.branch}] Build #${env.BUILD_NUMBER} " +
          "Failure on ${machine}${flambdaPart}",
        body: "Configuration ${name} of build #${env.BUILD_NUMBER} " +
          "of ${env.JOB_NAME} failed on ${args.branch}.\n\n" +
          'Its log is attached when available. Whole build:\n' +
          "${env.BUILD_URL}\n",
        attachmentsPattern: logName)
    }
    throw e
  }
}

/* Add to configurations a configuration that runs the command of args
   on machine, with flambda if withFlambda is true. Internal: only called
   by buildConfigurations. */

def addConfiguration(Map configurations, Map args, String machine,
                     boolean withFlambda) {
  def name = withFlambda ? "flambda=true,label=${machine}" : "label=${machine}"
  configurations[name] = {
    node(machine) {
      buildConfiguration(args, name, machine, withFlambda)
    }
  }
}

/* Run a command on every online machine of a label, all in parallel,
   and, if the flambda argument is given, run it again with the
   environment variable flambda set to true on those of these machines
   that also match the flambda argument. Each run is called a
   configuration and is named after its machine, for instance
   label=ocaml-linux-64 or flambda=true,label=ocaml-linux-64.

   Arguments:
   - job: name of the job, used in the subject of the e-mails;
   - branch: branch being built (for instance origin/trunk);
   - label: label of the machines to use (offline machines are skipped);
   - flambda: label expression giving which machines of label also
     build with flambda, as described above, for instance 'flambda' or
     the name of a machine; if it is missing, no configuration builds
     with flambda; the other configurations do not set the flambda
     variable;
   - command: shell command to run in the root of the source tree
     (without single quotes);
   - timeout: number of minutes without any output after which a
     configuration is stopped and fails.
   All arguments but flambda are required. The build fails if one of them
   is missing, or if no machine of the label is online.

   Each configuration that fails sends an e-mail to
   ocaml-ci-notifications@inria.fr, with its own log attached. The build
   fails if at least one configuration fails.

   This is the function the Jenkinsfiles call. */

def buildConfigurations(Map args) {
  for (required in ['job', 'branch', 'label', 'command', 'timeout']) {
    if (args[required] == null) {
      error("buildConfigurations: missing argument ${required}")
    }
  }
  def machines = nodesByLabel(label: args.label)
  if (machines.isEmpty()) {
    error("No online machine with label ${args.label}")
  }
  /* configurations maps the name of each configuration to a closure
     that runs it: the loops only create the closures, parallel then
     runs them all at the same time, showing each under its name */
  def configurations = [:]
  for (machine in machines) {
    addConfiguration(configurations, args, machine, false)
  }
  if (args.flambda != null) {
    def flambdaLabel = "${args.label} && (${args.flambda})"
    for (machine in nodesByLabel(label: flambdaLabel)) {
      addConfiguration(configurations, args, machine, true)
    }
  }
  parallel(configurations)
}

/* The load step returns the value of the last statement: returning this
   gives the Jenkinsfile that loads this file access to its functions */
return this
