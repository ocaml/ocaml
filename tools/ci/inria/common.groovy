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

/* Run one configuration of buildConfigurations, on the machine allocated
   by the caller: run the command of args, with the environment variable
   flambda set to the given value unless it is null, and send the e-mail
   described below if it fails. Internal: only called by
   buildConfigurations. */

def buildConfiguration(Map args, String machine, String flambda) {
  checkout(scm)
  def environment = (flambda == null) ? [] : ["flambda=${flambda}"]
  def name = (flambda == null)
    ? "label=${machine}"
    : "flambda=${flambda},label=${machine}"
  /* Name of the attached log, for instance
     build-123-ocaml-linux-64-clambda.log: build number, machine, then
     flambda or clambda, omitted when flambda is not set */
  def middleEnd = (flambda == null) ? ''
    : (flambda == 'true') ? '-flambda' : '-clambda'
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
    def flambdaPart = (flambda == null) ? '' : " for flambda=${flambda}"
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

/* Run a command on every online machine of a label, once for each value
   of flambda, all in parallel. Each run is called a configuration and is
   named after its machine and its value of flambda, for instance
   flambda=false,label=ocaml-linux-64.

   Arguments:
   - job: name of the job, used in the subject of the e-mails;
   - branch: branch being built (for instance origin/trunk);
   - label: label of the machines to use (offline machines are skipped);
   - flambda: list of values for the flambda environment variable, or
     null if the command does not use it;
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
  def flambdaValues = args.flambda ?: [null]
  /* configurations maps the name of each configuration to a closure
     that runs it: the loop only creates the closures, parallel then
     runs them all at the same time, showing each under its name */
  def configurations = [:]
  for (machine in machines) {
    for (flambda in flambdaValues) {
      /* Fresh variables, so that each closure gets its own values */
      def theMachine = machine
      def theFlambda = flambda
      def name = (theFlambda == null)
        ? "label=${theMachine}"
        : "flambda=${theFlambda},label=${theMachine}"
      configurations[name] = {
        node(theMachine) {
          buildConfiguration(args, theMachine, theFlambda)
        }
      }
    }
  }
  parallel(configurations)
}

/* The load step returns the value of the last statement: returning this
   gives the Jenkinsfile that loads this file access to its functions */
return this
