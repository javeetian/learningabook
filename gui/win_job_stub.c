/* Windows Job Object helpers: attach a spawned plugin process to a job with
   KILL_ON_JOB_CLOSE so child processes are terminated when the plugin stops or
   the host exits. On non-Windows platforms these are stubs. */

#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <stdint.h>

#ifdef _WIN32
#include <windows.h>
#include <stdint.h>

CAMLprim value caml_job_attach_pid(value v_pid) {
  CAMLparam1(v_pid);
  CAMLlocal1(v_res);
  DWORD pid = (DWORD)Int_val(v_pid);
  HANDLE job = CreateJobObjectW(NULL, NULL);
  int64_t handle_val = 0;
  if (job) {
    JOBOBJECT_EXTENDED_LIMIT_INFORMATION info;
    ZeroMemory(&info, sizeof(info));
    info.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
    if (SetInformationJobObject(job, JobObjectExtendedLimitInformation,
                                &info, sizeof(info))) {
      HANDLE proc = OpenProcess(PROCESS_SET_QUOTA | PROCESS_TERMINATE,
                                FALSE, pid);
      if (proc) {
        if (AssignProcessToJobObject(job, proc)) {
          handle_val = (int64_t)(intptr_t)job;
        }
        CloseHandle(proc);
      }
    }
    if (handle_val == 0) {
      CloseHandle(job);
    }
  }
  v_res = caml_copy_int64(handle_val);
  CAMLreturn(v_res);
}

CAMLprim value caml_job_close(value v_handle) {
  int64_t h = Int64_val(v_handle);
  if (h != 0) {
    CloseHandle((HANDLE)(intptr_t)h);
  }
  return Val_unit;
}

CAMLprim value caml_job_terminate(value v_handle) {
  int64_t h = Int64_val(v_handle);
  if (h != 0) {
    TerminateJobObject((HANDLE)(intptr_t)h, 1);
  }
  return Val_unit;
}

#else

CAMLprim value caml_job_attach_pid(value v_pid) {
  (void)v_pid;
  return caml_copy_int64(0);
}

CAMLprim value caml_job_close(value v_handle) {
  (void)v_handle;
  return Val_unit;
}

CAMLprim value caml_job_terminate(value v_handle) {
  (void)v_handle;
  return Val_unit;
}

#endif
