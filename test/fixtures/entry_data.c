/* EntryNotInExecLoad fixture: e_entry is redirected (-Wl,-e) to a variable in
 * writable data instead of executable code -- the mark a file infector leaves
 * when it repoints the entry. Analysis-only: it would fault if run. */
int infection_marker = 0;

int main(void) {
  return infection_marker;
}
