let () =
  Harness.run
    [
      Proof_test.suite;
      Codec_test.suite;
      Calendar_test.suite;
      Contact_test.suite;
      Wire_test.suite;
      Household_test.suite;
      Rsvp_test.suite;
      Question_test.suite;
      Html_test.suite;
      Persistence_test.suite;
      Auth_test.suite;
      Attendance_test.suite;
      Welcome_test.suite;
    ]
