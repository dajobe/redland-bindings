require 'test/unit'
require 'rbconfig'

# The check-ruby rule of the Makefile must fail when a test file fails,
# whatever its exit status is
class TestCheckRule < Test::Unit::TestCase

  # The flags of the make that runs this test do not apply to this one
  ENVIRONMENT = {'MAKEFLAGS'=>nil,'MFLAGS'=>nil,'GNUMAKEFLAGS'=>nil,'MAKELEVEL'=>nil}

  def setup
    omit('not run in the build directory') if not File.exist?('Makefile')
  end

  # Run the rule on one test file that exits with the given status.  Returns
  # true if make succeeded, and what it printed.
  def check(status)
    command = [ENVIRONMENT.merge('EXIT_STATUS'=>status.to_s),
               ENV['MAKE'] || 'make','check-ruby',"RUBY=#{RbConfig.ruby}",
               'RUBY_TEST_FILES=exit_status.rb','CLEANFILES=',
               {:err=>[:child,:out]}]
    output = IO.popen(command){|io| io.read}
    return $?.success?,output
  end

  def test_pass()
    success,output = check(0)
    assert(success,output)
    assert(output.include?('ok'),output)
  end

  def test_fail()
    [1,2,3].each do |status|
      success,output = check(status)
      assert(!success,"status #{status} passed: #{output}")
      assert(output.include?("FAILED returned status #{status}"),output)
      assert(output.include?('FAILED tests: exit_status.rb'),output)
    end
  end

end
