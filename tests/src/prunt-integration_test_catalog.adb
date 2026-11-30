--  Part of the Prunt Motion Controller
--
--  Copyright (C) 2026 Liam Powell (liam@prunt3d.com)
--
--  Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated
--  documentation files (the "Software"), to deal in the Software without restriction, including without limitation the
--  rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to
--  permit persons to whom the Software is furnished to do so, subject to the following conditions:
--
--  The above copyright notice and this permission notice (including the next paragraph) shall be included in all
--  copies or substantial portions of the Software.
--
--  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO
--  THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
--  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
--  TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
--  SOFTWARE.
--------------------------------------------------

pragma Extensions_Allowed (On);

with Ada.Characters.Handling;
with Ada.Directories;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;

package body Prunt.Integration_Test_Catalog is

   type Scenario_Definition is record
      Name : Unbounded_String;
      Path : Unbounded_String;
   end record;

   Scenarios : constant array (Positive range <>) of Scenario_Definition :=
     [(To_Unbounded_String ("integration.simple_linear_move"),
       To_Unbounded_String ("integration_scenarios/simple_linear_move.json")),
      (To_Unbounded_String ("integration.cancel_mid_move"),
       To_Unbounded_String ("integration_scenarios/cancel_mid_move.json")),
      (To_Unbounded_String ("integration.cancel_during_heater_wait"),
       To_Unbounded_String ("integration_scenarios/cancel_during_heater_wait.json")),
      (To_Unbounded_String ("integration.cancel_with_full_planner_queue"),
       To_Unbounded_String ("integration_scenarios/cancel_with_full_planner_queue.json")),
      (To_Unbounded_String ("integration.pause_resume_with_full_planner_queue"),
       To_Unbounded_String ("integration_scenarios/pause_resume_with_full_planner_queue.json")),
      (To_Unbounded_String ("integration.config_save_with_full_planner_queue"),
       To_Unbounded_String ("integration_scenarios/config_save_with_full_planner_queue.json")),
      (To_Unbounded_String ("integration.cancel_during_resume_slew"),
       To_Unbounded_String ("integration_scenarios/cancel_during_resume_slew.json")),
      (To_Unbounded_String ("integration.cancel_idle_after_set_to_value_homing"),
       To_Unbounded_String ("integration_scenarios/cancel_idle_after_set_to_value_homing.json")),
      (To_Unbounded_String ("integration.cancel_then_move"),
       To_Unbounded_String ("integration_scenarios/cancel_then_move.json")),
      (To_Unbounded_String ("integration.cancel_then_pause"),
       To_Unbounded_String ("integration_scenarios/cancel_then_pause.json")),
      (To_Unbounded_String ("integration.cancel_during_park"),
       To_Unbounded_String ("integration_scenarios/cancel_during_park.json")),
      (To_Unbounded_String ("integration.cancel_during_park_return"),
       To_Unbounded_String ("integration_scenarios/cancel_during_park_return.json")),
      (To_Unbounded_String ("integration.cancel_during_resume_reheat"),
       To_Unbounded_String ("integration_scenarios/cancel_during_resume_reheat.json")),
      (To_Unbounded_String ("integration.cancel_during_resume_extrusion_wait"),
       To_Unbounded_String ("integration_scenarios/cancel_during_resume_extrusion_wait.json")),
      (To_Unbounded_String ("integration.cancel_idle_then_move"),
       To_Unbounded_String ("integration_scenarios/cancel_idle_then_move.json")),
      (To_Unbounded_String ("integration.cancel_idle_then_flush"),
       To_Unbounded_String ("integration_scenarios/cancel_idle_then_flush.json")),
      (To_Unbounded_String ("integration.heater_event"),
       To_Unbounded_String ("integration_scenarios/heater_event.json")),
      (To_Unbounded_String ("integration.control_motion"),
       To_Unbounded_String ("integration_scenarios/control_motion.json")),
      (To_Unbounded_String ("integration.control_heater_target"),
       To_Unbounded_String ("integration_scenarios/control_heater_target.json")),
      (To_Unbounded_String ("integration.control_beside_file"),
       To_Unbounded_String ("integration_scenarios/control_beside_file.json")),
      (To_Unbounded_String ("integration.control_motion_needs_idle"),
       To_Unbounded_String ("integration_scenarios/control_motion_needs_idle.json")),
      (To_Unbounded_String ("integration.control_live_scales"),
       To_Unbounded_String ("integration_scenarios/control_live_scales.json")),
      (To_Unbounded_String ("integration.control_homing_unscaled"),
       To_Unbounded_String ("integration_scenarios/control_homing_unscaled.json")),
      (To_Unbounded_String ("integration.control_flow_headroom"),
       To_Unbounded_String ("integration_scenarios/control_flow_headroom.json")),
      (To_Unbounded_String ("integration.fans"), To_Unbounded_String ("integration_scenarios/fans.json")),
      (To_Unbounded_String ("integration.fans.always_on"),
       To_Unbounded_String ("integration_scenarios/fans_always_on.json")),
      (To_Unbounded_String ("integration.dwell"), To_Unbounded_String ("integration_scenarios/dwell.json")),
      (To_Unbounded_String ("integration.dwell_unhomed_axis_outside_workspace"),
       To_Unbounded_String ("integration_scenarios/dwell_unhomed_axis_outside_workspace.json")),
      (To_Unbounded_String ("integration.user_wait_continue"),
       To_Unbounded_String ("integration_scenarios/user_wait_continue.json")),
      (To_Unbounded_String ("integration.user_wait_time_limit"),
       To_Unbounded_String ("integration_scenarios/user_wait_time_limit.json")),
      (To_Unbounded_String ("integration.cancel_during_user_wait"),
       To_Unbounded_String ("integration_scenarios/cancel_during_user_wait.json")),
      (To_Unbounded_String ("integration.motion_pause_during_user_wait"),
       To_Unbounded_String ("integration_scenarios/motion_pause_during_user_wait.json")),
      (To_Unbounded_String ("integration.estimate_user_wait"),
       To_Unbounded_String ("integration_scenarios/estimate_user_wait.json")),
      (To_Unbounded_String ("integration.motion_with_heater_event"),
       To_Unbounded_String ("integration_scenarios/motion_with_heater_event.json")),
      (To_Unbounded_String ("integration.motion_rapid_move"),
       To_Unbounded_String ("integration_scenarios/motion_rapid_move.json")),
      (To_Unbounded_String ("integration.motion_modal_state"),
       To_Unbounded_String ("integration_scenarios/motion_modal_state.json")),
      (To_Unbounded_String ("integration.motion_arcs"),
       To_Unbounded_String ("integration_scenarios/motion_arcs.json")),
      (To_Unbounded_String ("integration.motion_max_delta_per_command"),
       To_Unbounded_String ("integration_scenarios/motion_max_delta_per_command.json")),
      (To_Unbounded_String ("integration.motion_pressure_advance_catch_up"),
       To_Unbounded_String ("integration_scenarios/motion_pressure_advance_catch_up.json")),
      (To_Unbounded_String ("integration.delta_shared_homing_switch"),
       To_Unbounded_String ("integration_scenarios/delta_shared_homing_switch.json")),
      (To_Unbounded_String ("integration.homing_delta_workspace_above_zero"),
       To_Unbounded_String ("integration_scenarios/homing_delta_workspace_above_zero.json")),
      (To_Unbounded_String ("integration.homing_delta_full_fast_travel"),
       To_Unbounded_String ("integration_scenarios/homing_delta_full_fast_travel.json")),
      (To_Unbounded_String ("integration.emergency_stop_during_homing"),
       To_Unbounded_String ("integration_scenarios/emergency_stop_during_homing.json")),
      (To_Unbounded_String ("integration.emergency_stop_unconfirmed"),
       To_Unbounded_String ("integration_scenarios/emergency_stop_unconfirmed.json")),
      (To_Unbounded_String ("integration.emergency_stop_after_reload_request"),
       To_Unbounded_String ("integration_scenarios/emergency_stop_after_reload_request.json")),
      (To_Unbounded_String ("integration.homing_unhomed_axis_outside_workspace"),
       To_Unbounded_String ("integration_scenarios/homing_unhomed_axis_outside_workspace.json")),
      (To_Unbounded_String ("integration.homing_move_to_after_out_of_bounds"),
       To_Unbounded_String ("integration_scenarios/homing_move_to_after_out_of_bounds.json")),
      (To_Unbounded_String ("integration.homing_targets_outside_workspace_config_error"),
       To_Unbounded_String ("integration_scenarios/homing_targets_outside_workspace_config_error.json")),
      (To_Unbounded_String ("integration.motion_saved_positions"),
       To_Unbounded_String ("integration_scenarios/motion_saved_positions.json")),
      (To_Unbounded_String ("integration.motion_retraction_scaling"),
       To_Unbounded_String ("integration_scenarios/motion_retraction_scaling.json")),
      (To_Unbounded_String ("integration.motion_auto_retract"),
       To_Unbounded_String ("integration_scenarios/motion_auto_retract.json")),
      (To_Unbounded_String ("integration.motion_retract_recover"),
       To_Unbounded_String ("integration_scenarios/motion_retract_recover.json")),
      (To_Unbounded_String ("integration.motion_zero_distance_retract"),
       To_Unbounded_String ("integration_scenarios/motion_zero_distance_retract.json")),
      (To_Unbounded_String ("integration.motion_z_lift_only_retract"),
       To_Unbounded_String ("integration_scenarios/motion_z_lift_only_retract.json")),
      (To_Unbounded_String ("integration.motion_e_only_retract"),
       To_Unbounded_String ("integration_scenarios/motion_e_only_retract.json")),
      (To_Unbounded_String ("integration.motion_e_rebase_at_stop"),
       To_Unbounded_String ("integration_scenarios/motion_e_rebase_at_stop.json")),
      (To_Unbounded_String ("integration.motion_e_rebase_cancel_mid_move"),
       To_Unbounded_String ("integration_scenarios/motion_e_rebase_cancel_mid_move.json")),
      (To_Unbounded_String ("integration.motion_bad_direct_commands"),
       To_Unbounded_String ("integration_scenarios/motion_bad_direct_commands.json")),
      (To_Unbounded_String ("integration.motion_out_of_bounds_moves"),
       To_Unbounded_String ("integration_scenarios/motion_out_of_bounds_moves.json")),
      (To_Unbounded_String ("integration.motion_pause_no_park"),
       To_Unbounded_String ("integration_scenarios/motion_pause_no_park.json")),
      (To_Unbounded_String ("integration.motion_pause_idle_no_park"),
       To_Unbounded_String ("integration_scenarios/motion_pause_idle_no_park.json")),
      (To_Unbounded_String ("integration.motion_pause_relative_park"),
       To_Unbounded_String ("integration_scenarios/motion_pause_relative_park.json")),
      (To_Unbounded_String ("integration.motion_pause_relative_lower_error"),
       To_Unbounded_String ("integration_scenarios/motion_pause_relative_lower_error.json")),
      (To_Unbounded_String ("integration.motion_pause_relative_upper_error"),
       To_Unbounded_String ("integration_scenarios/motion_pause_relative_upper_error.json")),
      (To_Unbounded_String ("integration.motion_pause_e_offset_config_error"),
       To_Unbounded_String ("integration_scenarios/motion_pause_e_offset_config_error.json")),
      (To_Unbounded_String ("integration.motion_pause_unhomed_axis_outside_workspace"),
       To_Unbounded_String ("integration_scenarios/motion_pause_unhomed_axis_outside_workspace.json")),
      (To_Unbounded_String ("integration.motion_pause_park_unhomed_axes"),
       To_Unbounded_String ("integration_scenarios/motion_pause_park_unhomed_axes.json")),
      (To_Unbounded_String ("integration.motion_pause_park_e_motor_off"),
       To_Unbounded_String ("integration_scenarios/motion_pause_park_e_motor_off.json")),
      (To_Unbounded_String ("integration.motion_pause_park_cold_extruder"),
       To_Unbounded_String ("integration_scenarios/motion_pause_park_cold_extruder.json")),
      (To_Unbounded_String ("integration.motion_pause_resume_waits_for_heater"),
       To_Unbounded_String ("integration_scenarios/motion_pause_resume_waits_for_heater.json")),
      (To_Unbounded_String ("integration.motion_pause_resume_waits_for_extrusion_temperature"),
       To_Unbounded_String ("integration_scenarios/motion_pause_resume_waits_for_extrusion_temperature.json")),
      (To_Unbounded_String ("integration.motion_pause_absolute_park"),
       To_Unbounded_String ("integration_scenarios/motion_pause_absolute_park.json")),
      (To_Unbounded_String ("integration.motion_pause_absolute_lowering_park"),
       To_Unbounded_String ("integration_scenarios/motion_pause_absolute_lowering_park.json")),
      (To_Unbounded_String ("integration.motion_pause_absolute_raise_park"),
       To_Unbounded_String ("integration_scenarios/motion_pause_absolute_raise_park.json")),
      (To_Unbounded_String ("integration.motion_pause_absolute_relative_z_park"),
       To_Unbounded_String ("integration_scenarios/motion_pause_absolute_relative_z_park.json")),
      (To_Unbounded_String ("integration.motor_auto_enable"),
       To_Unbounded_String ("integration_scenarios/motor_auto_enable.json")),
      (To_Unbounded_String ("integration.motor_drivers"),
       To_Unbounded_String ("integration_scenarios/motor_drivers.json")),
      (To_Unbounded_String ("integration.power_control"),
       To_Unbounded_String ("integration_scenarios/power_control.json")),
      (To_Unbounded_String ("integration.estimate_motion_file"),
       To_Unbounded_String ("integration_scenarios/estimate_motion_file.json")),
      (To_Unbounded_String ("integration.estimate_rejected_line"),
       To_Unbounded_String ("integration_scenarios/estimate_rejected_line.json")),
      (To_Unbounded_String ("integration.bare_tool_selection"),
       To_Unbounded_String ("integration_scenarios/bare_tool_selection.json")),
      (To_Unbounded_String ("integration.file_invalid_utf8_line"),
       To_Unbounded_String ("integration_scenarios/file_invalid_utf8_line.json")),
      (To_Unbounded_String ("integration.file_refused_while_running"),
       To_Unbounded_String ("integration_scenarios/file_refused_while_running.json")),
      (To_Unbounded_String ("integration.file_refused_during_final_heater_wait"),
       To_Unbounded_String ("integration_scenarios/file_refused_during_final_heater_wait.json")),
      (To_Unbounded_String ("integration.estimate_heater_wait"),
       To_Unbounded_String ("integration_scenarios/estimate_heater_wait.json")),
      (To_Unbounded_String ("integration.estimate_progress_refined"),
       To_Unbounded_String ("integration_scenarios/estimate_progress_refined.json")),
      (To_Unbounded_String ("integration.estimate_idle_file"),
       To_Unbounded_String ("integration_scenarios/estimate_idle_file.json")),
      (To_Unbounded_String ("integration.estimate_machine_name"),
       To_Unbounded_String ("integration_scenarios/estimate_machine_name.json")),
      (To_Unbounded_String ("integration.machine_name_check_after_rename"),
       To_Unbounded_String ("integration_scenarios/machine_name_check_after_rename.json")),
      (To_Unbounded_String ("integration.machine_name_check_mismatch"),
       To_Unbounded_String ("integration_scenarios/machine_name_check_mismatch.json")),
      (To_Unbounded_String ("integration.estimate_machine_name_mismatch"),
       To_Unbounded_String ("integration_scenarios/estimate_machine_name_mismatch.json")),
      (To_Unbounded_String ("integration.estimate_empty_file"),
       To_Unbounded_String ("integration_scenarios/estimate_empty_file.json")),
      (To_Unbounded_String ("integration.estimate_smart_plug_off"),
       To_Unbounded_String ("integration_scenarios/estimate_smart_plug_off.json")),
      (To_Unbounded_String ("integration.estimate_upload_replaced"),
       To_Unbounded_String ("integration_scenarios/estimate_upload_replaced.json"))];

   procedure Check_Scenario_Files is
      use Ada.Directories;

      Directory : constant String := "integration_scenarios";
      Search    : Search_Type;
      Item      : Directory_Entry_Type;
      Problems  : Unbounded_String;
   begin
      Start_Search (Search, Directory, "*.json", [Ordinary_File => True, others => False]);
      while More_Entries (Search) loop
         Get_Next_Entry (Search, Item);
         declare
            Path       : constant String := Directory & "/" & Simple_Name (Item);
            Registered : Boolean := False;
         begin
            for Scenario of Scenarios loop
               Registered := Registered or else To_String (Scenario.Path) = Path;
            end loop;
            if not Registered then
               Append (Problems, ASCII.LF & "  " & Path & " is not registered");
            end if;
         end;
      end loop;
      End_Search (Search);

      for Scenario of Scenarios loop
         if not Exists (To_String (Scenario.Path)) then
            Append (Problems, ASCII.LF & "  " & To_String (Scenario.Path) & " does not exist");
         end if;
      end loop;

      if Problems /= Null_Unbounded_String then
         raise Program_Error with "Integration scenario catalog is out of date:" & To_String (Problems);
      end if;
   end Check_Scenario_Files;

   function Find_Scenario_Path (Name : String) return String is
   begin
      for Scenario of Scenarios loop
         if To_String (Scenario.Name) = Name then
            return To_String (Scenario.Path);
         end if;
      end loop;

      raise Constraint_Error with "Unknown integration scenario: " & Name;
   end Find_Scenario_Path;

   function Matches_Filter (Name, Filter : String) return Boolean is
      use Ada.Characters.Handling;
   begin
      return Filter = "" or else Ada.Strings.Fixed.Index (To_Lower (Name), To_Lower (Filter)) /= 0;
   end Matches_Filter;

   function Scenario_Count return Natural is
   begin
      return Scenarios'Length;
   end Scenario_Count;

   function Scenario_Name (Index : Positive) return String is
   begin
      return To_String (Scenarios (Index).Name);
   end Scenario_Name;

end Prunt.Integration_Test_Catalog;
