! Copyright (c) 2023-2026, The Regents of the University of California
! Terms of use are as specified in LICENSE.txt

program simplenet_fiats
  !! Define a neural network with no hidden layers and with
  !! output tensor components matching the corresponding input
  !! tensor components. Perform inference and print results.
  use iso_fortran_env, only : output_unit
  use julienne_m, only : string_t, csv
  use fiats_m, only : neural_network_t, tensor_t
  implicit none
                      ! nodes per layer:
  integer, parameter :: nodes(*) = [5, 5]
  integer, parameter :: m = maxval(nodes), n = size(nodes)
  integer i, j

  associate( & ! w: identity-matrix weights, b: zero biases
     w       => [([(merge(1., 0., i==j), i=1,m)], j=1,m)] &
    ,b       => [(0., i=1,m)]                             &
    ,in_data => tensor_t([0., 1., 2., 3., 4.])            &
  )
    associate( & ! construct neural network:
      simple_net => neural_network_t(    &
        nodes    = nodes                 &
       ,weights  = reshape(w, [m,m,n-1]) &
       ,biases   = reshape(b, [m,n-1])   &  ! network name:
       ,metadata = [                string_t("simplenet") &
                      ! author              | time stamp
             ,string_t("John Doe"), string_t("27Nov26")   &
                      ! activation function | not a resnet
             ,string_t("identity"), string_t("false")]    &
    ) )               ! perform inference:
      associate(out_data => simple_net%infer(in_data))
        write (output_unit, '(a)') "Model output:"
        write (output_unit, csv) out_data%values()
      end associate
    end associate
  end associate
end program simplenet_fiats
