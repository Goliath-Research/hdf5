/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
 * Tests for C++ fixed-length string reads.                                 *
 *                                                                           *
 * DataSet::read and Attribute::read into an H5std_string size their buffer *
 * from the file datatype and the full on-disk extent, in size_t arithmetic.*
 * These tests require the buffer to be sized from the memory datatype and  *
 * the selected element count. A read whose selected byte count fits in     *
 * size_t must return a string of that length. A read that overflows the    *
 * buffer, or returns a shorter string, fails.                              *
 *                                                                           *
 * Variable-length string reads are not covered: that path does not size    *
 * the caller buffer in the C++ wrapper.                                    *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */

#include <cstdint>
#include <iostream>
#include <string>

#include "H5Cpp.h"

using namespace H5;

namespace {

int
fail(const char *name, const std::string &why)
{
    std::cerr << "FAIL " << name << ": " << why << std::endl;
    return 1;
}

// Fixed-length strings, no raw data stored. The extent times the type size
// does not fit in size_t (8 * (2^61 + 1) == 2^64 + 8). A four-element
// hyperslab does fit and must come back as 32 bytes.
int
test_dataset_hyperslab_wrapped_extent()
{
    const char   *name      = "dataset hyperslab with extent that wraps size_t";
    const hsize_t type_size = 8;
    const hsize_t dim       = (hsize_t(1) << 61) + 1;
    const hsize_t start     = 0;
    const hsize_t count     = 4;
    const size_t  expect    = static_cast<size_t>(count * type_size);

    try {
        H5File            file("/tmp/hdf5_tstring_alloc_hyperslab.h5", H5F_ACC_TRUNC);
        StrType           ftype(PredType::C_S1, type_size);
        hsize_t           chunk = count;
        DSetCreatPropList dcpl;
        dcpl.setChunk(1, &chunk);
        DataSpace space(1, &dim);
        DataSet   ds = file.createDataSet("d", ftype, space, dcpl);

        DataSpace file_space = ds.getSpace();
        file_space.selectHyperslab(H5S_SELECT_SET, &count, &start);
        DataSpace    mem_space(1, &count);
        H5std_string str;
        ds.read(str, ftype, mem_space, file_space);

        if (str.size() != expect)
            return fail(name, "string length " + std::to_string(str.size()) + ", expected " +
                                  std::to_string(expect));
        std::cout << "PASS " << name << std::endl;
        return 0;
    }
    catch (const Exception &e) {
        return fail(name, e.getFuncName() + ": " + e.getDetailMsg());
    }
    catch (const std::exception &e) {
        return fail(name, e.what());
    }
}

// File strings are one byte wide. The memory type is eight bytes wide.
// Four selected elements must come back as 32 bytes, not four.
int
test_dataset_wider_memory_type()
{
    const char   *name   = "dataset memory type wider than file type";
    const hsize_t n      = 4;
    const size_t  expect = 4 * 8;
    const char    raw[4] = {'w', 'x', 'y', 'z'};

    try {
        H5File    file("/tmp/hdf5_tstring_alloc_wider.h5", H5F_ACC_TRUNC);
        StrType   file_type(PredType::C_S1, 1);
        DataSpace space(1, &n);
        DataSet   ds = file.createDataSet("d", file_type, space);
        ds.write(raw, file_type);

        StrType      mem_type(PredType::C_S1, 8);
        H5std_string str;
        ds.read(str, mem_type);

        if (str.size() != expect)
            return fail(name, "string length " + std::to_string(str.size()) + ", expected " +
                                  std::to_string(expect));
        if (str[0] != 'w' || str[8] != 'x' || str[16] != 'y' || str[24] != 'z')
            return fail(name, "memory elements were not stored at the memory type stride");
        std::cout << "PASS " << name << std::endl;
        return 0;
    }
    catch (const Exception &e) {
        return fail(name, e.getFuncName() + ": " + e.getDetailMsg());
    }
    catch (const std::exception &e) {
        return fail(name, e.what());
    }
}

// Same width mismatch on Attribute::read into an H5std_string.
int
test_attribute_wider_memory_type()
{
    const char   *name   = "attribute memory type wider than file type";
    const hsize_t n      = 4;
    const size_t  expect = 4 * 8;
    const char    raw[4] = {'w', 'x', 'y', 'z'};

    try {
        H5File    file("/tmp/hdf5_tstring_alloc_attr.h5", H5F_ACC_TRUNC);
        DataSpace scalar(H5S_SCALAR);
        DataSet   ds = file.createDataSet("d", PredType::NATIVE_INT8, scalar);
        StrType   file_type(PredType::C_S1, 1);
        DataSpace space(1, &n);
        Attribute attr = ds.createAttribute("a", file_type, space);
        attr.write(file_type, raw);

        StrType      mem_type(PredType::C_S1, 8);
        H5std_string str;
        attr.read(mem_type, str);

        if (str.size() != expect)
            return fail(name, "string length " + std::to_string(str.size()) + ", expected " +
                                  std::to_string(expect));
        if (str[0] != 'w' || str[8] != 'x' || str[16] != 'y' || str[24] != 'z')
            return fail(name, "memory elements were not stored at the memory type stride");
        std::cout << "PASS " << name << std::endl;
        return 0;
    }
    catch (const Exception &e) {
        return fail(name, e.getFuncName() + ": " + e.getDetailMsg());
    }
    catch (const std::exception &e) {
        return fail(name, e.what());
    }
}

} // namespace

int
main()
{
    Exception::dontPrint();

    int failed = 0;
    failed += test_dataset_hyperslab_wrapped_extent();
    failed += test_dataset_wider_memory_type();
    failed += test_attribute_wider_memory_type();
    if (failed)
        std::cerr << failed << " test(s) failed" << std::endl;
    return failed ? 1 : 0;
}
